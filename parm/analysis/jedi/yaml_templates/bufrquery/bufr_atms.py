#!/usr/bin/env python3
import sys
import os
import argparse
import time
import calendar
import faulthandler

MPI_DEBUG = os.getenv('BUFR_MPI_DEBUG') == '1'
if MPI_DEBUG:
    faulthandler.enable(file=sys.stderr, all_threads=True)
    print(
        'BUFR_MPI_DEBUG '
        f"rank={os.getenv('SLURM_PROCID', 'unknown')} phase=python_start",
        file=sys.stderr,
        flush=True,
    )

import bufr
from bufr.obs_builder import gather_and_encode, get_comm, initialize_mpi
from bufr.bufr_python.encoders import *
from bufr.encoders.netcdf import Encoder as netcdfEncoder 
from wxflow import Logger
import numpy as np
import numpy.ma as ma

# Initialize Logger
# Get log level from the environment variable, default to 'INFO it not set
log_level = os.getenv('LOG_LEVEL', 'INFO')
logger = Logger('BUFR_atms.py', level=log_level, colored_log=False)

def _mpi_debug(comm, phase):
    if MPI_DEBUG:
        print(
            f'BUFR_MPI_DEBUG rank={comm.rank()} phase={phase}',
            file=sys.stderr,
            flush=True,
        )

def logging(comm, level, message):
    """
    Logs a message to the console or log file, based on the specified logging level.

    This function ensures that logging is only performed by the root process (`rank 0`) 
    in a distributed computing environment. The function maps the logging level to 
    appropriate logger methods and defaults to the 'INFO' level if an invalid level is provided.

    Parameters:
        comm: object
            The communicator object, typically from a distributed computing framework 
            (e.g., MPI). It must have a `rank()` method to determine the process rank.
        level: str
            The logging level as a string. Supported levels are:
                - 'DEBUG'
                - 'INFO'
                - 'WARNING'
                - 'ERROR'
                - 'CRITICAL'
            If an invalid level is provided, a warning will be logged, and the level 
            will default to 'INFO'.
        message: str
            The message to be logged.

    Behavior:
        - Logs messages only on the root process (`comm.rank() == 0`).
        - Maps the provided logging level to a method of the logger object.
        - Defaults to 'INFO' and logs a warning if an invalid logging level is given.
        - Supports standard logging levels for granular control over log verbosity.

    Example:
        >>> logging(comm, 'DEBUG', 'This is a debug message.')
        >>> logging(comm, 'ERROR', 'An error occurred!')

    Notes:
        - Ensure that a global `logger` object is configured before using this function.
        - The `comm` object should conform to MPI-like conventions (e.g., `rank()` method).
    """

    if comm.rank() == 0:
        # Define a dictionary to map levels to logger methods
        log_methods = {
            'DEBUG': logger.debug,
            'INFO': logger.info,
            'WARNING': logger.warning,
            'ERROR': logger.error,
            'CRITICAL': logger.critical,
        }

        # Get the appropriate logging method, default to 'INFO'
        log_method = log_methods.get(level.upper(), logger.info)

        if log_method == logger.info and level.upper() not in log_methods:
            # Log a warning if the level is invalid
            logger.warning(f'log level = {level}: not a valid level --> set to INFO')

        # Call the logging method
        log_method(message)

def _make_description(mapping_path, update=False):

    description = bufr.encoders.Description(mapping_path)

    if update:
        description.add_variable(name='MetaData/timeOffset',
                                 source='variables/timeOffset',
                                 units='s',
                                 longName='Observation Time Minus Reference Time')

    return description

def ComputeTimeOffset(obtime, cycle_time):
    """
    Compute observation time minus cycle time.

    Parameters
    ----------
    obtime : array-like
        Observation timestamps in seconds since Unix epoch.
    cycle_time : str
        Data cycle time in YYYYMMDDHH format.

    Returns
    -------
    time_diff : numpy.ma.MaskedArray
        Observation time minus cycle time, in seconds.
    """

    cycleTimeSinceEpoch = np.int64(
        calendar.timegm(time.strptime(str(int(cycle_time)), '%Y%m%d%H'))
    )

    # Preserve the mask from the observation-time field.
    time_diff = ma.array(obtime, copy=True) - cycleTimeSinceEpoch

    return time_diff.astype(np.float32)


def _get_cycle_time(env=None, cycle_time=None):
    """Get cycle time from an explicit argument, env dictionary, or CDATE."""

    if cycle_time is not None:
        return str(cycle_time)

    if env is not None:
        for key in ('cycle_time', 'cycleTime', 'CDATE'):
            if key in env and env[key] is not None:
                return str(env[key])

    cdate = os.getenv('CDATE')
    if cdate:
        return cdate

    raise ValueError(
        "Cycle time is required to compute MetaData/timeOffset. "
        "Provide cycle_time in YYYYMMDDHH format or set CDATE."
    )


def _rank_values(comm, value):
    """Exchange one scalar per rank using only the native BUFR Query API."""
    if comm.size() == 1:
        return np.array([value], dtype=np.int64)

    control = bufr.DataContainer()
    control.add('variables/rankValue', np.array([value], dtype=np.int64), ['*'])
    control.all_gather(comm)
    values = np.asarray(control.get('variables/rankValue'), dtype=np.int64).reshape(-1)
    if values.size != comm.size():
        raise RuntimeError(f'Expected {comm.size()} rank values, got {values.size}')
    return values


def _make_obs(comm, input_path, mapping_path, cycle_time):

    # Get container from mapping file first.
    logging(comm, 'INFO', 'Get container from bufr')
    _mpi_debug(comm, 'parse_start')

    error = None
    try:
        container = bufr.Parser(input_path, mapping_path).parse(comm)
        nlocs = sum(int(container.size(cat)) for cat in container.all_sub_categories())
    except Exception as exc:
        error = exc
        nlocs = -1
        print(f'ATMS rank {comm.rank()}: parse/count failed: {exc}', flush=True)

    # All ranks must agree whether to gather, skip, or report an error.
    counts = _rank_values(comm, nlocs)
    if np.any(counts < 0):
        raise RuntimeError(
            f'ATMS parse/count failed on rank(s) {np.flatnonzero(counts < 0).tolist()}'
        ) from error

    logging(comm, 'INFO', f'ATMS observations per rank: {counts.tolist()}')
    _mpi_debug(comm, 'parse_done')
    if not np.any(counts):
        logging(comm, 'WARNING', f'No ATMS observations in {input_path}; skipping IODA output.')
        return None

    # The pinned native BUFR Query version may return 1D raw arrays on
    # wholly empty ranks instead of the expected multidimensional fields.
    # Avoid entering a potentially inconsistent native gather in that case.
    # Empty individual satellite categories on otherwise nonempty ranks
    # are allowed; every rank must add timeOffset for each category.
    if np.any(counts == 0):
        raise RuntimeError(
            f'ATMS has mixed empty/nonempty ranks: {counts.tolist()}. '
            'Native multidimensional gathering may be unsafe; rerun with one rank.'
        )

    error = None
    try:
        _add_time_offsets(comm, container, cycle_time)
    except Exception as exc:
        error = exc
        print(f'ATMS rank {comm.rank()}: timeOffset derivation failed: {exc}', flush=True)

    # Do not leave other ranks waiting in gather if a Python derivation
    # fails on only one process.
    failures = _rank_values(comm, int(error is not None))
    if np.any(failures):
        raise RuntimeError(
            f'ATMS timeOffset derivation failed on rank(s) {np.flatnonzero(failures).tolist()}'
        ) from error

    return container


def _add_time_offsets(comm, container, cycle_time):
    _mpi_debug(comm, 'derive_start')

    logging(comm, 'DEBUG', f'container list (original): {container.list()}')

    logging(comm, 'DEBUG', f'all_sub_categories =  {container.all_sub_categories()}')
    logging(comm, 'DEBUG', f'category map =  {container.get_category_map()}')

    # Add new/derived data into container.
    # ATMS fields are stored by sub-category, not in __MAIN__, so
    # timeOffset must be computed separately for each category.
    for cat in container.all_sub_categories():

        logging(comm, 'DEBUG', f'category = {cat}')

        # Do not skip locally empty categories. Their zero-length timeOffset
        # arrays are required to keep the schema consistent across MPI ranks.
        logging(comm, 'DEBUG', f'Add MetaData/timeOffset for category {cat}')
        paths = container.get_paths('variables/timestamp', cat)
        obtime = container.get('variables/timestamp', cat)
        time_diff = ComputeTimeOffset(obtime, cycle_time)

        # Temporary diagnostics: use print so these are visible even when LOG_LEVEL=INFO.
        if comm.rank() == 0:
            print(f'TIMEOFFSET DEBUG: cat = {cat}')
            print(f'TIMEOFFSET DEBUG: paths = {paths}')
            print(f'TIMEOFFSET DEBUG: obtime shape = {obtime.shape}')
            print(f'TIMEOFFSET DEBUG: time_diff shape = {time_diff.shape}')
            print(f'TIMEOFFSET DEBUG: first obs times = {obtime[:5]}')
            print(f'TIMEOFFSET DEBUG: first time offsets = {time_diff[:5]}')

        # ATMS data are stored under sub-categories, so explicitly add
        # timeOffset to the same category instead of the default __MAIN__.
        container.add('variables/timeOffset', time_diff, paths, cat)

    _mpi_debug(comm, 'derive_done')

    # Check
    logging(comm, 'DEBUG', f'container list (updated): {container.list()}')
    logging(comm, 'DEBUG', f'all_sub_categories {container.all_sub_categories()}')

    return container

def create_obs_group(input_path, mapping_path, category, env, cycle_time=None):

    comm = get_comm(env["comm_name"])

    description = _make_description(mapping_path, update=True)

    # The cache decision must agree across ranks before any parse/gather.
    cached = bool(bufr.DataCache.has(input_path, mapping_path))
    cache_flags = _rank_values(comm, int(cached))
    if np.any(cache_flags) and not np.all(cache_flags):
        raise RuntimeError(f'ATMS cache state differs across ranks: {cache_flags.tolist()}')
    logging(comm, 'DEBUG', f'Check if bufr.DataCache exists? {cached}')
    if cached:
        container = bufr.DataCache.get(input_path, mapping_path)
        logging(comm, 'INFO', f'Encode {category} from cache')
        data = iodaEncoder(description).encode(container)[(category,)]
        logging(comm, 'INFO', f'Mark {category} as finished in the cache')
        bufr.DataCache.mark_finished(input_path, mapping_path, [category])
        logging(comm, 'INFO', f'Return the encoded data for {category}')
        return data

    cycle_time = _get_cycle_time(env=env, cycle_time=cycle_time)
    container = _make_obs(comm, input_path, mapping_path, cycle_time)
    if container is None:
        return None

    # Gather data from all tasks into all tasks. Each task will have the complete record.
    if comm.size() > 1:
        logging(comm, 'INFO', 'Gather data from all tasks into all tasks')
        container.all_gather(comm)

    logging(comm, 'INFO', f'Add container to cache')
    # Add the container to the cache
    bufr.DataCache.add(input_path, mapping_path, container.all_sub_categories(), container)

    # Encode the data
    logging(comm, 'INFO', f'Encode {category}')
    data = iodaEncoder(description).encode(container)[(category,)]

    logging(comm, 'INFO', f'Mark {category} as finished in the cache')
    # Mark the data as finished in the cache
    bufr.DataCache.mark_finished(input_path, mapping_path, [category])

    logging(comm, 'INFO', f'Return the encoded data for {category}')
    return data

def create_obs_file(input_path, mapping_path, output_path, cycle_time):

    comm = get_comm()
    cycle_time = _get_cycle_time(cycle_time=cycle_time)
    container = _make_obs(comm, input_path, mapping_path, cycle_time)
    if container is None:
        return None

    # Encode only after observations are assembled across ranks.
    _mpi_debug(comm, 'gather_start')

    def encode(gathered):
        _mpi_debug(comm, 'encode_start')
        encoder = netcdfEncoder(_make_description(mapping_path, update=True))
        for cat in gathered.all_sub_categories():
            if gathered.size(cat) == 0:
                logging(comm, 'WARNING', f'category {cat} has no observations; skipping NetCDF output')
                continue
            # The sub-container retains the satellite category for filename substitution.
            encoder.encode(gathered.get_sub_container(cat), output_path)
        _mpi_debug(comm, 'encode_done')

    if comm.size() == 1:
        encode(container)
    else:
        # Existing BUFR Query package function (no external helper module).
        gather_and_encode(container, comm, encode)
    _mpi_debug(comm, 'gather_encode_done')

    logging(comm, 'INFO', f'Return the encoded data')


if __name__ == '__main__':

    start_time = time.time()

    if MPI_DEBUG:
        print(
            f"BUFR_MPI_DEBUG rank={os.getenv('SLURM_PROCID', 'unknown')} "
            'phase=mpi_init_start',
            file=sys.stderr,
            flush=True,
        )
    comm = initialize_mpi(sys.argv)
    _mpi_debug(comm, 'mpi_init_done')

    # Required input arguments as positional arguments
    parser = argparse.ArgumentParser(description="Convert BUFR to NetCDF using a mapping file.")
    parser.add_argument('input', type=str, help='Input BUFR file')
    parser.add_argument('mapping', type=str, help='BUFR2IODA Mapping File')
    parser.add_argument('output', type=str, help='Output NetCDF file')
    parser.add_argument('cycle_time', type=str, help='Cycle time in YYYYMMDDHH format')

    args = parser.parse_args()
    mapping = args.mapping
    infile = args.input
    output = args.output
    cycle_time = args.cycle_time

    create_obs_file(infile, mapping, output, cycle_time)

    end_time = time.time()
    running_time = end_time - start_time
    logging(comm, 'INFO', f'Total running time: {running_time}')
