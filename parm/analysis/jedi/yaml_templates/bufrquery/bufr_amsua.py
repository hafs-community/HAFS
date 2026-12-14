#!/usr/bin/env python3
import bufr
from bufr.obs_builder import gather_and_encode, get_comm, initialize_mpi
import argparse
import netCDF4 as nc
import numpy as np
import numpy.ma as ma
import os
import sys
import time
import calendar
from bufr.bufr_python.encoders import *
from bufr.encoders.netcdf import Encoder as netcdfEncoder
from wxflow import Logger

INFO = 'INFO'
DEBUG = 'DEBUG'

YAML_NORMAL = False  # current as normal need remap for path2/1bama
INVALID = 1000.0

# Cosmic background temperature. Taken from Mather,J.C. et. al., 1999, "Calibrator Design for the COBE
# Far-Infrared Absolute Spectrophotometer (FIRAS)"Astrophysical Journal, vol 512, pp 511-520
COSMIC_BACKGROUND_TEMP = 2.7253

nc_dir = './aux'

# Initialize Logger
# Get log level from the environment variable, default to 'INFO it not set
log_level = os.getenv('LOG_LEVEL', INFO)
logger = Logger(os.path.basename(__file__), level=log_level, colored_log=True)


def logging(comm, message, level=INFO):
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


class ACCoeff:
    def __init__(self, ac_dir, sat_id='n19'):
        file_name = os.path.join(ac_dir, 'amsua_' + sat_id + '.ACCoeff.nc')
        nc_file = nc.Dataset(file_name)
        self.n_fovs = len(nc_file.dimensions['n_FOVs'])
        self.n_channels = len(nc_file.dimensions['n_Channels'])
        self.a_earth = nc_file.variables['A_earth'][:]
        self.a_platform = nc_file.variables['A_platform'][:]
        self.a_space = nc_file.variables['A_space'][:]
        self.a_ep = self.a_earth + self.a_platform
        self.a_sp = self.a_space * COSMIC_BACKGROUND_TEMP


def _remove_ant_corr(i, ac, ifov, t):
    # AC:             Structure containing the antenna correction coefficients for the sensor of interest.
    # iFOV:           The FOV index for a scanline of the sensor of interest.
    # T:              On input, this argument contains the brightness

    t = ac.a_ep[i, ifov] * t + ac.a_sp[i, ifov]
    t[(ifov < 1) | (ifov > ac.n_fovs)] = [INVALID]
    return t


def _apply_ant_corr(i, ac, ifov, t):
    # t:              on input, this argument contains the antenna temperatures for the sensor channels.
    t = (t - ac.a_sp[i, ifov]) / ac.a_ep[i, ifov]
    t[(ifov < 1) | (ifov > ac.n_fovs)] = [INVALID]
    return t


def _make_description(yaml_path, update=False):
    description = bufr.encoders.Description(yaml_path)

    if update:
        description.add_variable(name='MetaData/timeOffset',
                                 source='variables/timeOffset',
                                 units='s',
                                 longName='Observation Time Minus Reference Time')

    return description


def _apply_corr(comm, sat_id, ta, ifov):
    ac = ACCoeff(nc_dir, sat_id=sat_id)
    if sat_id not in ['n15', 'n16']:
        # Convert antenna temperature to brightness temperature
        ifov = ifov.astype(int) - 1
        for i in range(ta.shape[1]):
            logging(comm, f'inside loop for allpy ta to tb: i = {i}', level=DEBUG)
            x = ta[:, i]
            if YAML_NORMAL:
                x = _apply_ant_corr(i, ac, ifov, x)
            else:
                x = _remove_ant_corr(i, ac, ifov, x)
            x[x >= INVALID] = INVALID
            ta[:, i] = x
    return ta


def _re_map_variable(comm, container):
    # read_bufrtovs.f90
    # antcorr_application.f90
    # search the keyword “ta2tb” for details
    sat_ids = container.all_sub_categories()
    for sat_id in sat_ids:
        logging(comm, f'Converting for {sat_id[0]}, ...')
        ta = container.get('variables/brightnessTemperature', sat_id)
        if ta.shape[0]:
            ifov = container.get('variables/fieldOfViewNumber', sat_id)
            tb = _apply_corr(comm, sat_id[0], ta, ifov)
            container.replace('variables/brightnessTemperature', tb, sat_id)


def ComputeTimeOffset(obtime, cycle_time):
    """Compute observation time minus cycle time, in seconds."""

    cycle_epoch = np.int64(
        calendar.timegm(time.strptime(str(int(cycle_time)), '%Y%m%d%H'))
    )
    return (ma.array(obtime, copy=True) - cycle_epoch).astype(np.float32)


def _add_time_offset(comm, container, cycle_time):
    """Add variables/timeOffset to every mapped sub-category."""

    for cat in container.all_sub_categories():
        logging(comm, f'Adding timeOffset for {cat}', level=DEBUG)

        paths = container.get_paths('variables/timestamp', cat)
        obtime = container.get('variables/timestamp', cat)
        time_diff = ComputeTimeOffset(obtime, cycle_time)

        container.add('variables/timeOffset', time_diff, paths, cat)


def _get_cycle_time(env=None, cycle_time=None):
    """Get cycle time from explicit input, env dictionary, or CDATE."""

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
        'Cycle time is required. Provide cycle_time in YYYYMMDDHH format.'
    )


def _make_obs(comm, input_path, yaml_path):
    cache = bufr.DataCache.has(input_path, yaml_path)
    if cache:
        logging(comm, f'The cache existed get data container from it')
        container = bufr.DataCache.get(input_path, yaml_path)
    else:
        # If cacache does not exist, get data into cache
        # Get data info container first
        logging(comm, f'The cache is not existed')
        container = bufr.Parser(input_path, yaml_path).parse(comm)
    return cache, container


def _mark_one_data(comm, cache, input_path, yaml_path, category, container=None):
    if cache:
        logging(comm, f'The cache existed get data container from it')
        bufr.DataCache.mark_finished(input_path, yaml_path, [category])
    else:
        logging(comm, f'add original container list into a cache = {container.list()}')
        bufr.DataCache.add(input_path, yaml_path, container.all_sub_categories(), container)
        bufr.DataCache.mark_finished(input_path, yaml_path, [category])


def create_obs_group(input_path1, input_path2, yaml_1b, yaml_es, category, env, cycle_time=None):
    comm = get_comm(env["comm_name"])

    logging(comm, f'Imput_path: {input_path1}, {input_path2}, and category: {category}')
    logging(comm, f'Entering function to create obs group for {category} with yaml path {yaml_es} and {yaml_1b}')
    cache_1, container_1 = _make_obs(comm, input_path1, yaml_es)
    cache_2, container_2 = _make_obs(comm, input_path2, yaml_1b)

    cycle_time = _get_cycle_time(env=env, cycle_time=cycle_time)

    if not cache_1:
        _add_time_offset(comm, container_1, cycle_time)
    if not cache_2:
        _add_time_offset(comm, container_2, cycle_time)

    if not cache_1:
        container_1.all_gather(comm)
    if not cache_2:
        container_2.all_gather(comm)

    container = container_1

    if not cache_2:
        logging(comm, f'No chahe, remap and append it')
        _re_map_variable(comm, container_2)
        container.append(container_2)
        logging(comm, 'Container append done')

    data = Encoder(_make_description(yaml_es, update=True)).encode(container)[(category,)]
    _mark_one_data(comm, cache_1, input_path1, yaml_es, category, container=container_1)
    _mark_one_data(comm, cache_2, input_path2, yaml_1b, category, container=container_2)
    return data


def create_obs_file(input_path1, input_path2, yaml_1b, yaml_es, output_path, cycle_time):

    comm = get_comm()

    logging(comm, f'Imput_path: {input_path1} and {input_path2}')
    logging(comm, f'Entering function with yaml path {yaml_es} and {yaml_1b}')
    cache_1, container_1 = _make_obs(comm, input_path1, yaml_es)
    cache_2, container_2 = _make_obs(comm, input_path2, yaml_1b)

    cycle_time = _get_cycle_time(cycle_time=cycle_time)
    _add_time_offset(comm, container_1, cycle_time)
    _add_time_offset(comm, container_2, cycle_time)

    _re_map_variable(comm, container_2)

    container = container_1
    container.append(container_2)
    logging(comm, 'Container append done')

    description = _make_description(yaml_es, update=True)

    # Encode the data
    gather_and_encode(
        container,
        comm,
        lambda gathered: netcdfEncoder(description).encode(gathered, output_path),
    )

    logging(comm, f'Return the encoded data')


if __name__ == '__main__':
    start_time = time.time()
    comm = initialize_mpi(sys.argv)

    # Required input arguments as positional arguments
    parser = argparse.ArgumentParser(description="Convert BUFR to NetCDF using a mapping file.")
    parser.add_argument('input_path1', type=str, help='Input BUFR file for 1b')
    parser.add_argument('input_path2', type=str, help='Input BUFR file for es')
    parser.add_argument('yaml_1b', type=str, help='BUFR2IODA Mapping File for 1b')
    parser.add_argument('yaml_es', type=str, help='BUFR2IODA Mapping File for es')
    parser.add_argument('output', type=str, help='Output NetCDF file')
    parser.add_argument('cycle_time', type=str, help='Cycle time in YYYYMMDDHH format')

    args = parser.parse_args()
    input_path1 = args.input_path1
    input_path2 = args.input_path2
    yaml_1b = args.yaml_1b
    yaml_es = args.yaml_es
    output = args.output
    cycle_time = args.cycle_time

    create_obs_file(input_path1, input_path2, yaml_1b, yaml_es, output, cycle_time)

    end_time = time.time()
    running_time = end_time - start_time
    logging(comm, f'Total running time: {running_time}')
