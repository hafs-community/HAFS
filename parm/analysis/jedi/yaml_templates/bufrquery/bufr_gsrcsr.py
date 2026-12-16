#!/usr/bin/env python3
"""HAFS ABI GS RCSR converter: parallel parse, gather, then derive/encode.

Based on HAFS feature/hafsv2p2p1d_submodule (blob 86406fd...).
Retains the required cycle_time CLI argument and MetaData/timeOffset,
plus the BUFR Query MPI initialization and gather_and_encode helpers.
"""
import argparse
import calendar
import faulthandler
import os
import sys
import time

import bufr
from bufr.obs_builder import gather_and_encode, get_comm, initialize_mpi
from bufr.bufr_python.encoders import *  # Retain existing iodaEncoder binding
from bufr.encoders.netcdf import Encoder as netcdfEncoder
from wxflow import Logger
import numpy as np

faulthandler.enable(all_threads=True)
logger = Logger('BUFR_gsrcsr.py', level=os.getenv('LOG_LEVEL', 'DEBUG'),
                colored_log=False)

CHANNELS = np.arange(7, 17, dtype=np.int32)
# Preserve original lookup values, including repeated values for satellite 271.
WAVENUMBERS = {
    270: np.array([257037.4, 162052.9, 144355.4, 136322.8, 118422,
                   104089.1, 96800.1, 89400.06, 81529.43, 75378.98],
                  dtype=np.float32),
    271: np.array([256550.4, 159490.2, 136128.6, 114870.3, 103420.4,
                   92938.72, 83886.68, 75122.19, 83886.68, 75122.19],
                  dtype=np.float32),
}


def logging(comm, level, message):
    if comm.rank() == 0:
        getattr(logger, level.lower(), logger.info)(message)


def _stage(comm, message):
    """Flush critical markers even if a native extension segfaults."""
    if comm.rank() == 0:
        print(f'ABI [rank 0] {message}', flush=True)


def _make_description(comm, mapping_path, update=False):
    _stage(comm, 'BEGIN description constructor')
    description = bufr.encoders.Description(mapping_path)
    _stage(comm, 'END description constructor')
    if update:
        logging(comm, 'INFO', 'updating the netcdf file')
        variables = [
            ('MetaData/timeOffset', 'variables/timeOffset',
             's', 'Observation Time Minus Reference Time'),
            ('MetaData/sensorScanPosition', 'variables/sensorScanPosition',
             ' ', 'Sensor Scan Position'),
            ('MetaData/sensorChannelNumber', 'variables/sensorChannelNumber',
             '', 'Sensor channel number'),
            ('MetaData/sensorCentralWavenumber', 'variables/sensorCentralWavenumber',
             'm-1', 'Sensor Central Wavenumber'),
            ('MetaData/cloudAmount', 'variables/cloudAmount',
             ' ', 'Amount of cloud coverage in layer'),
            ('MetaData/sensorViewAngle', 'variables/ViewAngle',
             'degree', 'Sensor View Angle'),
            ('ClearSkyStdDev/brightnessTemperature', 'variables/clearstd',
             'K', 'Brightness Temperature Standard Deviation'),
        ]
        for name, source, units, long_name in variables:
            _stage(comm, f'BEGIN description.add_variable {name}')
            description.add_variable(name=name, source=source, units=units,
                                     longName=long_name)
            _stage(comm, f'END description.add_variable {name}')
    return description


def compute_sensor_channel_number(nlocs, nchannels):
    if nchannels != CHANNELS.size:
        raise ValueError(f'Expected ABI channels 7-16 (10), got {nchannels}')
    return np.tile(CHANNELS, (nlocs, 1))


def compute_central_wave_number(satid, nlocs, nchannels):
    if nchannels != CHANNELS.size:
        raise ValueError(f'Expected 10 ABI channels, got {nchannels}')
    # Retain the original zero fallback for unknown satellite IDs.
    values = WAVENUMBERS.get(satid, np.zeros(nchannels, dtype=np.float32))
    return np.tile(values, (nlocs, 1))


def compute_scan_position(container, category):
    satzenang = np.ma.asarray(container.get('variables/sensorZenithAngle', category))
    # Preserve the original rounding rule: exactly 0.5 rounds down.
    values = np.ma.getdata(satzenang)
    mask = np.ma.getmaskarray(satzenang) | ~np.isfinite(values)
    scanpos = np.full(values.shape, np.iinfo(np.int32).max, dtype=np.int32)
    good = values[~mask]
    scanpos[~mask] = (np.where(good % 1 > 0.5, np.ceil(good),
                               np.floor(good)).astype(np.int32) + 1)
    return scanpos


def _get_cycle_time(env=None, cycle_time=None):
    """Use explicit cycle time, observation-builder environment, or CDATE."""
    if cycle_time is None and env is not None:
        for key in ('cycle_time', 'cycleTime', 'CDATE'):
            if env.get(key) is not None:
                cycle_time = env[key]
                break
    if cycle_time is None:
        cycle_time = os.getenv('CDATE')
    if cycle_time is None:
        raise ValueError('Cycle time is required (YYYYMMDDHH).')
    cycle_time = str(cycle_time)
    if len(cycle_time) != 10 or not cycle_time.isascii() or not cycle_time.isdigit():
        raise ValueError(f'Invalid cycle time {cycle_time!r}; expected YYYYMMDDHH')
    time.strptime(cycle_time, '%Y%m%d%H')
    return cycle_time


def ComputeTimeOffset(obtime, cycle_time):
    """Observation timestamp minus UTC cycle epoch, in float32 seconds."""
    cycle_epoch = np.int64(calendar.timegm(
        time.strptime(_get_cycle_time(cycle_time=cycle_time), '%Y%m%d%H')))
    # Subtract before converting to float32 to retain second precision.
    # Preserve missing values; use the native float32 missing sentinel.
    obs = np.ma.asarray(obtime)
    values = np.ma.getdata(obs)
    mask = np.ma.getmaskarray(obs) | ~np.isfinite(values)
    result = np.full(obs.shape, np.finfo(np.float32).max, dtype=np.float32)
    result[~mask] = (values[~mask].astype(np.float64) - cycle_epoch).astype(np.float32)
    return np.ma.array(result, mask=mask, fill_value=np.finfo(np.float32).max)


def _set_time_offset(comm, container, cat, cycle_time, loc_shape, loc_paths,
                     replace=False):
    if np.prod(loc_shape) == 0:
        offset = np.empty(loc_shape, dtype=np.float32)
    else:
        obtime = container.get('variables/timestamp', cat)
        if obtime.shape != tuple(loc_shape):
            raise ValueError(f'{cat}: timestamp shape={obtime.shape}, expected={loc_shape}')
        offset = ComputeTimeOffset(obtime, cycle_time)
        del obtime
    if replace:
        container.replace('variables/timeOffset',
                          np.ascontiguousarray(np.ma.filled(offset)), cat)
    else:
        _add_array(comm, container, cat, 'timeOffset', offset, loc_shape, loc_paths)
    valid = np.ma.asarray(offset).compressed()
    if valid.size:
        logging(comm, 'INFO', f'{cat}: CDATE={cycle_time}, timeOffset range '
                f'[{valid.min():.1f}, {valid.max():.1f}] s')
    else:
        logging(comm, 'INFO', f'{cat}: CDATE={cycle_time}, no valid timeOffset values')


def _make_obs(comm, input_path, mapping_path):
    """Only parse BUFR here. This function is collective."""
    _stage(comm, 'BEGIN parallel BUFR parsing')
    t0 = time.perf_counter()
    container = bufr.Parser(input_path, mapping_path).parse(comm)
    _stage(comm, f'END parallel BUFR parsing ({time.perf_counter()-t0:.3f} s)')
    return container


def _add_array(comm, container, cat, name, data, shape, paths):
    data = np.asanyarray(data)
    if data.shape != tuple(shape) or data.ndim != len(paths):
        raise ValueError(f'{cat}: {name} shape={data.shape}, expected={shape}, '
                         f'dimension paths={paths}')
    # Native BUFR Query converts masked arrays to filled arrays internally.
    # Explicitly make storage contiguous to avoid relying on strided views.
    if np.ma.isMaskedArray(data):
        data = data.filled()
    data = np.ascontiguousarray(data)
    logging(comm, 'DEBUG', f'{cat}: add {name}, shape={data.shape}, dtype={data.dtype}')
    container.add('variables/' + name, data, paths, category=cat)


def _add_derived_variables(comm, container, cycle_time):
    """Run after gather/all_gather, never on partially decoded categories."""
    for cat in container.all_sub_categories():
        satid = np.ma.asarray(container.get('variables/satelliteId', cat))
        nlocs = satid.shape[0]
        if satid.size != nlocs:
            raise ValueError(f'{cat}: unexpected satelliteId shape {satid.shape}')
        logging(comm, 'INFO', f'Category={cat}, nlocs={nlocs}')

        # Use the parser's real arrays as dimension/path templates. Do not
        # copy a 2-D brightness-temperature array into a location-only field.
        frequency = container.get('variables/sensorCentralFrequency', cat)
        freq_shape = frequency.shape
        freq_paths = container.get_paths('variables/sensorCentralFrequency', cat)
        del frequency
        if nlocs and freq_shape != (nlocs, CHANNELS.size):
            raise ValueError(f'{cat}: sensorCentralFrequency shape={freq_shape}; '
                             f'expected ({nlocs}, 10) for channels 7-16. '
                             'Check ABI mapping and channel selection.')
        if not nlocs and np.prod(freq_shape, dtype=np.int64) != 0:
            raise ValueError(f'{cat}: empty satellite category with nonempty frequency {freq_shape}')
        _stage(comm, f'{cat}: frequency shape={freq_shape}, paths={freq_paths}')

        if nlocs:
            channels = compute_sensor_channel_number(nlocs, CHANNELS.size)
        else:
            channels = np.empty(freq_shape, dtype=np.int32)
        _add_array(comm, container, cat, 'sensorChannelNumber', channels,
                   freq_shape, freq_paths)
        del channels

        if nlocs:
            # Usually one satellite per category. Handle mixed IDs safely
            # without assuming the first observation represents all locations.
            ids = satid.reshape(-1)
            raw_ids = np.ma.getdata(ids)
            valid_ids = ~np.ma.getmaskarray(ids)
            central = np.zeros(freq_shape, dtype=np.float32)
            for sid in np.unique(raw_ids[valid_ids]):
                if sid not in WAVENUMBERS:
                    logging(comm, 'WARNING', f'{cat}: unknown satellite ID {sid}; '
                            'retaining original zero wavenumber fallback')
                    continue
                central[valid_ids & (raw_ids == sid), :] = WAVENUMBERS[sid]
        else:
            central = np.empty(freq_shape, dtype=np.float32)
        _add_array(comm, container, cat, 'sensorCentralWavenumber', central,
                   freq_shape, freq_paths)
        del central, satid

        lon = container.get('variables/longitude', cat)
        loc_shape = lon.shape
        loc_paths = container.get_paths('variables/longitude', cat)
        del lon
        if not loc_shape or loc_shape[0] != nlocs or np.prod(loc_shape) != nlocs:
            raise ValueError(f'{cat}: unexpected location shape {loc_shape}; nlocs={nlocs}')

        _set_time_offset(comm, container, cat, cycle_time, loc_shape, loc_paths)

        scanpos = compute_scan_position(container, cat)
        _add_array(comm, container, cat, 'sensorScanPosition', scanpos,
                   loc_shape, loc_paths)
        del scanpos

        cloudfree = np.ma.asarray(container.get('variables/cloudFree', cat))
        if cloudfree.shape != loc_shape:
            raise ValueError(f'{cat}: cloudFree shape={cloudfree.shape}, expected={loc_shape}')
        cf = np.ma.getdata(cloudfree)
        fill = np.float32(cloudfree.fill_value)
        cloud_amount = np.where(np.ma.getmaskarray(cloudfree) | (cf == fill),
                                fill, 100. - cf).astype(np.float32)
        _add_array(comm, container, cat, 'cloudAmount', cloud_amount,
                   loc_shape, loc_paths)
        del cloud_amount

        view_angle = np.full(loc_shape, fill, dtype=np.float32)
        _add_array(comm, container, cat, 'ViewAngle', view_angle,
                   loc_shape, loc_paths)
        del view_angle, cloudfree, cf

        bt = container.get('variables/brightnessTemperature', cat)
        bt_shape = bt.shape
        bt_paths = container.get_paths('variables/brightnessTemperature', cat)
        del bt
        if nlocs and bt_shape != freq_shape:
            raise ValueError(f'{cat}: brightnessTemperature shape={bt_shape}, '
                             f'frequency shape={freq_shape}')
        clearstd = container.get('variables/brightnessTemperatureStandardDeviation', cat)
        _add_array(comm, container, cat, 'clearstd', clearstd, bt_shape, bt_paths)
        del clearstd
        _stage(comm, f'{cat}: derived variables complete')
    return container


def create_obs_group(input_path, mapping_path, category, env, cycle_time=None):
    """Retain in-memory IODA interface and cache semantics."""
    comm = get_comm(env['comm_name'])
    cycle_time = _get_cycle_time(env=env, cycle_time=cycle_time)
    description = _make_description(comm, mapping_path, update=True)
    if bufr.DataCache.has(input_path, mapping_path):
        container = bufr.DataCache.get(input_path, mapping_path)
        logging(comm, 'INFO', f'Encode {category} from cache')
        # Cache keys omit CDATE; refresh time offsets before encoding.
        for cat in container.all_sub_categories():
            lon = container.get('variables/longitude', cat)
            loc_shape = lon.shape
            del lon
            loc_paths = container.get_paths('variables/longitude', cat)
            _set_time_offset(comm, container, cat, cycle_time, loc_shape, loc_paths,
                             replace=True)
    else:
        container = _make_obs(comm, input_path, mapping_path)
        _stage(comm, 'BEGIN all_gather (IODA group interface)')
        container.all_gather(comm)
        _stage(comm, 'END all_gather')
        _add_derived_variables(comm, container, cycle_time)
        bufr.DataCache.add(input_path, mapping_path,
                           container.all_sub_categories(), container)
    data = iodaEncoder(description).encode(container)[(category,)]
    bufr.DataCache.mark_finished(input_path, mapping_path, [category])
    return data


def create_obs_file(input_path, mapping_path, output_path, cycle_time):
    comm = get_comm()
    cycle_time = _get_cycle_time(cycle_time=cycle_time)
    _stage(comm, f'MPI size={comm.size()}, CDATE={cycle_time}')
    container = _make_obs(comm, input_path, mapping_path)

    def encode_gathered(gathered):
        # gather_and_encode invokes this callback on the writing rank.
        _stage(comm, 'BEGIN derived variables after gather')
        t0 = time.perf_counter()
        _add_derived_variables(comm, gathered, cycle_time)
        _stage(comm, f'END derived variables ({time.perf_counter()-t0:.3f} s)')
        description = _make_description(comm, mapping_path, update=True)
        _stage(comm, 'BEGIN NetCDF encoder constructor')
        encoder = netcdfEncoder(description)
        _stage(comm, 'END NetCDF encoder constructor')
        _stage(comm, f'BEGIN NetCDF encode: {output_path}')
        t0 = time.perf_counter()
        encoder.encode(gathered, output_path)
        _stage(comm, f'END NetCDF encode ({time.perf_counter()-t0:.3f} s)')

    _stage(comm, 'BEGIN gather_and_encode (raw BUFR fields)')
    gather_and_encode(container, comm, encode_gathered)
    _stage(comm, 'END gather_and_encode')
    logging(comm, 'INFO', 'Return the encoded data')


def main():
    start_time = time.perf_counter()
    comm = initialize_mpi(sys.argv)
    parser = argparse.ArgumentParser(description='Convert ABI BUFR to NetCDF using a mapping file.')
    parser.add_argument('input', help='Input BUFR file')
    parser.add_argument('mapping', help='BUFR2IODA Mapping File')
    parser.add_argument('output', help='Output NetCDF file')
    parser.add_argument('cycle_time', help='Cycle time in YYYYMMDDHH format')
    args = parser.parse_args()
    create_obs_file(args.input, args.mapping, args.output, args.cycle_time)
    logging(comm, 'INFO', f'Total running time: {time.perf_counter()-start_time:.3f} s')


if __name__ == '__main__':
    main()
