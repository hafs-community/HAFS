"""
D-grid winds u, v <-> earth winds ua, va on the T points (hafs_datool.x u_update_ua and
ua_update_u, sub_hafs_u_ua.f90). Serial: run as one task (srun -n 1, or under CFP).

authors and history:
     -- 202411, Yonghui Weng added the Fortran sub_hafs_u_ua.f90 to update ua/va(u/v) with
                u/v(ua/va) values
     -- 202611, Python version created by Yonghui Weng
     -- 202611, faster: WindRotation (constants once per grid), and the levels computed by
                --nthreads threads while the main thread reads and writes (same output bytes)

    python -u -m hafs_datool u_update_ua --in_grid grid_spec.nc --in_file 20251018.180000.fv_core.res.tile1.nc
    python -u -m hafs_datool ua_update_u --in_grid grid_spec.nc --in_file 20251018.120000.fv_core.res.tile1.nc

The files are updated IN PLACE: copy them first. Several --in_file can be given, with one
--in_grid for all or one per file.

u_update_ua: u, v are rotated to earth winds on their own points (fv3uv2earth) and averaged to
  the T points: ua(j, i) = (ue(j, i) + ue(j+1, i)) / 2, va(j, i) = (ve(j, i) + ve(j, i+1)) / 2.
  ua and va must be in the file.
ua_update_u: ua, va are put on the u points (mean of the two T points, the edge rows copied) and
  the v points (likewise along x) and rotated to D-grid winds (earthuv2fv3). If u is in the file,
  u and v are updated; otherwise a new file gets u, v and the other variables of 3 or more
  dimensions (--out_file, default {in_file without .nc}.ua2u.nc), as the Fortran.

Differences from the Fortran: the rotation coefficients and winds are computed in double
precision and stored in the file's type (the Fortran rounds them to single precision first).

Speed: the main thread reads and writes the levels in order; --nthreads threads (default: the CPUs
of the task, at most 8) compute them meanwhile (numpy releases the GIL). The output does not depend
on --nthreads. 3900 x 2700 x 81 restart on Ursa: u_update_ua 25 s with 8 threads, 32 s with 1 (was
86 s; Fortran 25 s); ua_update_u 31-35 s (was 62 s; Fortran 27 s). Both are then limited by reading
and writing the ~20 GB of winds.
"""

import argparse
import os
import sys
import time
from concurrent.futures import ThreadPoolExecutor

os.environ.setdefault("HDF5_USE_FILE_LOCKING", "FALSE")   # before HDF5 loads

import numpy as np

from .grids import Grid, nc_var, open_nc
from .winds import WindRotation


def log(msg):
    print(f"[{time.strftime('%H:%M:%S')}] {msg}", flush=True)


def parse_args(tool):
    ap = argparse.ArgumentParser(prog=f"hafs_datool {tool}", description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--in_grid", nargs="+", required=True,
                    help="grid file (grid_spec or grid_mspec), one for all --in_file or one per file")
    ap.add_argument("--in_file", nargs="+", required=True, help="restart file(s), updated in place")
    ap.add_argument("--nthreads", type=int, default=None,
                    help="threads computing levels (default: the CPUs of this task, at most 8)")
    if tool == "ua_update_u":
        ap.add_argument("--out_file", default=None,
                        help="new file when --in_file has no u (default {in_file}.ua2u.nc); one --in_file only")
    args = ap.parse_args()
    if len(args.in_grid) not in (1, len(args.in_file)):
        ap.error(f"--in_grid: {len(args.in_grid)} files for {len(args.in_file)} --in_file")
    if getattr(args, "out_file", None) and len(args.in_file) > 1:
        ap.error("--out_file takes one --in_file")
    return args


def main_u2ua():
    run("u_update_ua", parse_args("u_update_ua"))


def main_ua2u():
    run("ua_update_u", parse_args("ua_update_u"))


def default_threads():
    try:
        n = len(os.sched_getaffinity(0))
    except AttributeError:
        n = os.cpu_count() or 1
    return max(1, min(8, n))


def pipeline(levels, read, compute, write, nthreads):
    """for each level: read (main thread) -> compute (thread pool) -> write (main thread, in order);
    at most nthreads + 1 levels in memory at a time"""
    with ThreadPoolExecutor(max_workers=nthreads) as pool:
        pend = []
        for idx in levels:
            pend.append((idx, pool.submit(compute, *read(idx))))
            while len(pend) > nthreads:
                i0, f = pend.pop(0)
                write(i0, *f.result())
        for i0, f in pend:
            write(i0, *f.result())


def run(tool, args):
    t0 = time.time()
    nthreads = args.nthreads or default_threads()
    grids = args.in_grid * len(args.in_file) if len(args.in_grid) == 1 else args.in_grid
    cache = {}
    for path, gpath in zip(args.in_file, grids):
        if gpath not in cache:
            cache = {gpath: Grid(gpath)}                    # one grid in memory at a time
        grid = cache[gpath]
        tf = time.time()
        if tool == "u_update_ua":
            u_update_ua(path, grid, nthreads)
        else:
            ua_update_u(path, grid, getattr(args, "out_file", None), nthreads)
        log(f"{tool} {path}: {time.time() - tf:.1f}s")
    log(f"=== finished {tool}: {time.time() - t0:.1f}s ===")


def _check(ds, path, names, shapes):
    for n, s in zip(names, shapes):
        if n not in ds.variables:
            sys.exit(f"FATAL ERROR: {n} is not in {path}")
        v = ds[n]
        if v.ndim != 4 or tuple(v.shape[-2:]) != s:
            sys.exit(f"FATAL ERROR: {path}: {n}{v.shape} is not (Time, z, {s[0]}, {s[1]})")


def u_update_ua(path, grid, nthreads=1):
    ny, nx = grid.ny, grid.nx
    rot = WindRotation(grid.uv_coeff())
    with open_nc(path, "r+") as ds:
        _check(ds, path, ("u", "v", "ua", "va"), ((ny + 1, nx), (ny, nx + 1), (ny, nx), (ny, nx)))
        u, v, ua, va = (nc_var(ds, n) for n in ("u", "v", "ua", "va"))
        log(f"u_update_ua {path}: {u.shape[1]} levels, grid {nx}x{ny}, {nthreads} threads")

        def read(idx):
            ix = idx + (slice(None), slice(None))
            return np.asarray(u[ix], np.float64), np.asarray(v[ix], np.float64)

        da, db = ua.dtype, va.dtype

        def compute(uu, vv):
            ue, ve = rot.to_earth(uu, vv)
            a = np.add(ue[:-1, :], ue[1:, :])
            a *= 0.5
            b = np.add(ve[:, :-1], ve[:, 1:])
            b *= 0.5
            return a.astype(da), b.astype(db)

        def write(idx, a, b):
            ix = idx + (slice(None), slice(None))
            ua[ix] = a
            va[ix] = b

        pipeline(np.ndindex(*u.shape[:-2]), read, compute, write, nthreads)


def stagger(a, b):
    """ua, va (ny, nx) on the T points -> earth winds on the u points (ny+1, nx) and the v points
    (ny, nx+1): means of the two neighbouring T points, the edge rows / columns copied."""
    ny, nx = a.shape
    ue = np.empty((ny + 1, nx))
    ue[0], ue[ny] = a[0], a[ny - 1]
    np.add(a[:-1], a[1:], out=ue[1:ny])
    ue[1:ny] *= 0.5
    ve = np.empty((ny, nx + 1))
    ve[:, 0], ve[:, nx] = b[:, 0], b[:, nx - 1]
    np.add(b[:, :-1], b[:, 1:], out=ve[:, 1:nx])
    ve[:, 1:nx] *= 0.5
    return ue, ve


def ua_update_u(path, grid, out_file=None, nthreads=1):
    ny, nx = grid.ny, grid.nx
    rot = WindRotation(grid.uv_coeff())
    with open_nc(path) as ds:
        _check(ds, path, ("ua", "va"), ((ny, nx), (ny, nx)))
        has_u = "u" in ds.variables and "v" in ds.variables
    if has_u:
        with open_nc(path, "r+") as ds:
            _check(ds, path, ("u", "v"), ((ny + 1, nx), (ny, nx + 1)))
            u, v, ua, va = (nc_var(ds, n) for n in ("u", "v", "ua", "va"))
            log(f"ua_update_u {path}: {ua.shape[1]} levels, grid {nx}x{ny}, u and v updated, "
                f"{nthreads} threads")

            def write(idx, un, vn):
                ix = idx + (slice(None), slice(None))
                u[ix] = un.astype(u.dtype)
                v[ix] = vn.astype(v.dtype)

            pipeline(np.ndindex(*ua.shape[:-2]), _reader(ua, va), _to_fv3(rot), write, nthreads)
        return
    new_u_file(path, grid, rot, out_file, nthreads)


def _reader(ua, va):
    def read(idx):
        ix = idx + (slice(None), slice(None))
        return np.asarray(ua[ix], np.float64), np.asarray(va[ix], np.float64)
    return read


def _to_fv3(rot):
    def compute(a, b):
        return rot.to_fv3(*stagger(a, b))
    return compute


def new_u_file(path, grid, rot, out_file, nthreads=1):
    """No u in path: write u, v and its other variables of 3 or more dimensions to a new file,
    dimensions named by size as the Fortran (xaxis_1 = nx, xaxis_2 = nx+1, yaxis_1 = ny+1,
    yaxis_2 = ny); the axes, u and v in the type of ua (double for the JEDI analysis), the other
    variables float, as the Fortran."""
    import netCDF4 as nc
    ny, nx = grid.ny, grid.nx
    if not out_file:
        i = path.find(".nc")
        out_file = (path[:i] if i > 1 else path) + ".ua2u.nc"
    if os.path.exists(out_file):
        os.remove(out_file)
    with open_nc(path) as ds, nc.Dataset(out_file, "w", format="NETCDF4") as out:
        ua = nc_var(ds, "ua")
        nt, nz = ua.shape[0], ua.shape[1]
        log(f"ua_update_u {path}: no u, writing u, v and the other variables to {out_file}")
        dt = "f4"
        duv = "f8" if ua.dtype == np.float64 else "f4"   # the Fortran's xtype of ua
        for name, n in (("xaxis_1", nx), ("xaxis_2", nx + 1), ("yaxis_1", ny + 1), ("yaxis_2", ny),
                        ("zaxis_1", nz), ("Time", nt)):
            out.createDimension(name, n)
            out.createVariable(name, duv, (name,))[:] = np.arange(1, n + 1, dtype=np.float32)
        ou = out.createVariable("u", duv, ("Time", "zaxis_1", "yaxis_1", "xaxis_1"))
        ov = out.createVariable("v", duv, ("Time", "zaxis_1", "yaxis_2", "xaxis_2"))
        va = nc_var(ds, "va")

        def write(idx, un, vn):
            ix = idx + (slice(None), slice(None))
            ou[ix] = un
            ov[ix] = vn

        pipeline(np.ndindex(nt, nz), _reader(ua, va), _to_fv3(rot), write, nthreads)
        for name, v in ds.variables.items():
            if v.ndim < 3 or name in out.variables:
                continue
            sy, sx = v.shape[-2:]
            dims = ("Time",) if v.ndim == 3 else ("Time", "zaxis_1")
            dims = dims +("yaxis_1" if sy == ny + 1 else "yaxis_2", "xaxis_2" if sx == nx + 1 else "xaxis_1")
            if v.ndim > 4 or tuple(len(out.dimensions[d]) for d in dims) != v.shape:
                log(f"  WARNING: {name}{v.shape} not copied (dimensions)")
                continue
            log(f"  --- writing {name}{dims}")
            o = out.createVariable(name, dt, dims)
            o.setncatts({"units": "-", "long_name": "-"})          # as the Fortran write_nc_data
            for idx in np.ndindex(*v.shape[:-2]):
                o[idx] = np.asarray(nc_var(ds, name)[idx], np.float32)
        out.setncattr("File-type", "HAFS_datool file")
        out.setncattr("Created_date", time.strftime("%Y%m%d"))
