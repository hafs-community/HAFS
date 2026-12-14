"""
DA increments (analysis - background) with a Fourier wave-number filter around the storm, with
MPI (hafs_datool.x fftw_iau, sub_hafsfftw_iau.f90 and sub_decom.f90).

authors and history:
     -- 202401, Xu Lu added hafs increment calculation for IAU (Fortran sub_hafsfftw_iau.f90)
     -- 202409, JungHoon Shin added FFTW spectral filter for increments
     -- 202410, Yonghui Weng re-coded the Fortran subroutine
     -- 202611, Python version created by Yonghui Weng

    srun --ntasks=${SLURM_NTASKS} python -u -m hafs_datool fftw_iau \
        --an_file RESTART_analysis_merge/20241005.180000.fv_core.res.nest02.tile2.nc \
                  RESTART_analysis_merge/20241005.180000.fv_tracer.res.nest02.tile2.nc \
        --bg_file RESTART_init/20241005.180000.fv_core.res.nest02.tile2.nc \
                  RESTART_init/20241005.180000.fv_tracer.res.nest02.tile2.nc \
        --in_grid RESTART_init/grid_mspec.nest02_2024_10_05_18.tile2.nc --tcvital tmpvit \
        --vars u:v:delp:DZ:T:sphum --wave_num 2 [--out_file analysis_inc_nest02.nc]

--an_file and --bg_file take one or more files, in pairs (the Fortran takes one pair per call;
exhafs_merge.sh calls it for fv_core and then fv_tracer into the same --out_file).

For every selected variable (--vars, ':' or ',' separated, default all) and level:
  increment = analysis - background; u, v (D-grid) as earth winds when --in_grid is given.
  --wave_num N, |N| < 99: the increment is filtered around the storm (--tcvital) in a
     (2R+1)^2 window, R = min(380, distance of the storm to the domain edge, nx/2-1, ny/2-1) grid
     points, whose outer 10 points are set to 0: N >= 0 keeps wave numbers 0..N, N < 0 only |N|.
     Winds are filtered as tangential and radial winds. Outside the circle of radius R the
     increment is 0.
  otherwise: the outer 10 (first) and 11 (last) rows and columns of the increment are set to 0.
Output
  --out_file: the increments on the T points, appended to the file if it exists: u_inc, v_inc
     (earth winds, averaged from the u and v points), delz_inc (DZ), and {name}_inc for the others,
     float (zaxis_1, yaxis_1, xaxis_1).
  without --out_file: each --an_file is updated IN PLACE with background + increment, also where
     the increment is 0 (there the analysis becomes the background).

The storm is the --tcvital record at --in_date (--storm_id, else the first storm), or without
--in_date the last record of the file, as the Fortran does.

Geometry (--geometry)
  fortran (default): as sub_hafsfftw_iau.f90, which has these offsets:
    * the storm's grid point comes from grid_lont(j, i), grid_latt(j, i) with i along x and j
      along y, i.e. the transposed point (x and y swapped; square grids only);
    * the winds are turned to tangential/radial winds about the window point (tc_x, tc_y)
      instead of the window centre (R+1, R+1), and the circle that keeps the scalar increments is
      centred at (tc_y, tc_x): both 1 point from the centre when the storm is at the nest centre;
    * transi (sub_decom.f90) reconstructs the value 1 half grid length and 1 deg too far
      (see decom.py).
  centered: the nearest T point to the storm, the window centre for the winds and the circle, and
    transi without the offsets.

Differences from the Fortran: double precision (the filtered increments agree to ~1e-6
relative); a storm closer than 11 points to the domain edge is an error (the Fortran reads
outside its arrays).
"""

import argparse
import os
import sys
import time
import traceback
from datetime import datetime

os.environ.setdefault("HDF5_USE_FILE_LOCKING", "FALSE")   # before HDF5 loads

import numpy as np

from . import parallel as par
from .decom import Decom
from .grids import Grid, nc_var, open_nc
from .parallel import assign_units, log
from .remap import earth_dist
from .tcvitals import _vit_latlon, _vit_time, read_tcvitals, valid_storm_id
from .winds import earthuv2fv3, fv3uv2earth

FWD_RADIUS = 380      # largest filter radius, grid points
EDGE = 10             # window points set to 0 at each edge
COST = {"wind": 2.5, "scalar": 1.0}


def main():
    args = parse_args()          # before MPI starts, so --help works without srun
    par.init()
    try:
        run(args)
    except Exception:
        sys.stdout.flush()
        print(f"FATAL ERROR on rank {par.RANK}:\n{traceback.format_exc()}", file=sys.stderr, flush=True)
        par.comm.Abort(1)


def parse_args():
    ap = argparse.ArgumentParser(prog="hafs_datool fftw_iau", description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--an_file", nargs="+", required=True, help="analysis restart file(s)")
    ap.add_argument("--bg_file", nargs="+", required=True, help="background restart file(s), one per --an_file")
    ap.add_argument("--in_grid", default=None, help="grid file of the restarts (grid_spec or grid_mspec)")
    ap.add_argument("--tcvital", default=None, help="TC-vitals file with the storm")
    ap.add_argument("--in_date", default=None, help="yyyymmddhh of the storm record (default: the last record)")
    ap.add_argument("--storm_id", default=None, help="storm of --tcvital at --in_date (default: the first)")
    ap.add_argument("--out_file", default=None, help="increment file; without it --an_file is updated in place")
    ap.add_argument("--wave_num", type=int, default=-999,
                    help="N >= 0: wave numbers 0..N; N < 0: only |N|; |N| >= 99: no filter (default)")
    ap.add_argument("--vars", default="all", help="variables, ':' or ',' separated (default all)")
    ap.add_argument("--geometry", choices=["fortran", "centered"], default="fortran",
                    help="storm point, rotation centre and transi offsets as the Fortran (default) or centred")
    ap.add_argument("--max_mem_gb", type=float, default=4.0, help="merged data a rank keeps before writing")
    ap.add_argument("--debug_level", type=int, default=1)
    args = ap.parse_args()
    if len(args.an_file) != len(args.bg_file):
        ap.error(f"--an_file: {len(args.an_file)} files, --bg_file: {len(args.bg_file)}")
    return args


# ---------------------------------------------------------------- storm
def storm_centre(args):
    """(lon, lat, text) of the storm, or None without --tcvital."""
    if not args.tcvital:
        return None
    if args.in_date:
        ind = args.in_date.replace(".", "")[:10]
        storms = read_tcvitals(args.tcvital, ind)
        if args.storm_id:
            storms = [s for s in storms if s["id"].upper() == args.storm_id.upper()]
        if not storms:
            raise ValueError(f"no storm {args.storm_id or ''} in {args.tcvital} at {ind}")
        st = storms[0]
        return st["lon_t"], st["lat_t"], f"{st['id']} at {ind} ({st['how']})"
    last = None                     # rd_interp_besttrack without a date: the last record
    with open(args.tcvital) as fh:
        for line in fh:
            p = line.split()
            if len(p) < 13:
                continue
            try:
                _vit_time(p)
                lat, lon = _vit_latlon(p)
            except ValueError:
                continue
            if not valid_storm_id(p[1]):
                continue
            if args.storm_id and p[1].upper() != args.storm_id.upper():
                continue
            last = (lon, lat, f"{p[1]} {p[3]} {p[4]} (last record)")
    if last is None:
        raise ValueError(f"no storm record in {args.tcvital}")
    return last


def earth_dist_f32(lon1, lat1, lon2, lat2):
    """earth_dist of sub_tools.f90 in single precision (acos form, pid = 3.14159/180): near the
    storm several points get the same distance, and the first one is taken."""
    f = np.float32
    pid = f(3.14159) / f(180.0)
    lon1, lat1, lon2, lat2 = (np.asarray(x, f) for x in (lon1, lat1, lon2, lat2))
    pro = np.sin(lat1 * pid) * np.sin(lat2 * pid) + np.cos(lat1 * pid) * np.cos(lat2 * pid) * np.cos((lon2 - lon1) * pid)
    return np.where(np.abs(pro) > 1, f(0.0), f(6374.0e3) * np.arccos(np.clip(pro, -1, 1)))


def storm_point(grid, lon, lat, geometry):
    """1-based (tc_x, tc_y): the T point nearest to the storm; geometry fortran: the transposed
    point that sub_hafsfftw_iau.f90 finds with grid_lont(j, i), grid_latt(j, i), single precision."""
    if geometry == "fortran":
        if grid.nx != grid.ny:
            raise ValueError(f"--geometry fortran: the Fortran storm search needs a square grid "
                             f"({grid.nx}x{grid.ny}); use --geometry centered")
        d = earth_dist_f32(grid.lont, grid.latt, lon % 360.0, lat)
        j, i = np.unravel_index(np.argmin(d.T), d.shape)   # dis(n) = d(x = j, y = i), first minimum
        return int(i) + 1, int(j) + 1
    d = earth_dist(grid.lont, grid.latt, lon, lat)            # (ny, nx)
    y, x = np.unravel_index(np.argmin(d), d.shape)
    return int(x) + 1, int(y) + 1


# ---------------------------------------------------------------- plan
def wanted(vars_, name):
    if vars_.strip().lower() in ("all", ""):
        return True
    return name in vars_.replace(",", ":").split(":")


def make_plan(args, grid):
    """Work units: (file pair, variable, level), with what is written for each."""
    units, files, notes = [], [], []
    nz_out = None
    gdims = None if grid is None else (grid.nx, grid.nx + 1, grid.ny, grid.ny + 1)
    for f, (an, bg) in enumerate(zip(args.an_file, args.bg_file)):
        for p in (an, bg):
            if not os.path.exists(p):
                raise FileNotFoundError(p)
        files.append((an, bg))
        with open_nc(bg) as bd, open_nc(an) as ad:
            for name, v in bd.variables.items():
                if not wanted(args.vars, name) or v.ndim < 2 or name in ("v", "va"):
                    continue
                if v.ndim > 4:
                    notes.append(f"{name}{v.shape}: more than 4 dimensions, skipped")
                    continue
                ix, jx = v.shape[-1], v.shape[-2]
                if gdims is not None and ix not in gdims:
                    notes.append(f"{name}{v.shape}: does not match the grid, skipped")
                    continue
                kind = "wind" if name in ("u", "ua") else "scalar"
                if (args.out_file and grid is not None and kind == "scalar"
                        and (jx, ix) != (grid.ny, grid.nx)):
                    notes.append(f"{name}{v.shape}: not on the T points, not written to {args.out_file}")
                    continue
                vname = "v" + name[1:] if kind == "wind" else None
                for n in [name] + ([vname] if vname else []):
                    if n not in ad.variables or n not in bd.variables:
                        raise ValueError(f"{n} is not in both {an} and {bg}")
                # Fortran levels: 4-D (Time, z, y, x) -> k = z; 3-D (a, y, x) -> k = a; 2-D -> 1 level
                kx = v.shape[-3] if v.ndim >= 3 else 1
                if kx > 1:
                    if nz_out is not None and nz_out != kx and args.out_file:
                        raise ValueError(f"{name}: {kx} levels, the increment file has zaxis_1 = {nz_out}")
                    nz_out = nz_out or kx
                if kind == "wind":
                    outs = (["u_inc", "v_inc"] if name == "u" else ["ua_inc", "va_inc"])
                else:
                    outs = ["delz_inc" if name == "DZ" else f"{name}_inc"]
                for idx in np.ndindex(*v.shape[:-2]):
                    if v.ndim == 4 and idx[0] > 0:
                        continue                            # the Fortran writes time level 1 only
                    k = idx[-1] if v.ndim >= 3 else 0
                    units.append(dict(f=f, var=name, vvar=vname, kind=kind, idx=tuple(int(i) for i in idx),
                                      k=int(k), kx=kx, shape=v.shape[-2:],
                                      vshape=ad[vname].shape[-2:] if vname else None,
                                      dtype=ad[name].dtype.str, vdtype=ad[vname].dtype.str if vname else None,
                                      outs=outs))
    return dict(units=units, files=files, notes=notes, nz=nz_out)


# ---------------------------------------------------------------- filter
class Filter:
    """The window filter of hafsfftw_iau for one variable shape (Fortran (x, y) arrays)."""

    def __init__(self, args, tc, R0, ix, jx, cache):
        self.on = abs(args.wave_num) < 99
        if not self.on:
            return
        tcx, tcy = tc if tc else (-99, -99)
        R = min(R0, ix // 2 - 1, jx // 2 - 1)
        if tcy > jx or tcy < 1:
            tcy = jx // 2
        if tcx > ix or tcx < 1:
            tcx = ix // 2
        if R < EDGE + 1:
            raise ValueError(f"filter radius {R}: the storm at ({tcx}, {tcy}) is too close to the domain edge")
        self.R, self.tcx, self.tcy = R, tcx, tcy
        nx = 2 * R + 1
        lm = int(1.5 * nx)
        lm += 1 - lm % 2                                    # odd
        self.nx = nx
        key = (nx, lm, args.wave_num, args.geometry)
        if key not in cache:
            cache[key] = Decom(nx, lm, args.wave_num, centered=args.geometry == "centered")
        self.decom = cache[key]
        w = np.arange(1, nx + 1, dtype=np.float64)          # window index, 1-based
        X, Y = np.meshgrid(w, w, indexing="ij")             # [x, y]
        if args.geometry == "fortran":
            # rotation: xc = x - tc_x, yc = y - tc_y; circle of the scalars: xc = y - tc_x, yc = x - tc_y
            xc, yc = X - tcx, Y - tcy
            self.smask = np.hypot(Y - tcx, X - tcy) < R
        else:
            xc, yc = X - (R + 1), Y - (R + 1)
            self.smask = np.hypot(xc, yc) < R
        self.wmask = np.hypot(xc, yc) < R
        sta = np.mod(np.arctan2(yc, xc), 2 * np.pi)
        if args.geometry == "fortran":
            sta[(xc == 0) & (yc == 0)] = np.pi / 2              # its quadrant tests end at pi/2 there
        self.sin, self.cos = np.sin(sta), np.cos(sta)

    def window(self, a):
        """dat(11:nx-10, 11:nx-10) = a(tc_x-R+10 : tc_x+R-10, tc_y-R+10 : tc_y+R-10)."""
        R, nx, x, y = self.R, self.nx, self.tcx, self.tcy
        w = np.zeros((nx, nx))
        w[EDGE:nx - EDGE, EDGE:nx - EDGE] = a[x - R + EDGE - 1:x + R - EDGE, y - R + EDGE - 1:y + R - EDGE]
        return w

    def place(self, a, w):
        a[:] = 0.0
        R, x, y = self.R, self.tcx, self.tcy
        a[x - R - 1:x + R, y - R - 1:y + R] = w

    def scalar(self, inc):
        if not self.on:
            return edge_zero(inc)
        d = self.decom(self.window(inc))
        self.place(inc, np.where(self.smask, d, 0.0))
        return inc

    def wind(self, iu, iv):
        if not self.on:
            return edge_zero(iu), edge_zero(iv)
        u, v = self.window(iu), self.window(iv)
        vt = np.where(self.wmask, v * self.cos - u * self.sin, 0.0)
        vr = np.where(self.wmask, v * self.sin + u * self.cos, 0.0)
        vtr, vrr = self.decom(vt), self.decom(vr)
        self.place(iu, np.where(self.wmask, vrr * self.cos - vtr * self.sin, 0.0))
        self.place(iv, np.where(self.wmask, vrr * self.sin + vtr * self.cos, 0.0))
        return iu, iv


def edge_zero(a):
    """Fortran a(1:10,:) = a(:,1:10) = a(ix-10:ix,:) = a(:,jx-10:jx) = 0 on a (x, y) array."""
    a[:EDGE, :] = 0.0
    a[:, :EDGE] = 0.0
    a[-(EDGE + 1):, :] = 0.0
    a[:, -(EDGE + 1):] = 0.0
    return a


# ---------------------------------------------------------------- units
def read2d(ds, name, idx):
    return np.asarray(nc_var(ds, name)[idx + (slice(None), slice(None))], np.float64)


def do_unit(u, ad, bd, filt, C, to_file):
    """Returns the arrays written for unit u: the increments on the T points (to_file) or the
    analysis background + increment, in the file's (y, x) layout."""
    idx = u["idx"]
    if u["kind"] == "scalar":
        a, b = read2d(ad, u["var"], idx), read2d(bd, u["var"], idx)
        inc = filt[u["shape"]].scalar((a - b).T).T        # filter on (x, y) as the Fortran
        if to_file:
            return [inc.astype(np.float32)]
        return [(b + inc).astype(np.dtype(u["dtype"]))]
    au, av = read2d(ad, u["var"], idx), read2d(ad, u["vvar"], idx)
    bu, bv = read2d(bd, u["var"], idx), read2d(bd, u["vvar"], idx)
    if u["var"] == "u" and C is not None:                 # D-grid -> earth winds on the u, v points
        au, av = fv3uv2earth(au, av, C)
        bu, bv = fv3uv2earth(bu, bv, C)
    iu, iv = filt[u["shape"]].wind((au - bu).T, (av - bv).T)
    iu, iv = iu.T, iv.T                                   # (y, x)
    if to_file:
        if u["var"] == "u":                               # u points (ny+1, nx), v points (ny, nx+1) -> T
            return [(0.5 * (iu[:-1, :] + iu[1:, :])).astype(np.float32),
                    (0.5 * (iv[:, :-1] + iv[:, 1:])).astype(np.float32)]
        return [iu.astype(np.float32), iv.astype(np.float32)]
    nu, nv = bu + iu, bv + iv
    if u["var"] == "u" and C is not None:
        nu, nv = earthuv2fv3(nu, nv, C)
    return [nu.astype(np.dtype(u["dtype"])), nv.astype(np.dtype(u["vdtype"]))]


def targets(u, to_file):
    """[(file key, variable, index)] that do_unit's arrays go to."""
    if to_file:
        ix = (u["k"],) if u["kx"] > 1 else ()
        return [("out", n, ix + (slice(None), slice(None))) for n in u["outs"]]
    full = u["idx"] + (slice(None), slice(None))
    names = [u["var"]] + ([u["vvar"]] if u["vvar"] else [])
    return [(u["f"], n, full) for n in names]


# ---------------------------------------------------------------- output file
def prepare_out_file(path, plan, ny, nx):
    """Create the increment file (or open the existing one) with its dimensions and variables."""
    import netCDF4 as nc
    exists = os.path.exists(path)
    with nc.Dataset(path, "a" if exists else "w", format="NETCDF4") as ds:
        dims = {"xaxis_1": nx, "yaxis_1": ny}
        if plan["nz"]:
            dims["zaxis_1"] = plan["nz"]
        for name, n in dims.items():
            if name in ds.dimensions:
                if len(ds.dimensions[name]) != n:
                    raise ValueError(f"{path}: {name} = {len(ds.dimensions[name])}, expected {n}")
                continue
            ds.createDimension(name, n)
            v = ds.createVariable(name, "i4", (name,))
            v.units = "-"
            v.long_name = name
            v[:] = np.arange(1, n + 1, dtype=np.int32)
        if not exists:
            ds.setncattr("File-type", "HAFS_datool file")
            ds.setncattr("Created_date", datetime.now().strftime("%Y%m%d"))
        for u in plan["units"]:
            for n in u["outs"]:
                if n in ds.variables:
                    continue
                v = ds.createVariable(n, "f4", (("zaxis_1",) if u["kx"] > 1 else ()) + ("yaxis_1", "xaxis_1"))
                v.units = "m/s" if u["kind"] == "wind" else "-"
                v.long_name = "DZ_inc" if n == "delz_inc" else n


# ---------------------------------------------------------------- main
def run(args):
    t0 = time.time()
    to_file = bool(args.out_file)
    grid = Grid(args.in_grid) if args.in_grid else None
    C = grid.uv_coeff() if grid else None
    tc, R0 = None, FWD_RADIUS
    if abs(args.wave_num) < 99 and grid is not None:
        sc = storm_centre(args)
        if sc is None:
            log("WARNING: no --tcvital: the filter window is centred on the domain")
        else:
            lon, lat, text = sc
            tcx, tcy = storm_point(grid, lon, lat, args.geometry)
            tc = (tcx, tcy)
            R0 = min(FWD_RADIUS, tcx - 1, grid.nx - tcx, tcy - 1, grid.ny - tcy)
            log(f"storm {text}: {lon:.2f} {lat:.2f}, grid point ({tcx}, {tcy}) (--geometry {args.geometry}), "
                f"filter radius {R0}")
    elif abs(args.wave_num) < 99:
        log("WARNING: no --in_grid: winds are not rotated and the filter window is centred on the domain")

    plan = make_plan(args, grid) if par.RANK == 0 else None
    plan = par.comm.bcast(plan, root=0)
    units = plan["units"]
    log(f"{par.NPROC} ranks, {len(units)} units, wave number {args.wave_num}"
        + (" (no filter)" if abs(args.wave_num) >= 99 else "")
        + (f", increments to {args.out_file}" if to_file else ", analysis files updated in place"))
    for msg in plan["notes"]:
        log(f"  WARNING: {msg}")
    if not units:
        log("nothing to do")
        return
    if to_file:
        ny, nx = (grid.ny, grid.nx) if grid else next(
            (u["shape"] for u in units if u["kind"] == "scalar"), (units[0]["shape"][0] - 1, units[0]["shape"][1]))
        if par.RANK == 0:
            prepare_out_file(args.out_file, plan, ny, nx)
        par.comm.Barrier()

    # filters per variable shape (Fortran dims ix = x, jx = y), Decom shared per window size
    cache, filt = {}, {}
    for u in units:
        if u["shape"] not in filt:
            jx, ix = u["shape"]
            filt[u["shape"]] = Filter(args, tc, R0, ix, jx, cache)
    if abs(args.wave_num) < 99:
        f0 = next(iter(filt.values()))
        log(f"window {f0.nx}x{f0.nx} around ({f0.tcx}, {f0.tcy}), R = {f0.R}")

    writer = 0
    owner = assign_units([COST[u["kind"]] for u in units], reserved={writer})
    nbytes = [sum(int(np.prod(s)) * 8 for s in ([u["shape"]] + ([u["vshape"]] if u["vshape"] else [])))
              for u in units]
    rounds, cur, mem = {}, {}, {}
    for k in sorted(range(len(units)), key=lambda k: (owner[k], k)):
        r = owner[k]
        if cur.get(r) is None or mem[r] + nbytes[k] > args.max_mem_gb * 1e9 and mem[r] > 0:
            cur[r] = cur.get(r, -1) + 1
            mem[r] = 0
        mem[r] += nbytes[k]
        rounds.setdefault(cur[r], []).append(k)

    for rnd in sorted(rounds):
        # ---- phase 1: read and compute
        t1 = time.time()
        mine = [k for k in rounds[rnd] if owner[k] == par.RANK]
        results = {}
        if mine:
            opened = {}
            for k in mine:
                f = units[k]["f"]
                if f not in opened:
                    opened[f] = (open_nc(plan["files"][f][0]), open_nc(plan["files"][f][1]))
                results[k] = [np.ascontiguousarray(a) for a in do_unit(units[k], *opened[f], filt, C, to_file)]
            for ad, bd in opened.values():
                ad.close()
                bd.close()
        t_p1 = par.comm.reduce(time.time() - t1, op=par.MPI.MAX, root=0)
        par.comm.Barrier()
        if par.RANK == 0:
            log(f"  round {rnd + 1}/{len(rounds)}: {len(rounds[rnd])} units computed (slowest rank {t_p1:.1f}s)")

        # ---- phase 2: the writer receives and writes
        t2 = time.time()
        reqs = []
        for k in mine:
            for m, a in enumerate(results[k]):
                reqs.append(par.comm.Isend(a, dest=writer, tag=2 * k + m))
        if par.RANK == writer:
            dss, nb = {}, 0
            try:
                for k in rounds[rnd]:
                    u = units[k]
                    for m, (fk, name, index) in enumerate(targets(u, to_file)):
                        if to_file:
                            shape, dt = (u["shape"] if u["var"] != "u" else (u["shape"][0] - 1, u["shape"][1])), "f4"
                        elif m == 0:
                            shape, dt = u["shape"], u["dtype"]
                        else:
                            shape, dt = u["vshape"], u["vdtype"]
                        buf = np.empty(shape, np.dtype(dt))
                        par.comm.Recv(buf, source=owner[k], tag=2 * k + m)
                        if fk not in dss:
                            dss[fk] = open_nc(args.out_file if fk == "out" else plan["files"][fk][0], "r+")
                        nc_var(dss[fk], name)[index] = buf
                        nb += buf.nbytes
            finally:
                for ds in dss.values():
                    ds.close()
            log(f"  round {rnd + 1}/{len(rounds)}: wrote {nb / 1e6:.1f} MB in {time.time() - t2:.1f}s")
        par.MPI.Request.Waitall(reqs)
        par.comm.Barrier()
        del results
    log(f"=== finished fftw_iau {args.out_file or ' '.join(args.an_file)}: {time.time() - t0:.1f}s ===")


if __name__ == "__main__":
    main()
