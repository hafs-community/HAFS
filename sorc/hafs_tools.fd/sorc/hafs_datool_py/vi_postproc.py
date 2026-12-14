"""
Merge HAFS vortex-initialization (VI) output into HAFS restart files, with MPI.

authors and history:
     -- 202112, Fortran sub_hafsvi_proc.f90 created by Yonghui Weng
     -- 202307, JungHoon Shin added vi_cloud
     -- 202411, Yonghui Weng added updating ua/va in hafsvi_postproc
     -- 202611, Python version created by Yonghui Weng: several VI files in one call,
                increment and hybrid merges
     -- 202611, the merge of a work unit in functions shared with hafsvi, by Yonghui Weng
     -- 202611, netCDF VI files (vi_io schema), by Yonghui Weng

Python port of hafsvi_postproc (hafs_datool, sub_hafsvi_proc.f90) that takes
any number of VI files in one call. Storms are merged in the order given,
which is what running the Fortran tool once per storm in that order does.
The restart files in --out_dir are updated IN PLACE: copy them first.

    srun -n 192 python -m hafs_datool hafsvi_postproc \
        --in_file storm1_12L/storm_anl.nc storm2_13L/storm_anl.nc \
        --out_dir RESTART_vi --in_date 2025092918 \
        --vi_cloud 2 --relaxzone 30 --interpolation_points 5 --nestdoms 0 \
        --vi_inp vi_prep/init/vi_inp_0p02_12L.nc vi_prep/init/vi_inp_0p02_13L.nc

Merges (--merge; --vi_inp gives one VI input file per --in_file)
  replace   (default without --vi_inp) the VI values replace the restart values
            in each VI box, storm after storm, as in the Fortran.
  increment each storm's VI change, storm_anl - its own vi_inp (the
            hafsvi_preproc file the VI started from, same grid), is added:
            new = restart + sum(w * (anl - inp)).
  hybrid    (default with --vi_inp) replace in each storm's core, add the
            increment outside it: each storm adds sum(w * (anl - ref)),
            ref = c*restart + (1-c)*inp, with c = 1 within R1 km of the storm
            centre, 0 beyond R2 (--core_radius R1 R2, default 333.7 556.2 =
            3 and 5 deg), linear in
            between; R2 is at most half the distance to the nearest other
            storm (R1 at most 0.6*R2), so cores never overlap.
  All storms' changes are taken against the original restart and added, so
  storms whose VI boxes overlap add up: with every storm's VI made from the
  same restart (hafsvi_preproc for all storms at once), replacing values would
  let a later storm's box restore an earlier storm's old vortex. The core
  replace of the hybrid keeps each storm's vortex exactly as its VI analysis;
  increments alone keep restart detail the VI grid cannot hold, e.g. part of an
  eyewall the VI moved and weakened. Tracers are kept >= 0.
  Terrain in the core (--core_terrain): the VI never changes surface height, but
  replacing phis, delp and DZ in the core would put the VI grid's terrain
  (restart -> VI grid -> restart, up to ~75 m off over mountains) and the
  surface pressure on it into the restart. With keep (default) these three take
  the increment everywhere: the restart terrain is unchanged and the column gets
  the VI's pressure and thickness change. src: replace them in the core too
  (the former value vi is still accepted).

Method (as in the Fortran)
  * Every restart point (T, D-grid u and v points separately) that falls in
    a 0.1-deg search bin holding VI points (+-1 bin halo) takes the nearest
    VI point listed in its bin (search_nearst_grid) and that point's 4
    neighbours (5-point stencil), weighted by exp(-r/2 km) and normalized.
  * Within --relaxzone VI grid rows of the VI domain edge the VI weight
    ramps down to 0: new = (1-dw)*VI + dw*restart, dw = (relax-n)/relax.
  * T, sphum, W, cloud tracers come from the VI level directly; DZ and delp
    from layer differences of z/phalf; phis from g*z at the surface. VI level 0
    is the lowest, restart zaxis_1=1 the top.
  * Winds: restart D-grid u,v are rotated to earth u,v, merged with VI U1,V1,
    then rotated back. ua/va become the average of the merged earth winds.

0E longitude fixes (hafs_datool_20261022): every grid is made continuous
around its own centre, the VI grid is recomputed in double precision from the
VI header, and the VI longitudes are shifted into the restart grid's 360-deg
period, so domains crossing the 0 meridian are handled.

Differences from the Fortran
  * Great-circle distances in double precision. The Fortran earth_dist is
    single precision, which quantizes distances under ~3 km to 0, 2.2 km,
    3.1 km, ... (acos of a float32 near 1), so its "nearest" point and
    5-point weights there are largely rounding noise. Results agree with the
    Fortran up to that grid-scale (~2 km) interpolation noise.
  * Every variable is changed only in the box where VI weights apply (plus a
    1-point halo for the winds); outside it the restart is left untouched.
    I/O covers the box rows at full width (one contiguous read/write per
    level, ~4x faster than writing the box itself), with the restart's own
    values outside the box columns.
    For T, sphum, W, DZ, delp, tracers and phis the Fortran rewrites the same
    values there. For the winds it does not: the Fortran rewrites u, v with
    rounding changes (and edge-row changes) and recomputes ua, va over the
    whole domain. --winds_full_domain restores that (u, v, ua, va written on
    full levels; 13.6 GB more fv_core writes), matching the Fortran output
    everywhere. Inside the box the results are the same either way; ua, va
    jump at the box edge from the recomputed to the model's values.
  * A restart point without any valid VI or restart value keeps its restart
    value (the Fortran writes 9.999e20); the number of such points is reported.

Parallel layout
  Phase 0: weights for each (storm, grid) on separate ranks, broadcast.
  Phase 1: (variable, level) work units spread over all ranks; each rank
           reads its restart slabs and VI slabs and merges all storms.
  Phase 2: one writer rank per restart file receives the merged slabs and
           writes them (netCDF4-python here has no working parallel writes).
"""

import os
import sys
import time

os.environ.setdefault("HDF5_USE_FILE_LOCKING", "FALSE")   # before HDF5 loads

import argparse

import numpy as np
import netCDF4 as nc

from . import parallel as par
from .constants import DEG_KM, G, VMIN, VMAX
from .grids import center, grid_var, nc_var, nint, read_grid, restart_files
from .parallel import assign_units, bcast_weights, log
from .remap import check_core_radius, earth_dist, grid_weights, merge, merge_increment, union_box
from .vi_io import ViNC, cloud_names
from .winds import earthuv2fv3, fv3uv2earth, uv_coeff

# restart variable: (file, name, VI variable, "level" | "layer")
#   level: value on VI level k;  layer: X(k) - X(k+1) of the nz+1 interface variable
SCALARS = [
    ("core", "T", "t", "level"),
    ("tracer", "sphum", "q", "level"),
    ("core", "W", "w", "level"),
    ("core", "DZ", "z", "layer"),
    ("core", "delp", "phalf", "layer"),
    ("tracer", "liq_wat", "qc", "level"),     # vi_cloud >= 1
    ("tracer", "rainwat", "qr", "level"),
    ("tracer", "ice_wat", "qi", "level"),
    ("tracer", "snowwat", "qs", "level"),
    ("tracer", "graupel", "qg", "level"),
    ("tracer", "ice_nc", "nci", "level"),     # vi_cloud == 2 (Thompson)
    ("tracer", "rain_nc", "ncr", "level"),
]
NSCALAR = {"0": 5, "1": 10, "2": 12}
COST = {"wind": 12.0, "scalar": 1.0, "phis": 1.0}   # rough relative run time


def check_vi_files(vis, inps, vi_cloud):
    """Checks of the VI output files (and VI input files, or None); raises ValueError."""
    nz = vis[0].nz
    need = {"lon", "lat", "u", "v", "t", "q", "w", "z", "phalf", *cloud_names(vi_cloud)}
    for vi in [*vis, *(inps or [])]:
        if need - vi.vars:
            raise ValueError(f"{vi.path}: no {sorted(need - vi.vars)} (vi_cloud={vi_cloud})")
    for vi in vis:
        if vi.nz != nz:
            raise ValueError(f"{vi.path}: nz={vi.nz} differs from {vis[0].path}")
    for vi, ip in zip(vis, inps or []):
        same = (ip.nx, ip.ny, ip.nz) == (vi.nx, vi.ny, vi.nz) and all(
            abs(getattr(ip, a) - getattr(vi, a)) < 1e-4 for a in ("lon1", "lat1", "lon2", "lat2", "cen_lon", "cen_lat"))
        if not same:
            raise ValueError(f"--vi_inp {ip.path} is not on the grid of {vi.path}")


def storm_cores(vis, core_radius):
    """Hybrid merge: (centre lon, lat, r1, r2) of each storm, cores kept apart (r2 <= half the
    distance to the nearest other storm, r1 <= 0.6 r2), and log lines."""
    cores, msgs = [], []
    for n, vi in enumerate(vis):
        dmin = min([earth_dist(vi.cen_lon, vi.cen_lat, o.cen_lon, o.cen_lat) / 1000.0
                    for m, o in enumerate(vis) if m != n] or [np.inf])
        r2 = min(core_radius[1], 0.5 * dmin)
        r1 = min(core_radius[0], 0.6 * r2)
        cores.append((vi.cen_lon, vi.cen_lat, r1, r2))
        msgs.append(f"  storm {n + 1}: core weight 1 within {r1:.1f} km, 0 beyond {r2:.1f} km"
                    + (f" (nearest storm {dmin:.0f} km)" if np.isfinite(dmin) else ""))
    return cores, msgs


def vi_weights(vi, grid_path, g, relax, points, core=None, lont_c=None):
    """Weights VI grid -> restart grid g (T, U, V) of grid_path, as grid_weights; None if the VI
    domain does not touch it. lont_c: centre longitude of the restart T grid (read if None)."""
    hlon, hlat, vlon, vlat = vi.lonlat()
    # VI longitudes into the restart grid's 360-period (hafsvi_postproc,
    # hafs_datool_20261022): restart T-grid centre vs VI grid centre
    if lont_c is None:
        lont_c = center(read_grid(grid_path, "T")[0])
    shift = 360.0 * nint((lont_c - float(hlon[hlon.shape[0] // 2, hlon.shape[1] // 2])) / 360.0)
    hlon, vlon = hlon + shift, vlon + shift
    slon, slat = (vlon, vlat) if g == "T" else (hlon, hlat)
    dlon, dlat = read_grid(grid_path, g)
    return grid_weights(slon, slat, dlon, dlat, relax, points, core)


def wind_box(W, nvi, ny, nx):
    """Wind box in T-grid indices (j0, j1, i0, i1): every T, u and v point any storm changes,
    extended so ua (mean of u rows j, j+1) and va (mean of v columns i, i+1) are covered, plus a
    1-point halo; None if no storm touches the grid. u is written on rows j0:j1+1, v on columns
    i0:i1+1, ua/va on the box itself."""
    parts = []
    for s in range(nvi):
        for g in ("T", "U", "V"):
            b = W.get((s, g))
            if b is not None:
                parts.append((b["j0"] - 1 - (g == "U"), b["j1"] + 1, b["i0"] - 1 - (g == "V"), b["i1"] + 1))
    if not parts:
        return None
    return (max(0, min(p[0] for p in parts)), min(ny, max(p[1] for p in parts)),
            max(0, min(p[2] for p in parts)), min(nx, max(p[3] for p in parts)))


def plan_units(nz, vi_cloud, boxT, boxW, winds_full_domain=False):
    """Work units: ("wind", k), ("scalar", SCALARS index, k), ("phis",); k restart level."""
    units = []
    if winds_full_domain or boxW is not None:
        units += [("wind", k) for k in range(nz)]
    if boxT is not None:
        units += [("scalar", v, k) for v in range(NSCALAR[vi_cloud]) for k in range(nz)]
        units.append(("phis",))
    return units


def unit_targets(unit, boxT, boxW, ny, nx, winds_full_domain=False):
    """[(file key, var, index tuple, shape)] written for a unit."""
    kind = unit[0]
    if kind == "wind":
        k = unit[1]
        if winds_full_domain:
            return [("core", "u", (0, k), (ny + 1, nx)), ("core", "v", (0, k), (ny, nx + 1)),
                    ("core", "ua", (0, k), (ny, nx)), ("core", "va", (0, k), (ny, nx))]
        # rows of the wind box at full width (one contiguous write per level)
        j0, j1 = boxW[:2]
        return [("core", "u", (0, k, slice(j0, j1 + 1), slice(None)), (j1 + 1 - j0, nx)),
                ("core", "v", (0, k, slice(j0, j1), slice(None)), (j1 - j0, nx + 1)),
                ("core", "ua", (0, k, slice(j0, j1), slice(None)), (j1 - j0, nx)),
                ("core", "va", (0, k, slice(j0, j1), slice(None)), (j1 - j0, nx))]
    j0, j1 = boxT[:2]
    sl = (slice(j0, j1), slice(None))
    if kind == "phis":
        return [("core", "phis", (0,) + sl, (j1 - j0, nx))]
    fkey, name = SCALARS[unit[1]][:2]
    return [(fkey, name, (0, unit[2]) + sl, (j1 - j0, nx))]


def merge_unit(unit, ctx):
    """Read, merge all storms and return the arrays unit_targets() writes for one work unit.

    ctx: vis, inps (VI input files or None: replace merge), W {(storm, grid): weights}, C (wind
    rotation coefficients; wind units), nz, boxT, boxW, winds_full_domain, core_mass, ds_in
    {"core", "tracer": open datasets}, nmiss {var: points without valid data} (updated).
    """
    vis, inps, W, nz, ds_in = ctx["vis"], ctx["inps"], ctx["W"], ctx["nz"], ctx["ds_in"]
    nmiss = ctx["nmiss"]
    if unit[0] == "wind":
        C = ctx["C"]
        kk = unit[1]
        k = nz - 1 - kk                       # VI level (0 = lowest)
        u0 = np.asarray(nc_var(ds_in["core"], "u")[0, kk], np.float32)
        v0 = np.asarray(nc_var(ds_in["core"], "v")[0, kk], np.float32)
        uu, vv = u0.astype(np.float64), v0.astype(np.float64)
        if inps:
            # earth-wind changes of all storms against the original winds, then
            # the D-grid and A-grid winds get the rotated / averaged change
            ue0, ve0 = fv3uv2earth(uu, vv, C)
            ue, ve = ue0.copy(), ve0.copy()
            for s, vi in enumerate(vis):
                if W[s, "U"] is not None:
                    merge_increment(vi.slabs("u", k)[0], inps[s].slabs("u", k)[0], ue, ue0, W[s, "U"])
                    merge_increment(vi.slabs("v", k)[0], inps[s].slabs("v", k)[0], ve, ve0, W[s, "V"])
            due, dve = ue - ue0, ve - ve0
            du, dv = earthuv2fv3(due, dve, C)
            uu, vv = uu + du, vv + dv
            ua = np.asarray(nc_var(ds_in["core"], "ua")[0, kk], np.float64) + 0.5 * (due[:-1, :] + due[1:, :])
            va = np.asarray(nc_var(ds_in["core"], "va")[0, kk], np.float64) + 0.5 * (dve[:, :-1] + dve[:, 1:])
        for s, vi in enumerate(vis if not inps else []):
            ue, ve = fv3uv2earth(uu, vv, C)
            if W[s, "U"] is not None:
                merge(vi.slabs("u", k)[0], ue, W[s, "U"])
                merge(vi.slabs("v", k)[0], ve, W[s, "V"])
            ua = 0.5 * (ue[:-1, :] + ue[1:, :])
            va = 0.5 * (ve[:, :-1] + ve[:, 1:])
            uu, vv = earthuv2fv3(ue, ve, C)
            # round to float32 between storms, as the Fortran does by
            # writing the file after each storm
            uu = uu.astype(np.float32).astype(np.float64)
            vv = vv.astype(np.float32).astype(np.float64)
        out = [uu, vv, ua, va]
        if not ctx["winds_full_domain"]:
            # rows j0:j1 at full width: the restart's own values, with the
            # wind box columns replaced (the file is unchanged outside the box)
            j0, j1, i0, i1 = ctx["boxW"]
            ou, ov = u0[j0:j1 + 1].copy(), v0[j0:j1].copy()
            oua = np.asarray(nc_var(ds_in["core"], "ua")[0, kk, j0:j1, :], np.float32)
            ova = np.asarray(nc_var(ds_in["core"], "va")[0, kk, j0:j1, :], np.float32)
            ou[:, i0:i1] = uu[j0:j1 + 1, i0:i1]
            ov[:, i0:i1 + 1] = vv[j0:j1, i0:i1 + 1]
            oua[:, i0:i1] = ua[j0:j1, i0:i1]
            ova[:, i0:i1] = va[j0:j1, i0:i1]
            out = [ou, ov, oua, ova]
        return [np.ascontiguousarray(a, dtype=np.float32) for a in out]
    # rows of the VI box at full width: one contiguous read/write per level;
    # merge() changes only the VI box columns
    j0, j1 = ctx["boxT"][:2]
    core_mass = ctx["core_mass"]
    if unit[0] == "phis":
        a = np.asarray(nc_var(ds_in["core"], "phis")[0, j0:j1, :], np.float32)
        a0 = a.copy()
        for s, vi in enumerate(vis):
            if inps:
                a64 = a.astype(np.float64)
                merge_increment(vi.slabs("z", 0)[0] * G, inps[s].slabs("z", 0)[0] * G, a64, a0, W[s, "T"], j0, 0,
                         core=core_mass)
                a = a64.astype(np.float32)
                continue
            n = merge(vi.slabs("z", 0)[0] * np.float32(G), a, W[s, "T"], j0, 0)
            nmiss["phis"] = nmiss.get("phis", 0) + n
        return [a]
    fkey, name, rec, how = SCALARS[unit[1]]
    kk = unit[2]
    k = nz - 1 - kk
    a = np.asarray(nc_var(ds_in[fkey], name)[0, kk, j0:j1, :], np.float32)
    a0 = a.copy()
    for s, vi in enumerate(vis):
        if how == "level":
            src = vi.slabs(rec, k)[0]
        else:
            z = vi.slabs(rec, k, 2)
            src = z[0] - z[1]
        if inps:
            if how == "level":
                ref = inps[s].slabs(rec, k)[0]
            else:
                z = inps[s].slabs(rec, k, 2)
                ref = z[0] - z[1]
            a64 = a.astype(np.float64)
            merge_increment(src, ref, a64, a0, W[s, "T"], j0, 0, core=core_mass or name not in ("DZ", "delp"))
            if fkey == "tracer":
                np.maximum(a64, 0.0, out=a64, where=(a64 >= VMIN) & (a64 <= VMAX))
            a = a64.astype(np.float32)
            continue
        n = merge(src, a, W[s, "T"], j0, 0)
        nmiss[name] = nmiss.get(name, 0) + n
    return [a]


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--in_file", nargs="+", required=True,
                    help="VI analyses (storm_anl.nc of vi_storm), merged in this order")
    ap.add_argument("--out_dir", required=True, help="restart folder, updated in place")
    ap.add_argument("--in_date", required=True, help="restart date yyyymmddhh, e.g. 2025092918")
    ap.add_argument("--nestdoms", type=int, default=0)
    ap.add_argument("--vi_cloud", choices=list(NSCALAR), default="0",
                    help="0: no cloud fields, 1: GFDL (5 cloud fields), 2: Thompson (+ice_nc, rain_nc)")
    ap.add_argument("--relaxzone", type=int, default=-99,
                    help="relax zone width in VI grid points (default: min(30, min(dims)/10))")
    ap.add_argument("--interpolation_points", type=int, default=5,
                    help="VI points per restart point, at most 5 (default 5)")
    ap.add_argument("--debug_level", type=int, default=1)
    ap.add_argument("--winds_full_domain", action="store_true",
                    help="write u, v, ua, va on full levels like the Fortran (default: VI box only)")
    ap.add_argument("--no_write", action="store_true", help="compute everything, write nothing")
    ap.add_argument("--vi_inp", nargs="+", default=None,
                    help="VI input of each storm (vi_inp_0p02_ID.nc, same order as --in_file), for the increment "
                         "and hybrid merges")
    ap.add_argument("--merge", choices=["replace", "increment", "hybrid"], default=None,
                    help="replace (Fortran), increment, or hybrid: replace in each storm's core, increments "
                         "outside (default: hybrid with --vi_inp, replace without)")
    ap.add_argument("--core_radius", nargs=2, type=float, default=[3.0 * DEG_KM, 5.0 * DEG_KM], metavar=("R1", "R2"),
                    help="hybrid merge: core weight 1 within R1, 0 beyond R2 km of the storm centre "
                         "(default 333.7 556.2 km = 3 and 5 deg)")
    ap.add_argument("--core_terrain", choices=["keep", "src", "vi"], default="keep",
                    help="hybrid merge: keep (default): phis, delp and DZ take the VI increment in the core too, so "
                         "the restart terrain is kept; src: replace them in the core (VI-grid terrain); "
                         "vi: former name of src")
    args = ap.parse_args()
    par.init()                   # after the arguments, so --help works without srun

    t_start = time.time()
    if not (len(args.in_date) == 10 and args.in_date.isdigit()):
        sys.exit(f"--in_date {args.in_date}: expected yyyymmddhh, e.g. 2025092918")
    date = f"{args.in_date[:8]}.{args.in_date[8:]}0000"     # restart file prefix
    files = restart_files(args.out_dir, date, args.nestdoms)
    for k in ("grid", "core", "tracer"):
        if not os.path.exists(files[k]):
            sys.exit(f"missing {files[k]}")
    vis = [ViNC(p) for p in args.in_file]
    nz = vis[0].nz
    mode = args.merge or ("hybrid" if args.vi_inp else "replace")
    if args.core_terrain == "vi":
        log("WARNING: --core_terrain vi is now --core_terrain src")
        args.core_terrain = "src"
    check_core_radius(args.core_radius)
    core_mass = args.core_terrain == "src"     # replace phis, delp, DZ in the hybrid core
    if mode != "replace" and not args.vi_inp:
        sys.exit(f"--merge {mode} needs --vi_inp")
    inps = None
    if args.vi_inp and mode != "replace":
        if len(args.vi_inp) != len(vis):
            sys.exit(f"--vi_inp: {len(args.vi_inp)} files for {len(vis)} --in_file files")
        inps = [ViNC(p) for p in args.vi_inp]
    try:
        check_vi_files(vis, inps, args.vi_cloud)
    except ValueError as e:
        sys.exit(str(e))
    with nc.Dataset(files["core"]) as ds:
        nzr = ds.dimensions["zaxis_1"].size
        ny, nx = ds["T"].shape[-2:]
    if nzr != nz:
        sys.exit(f"restart has {nzr} levels, VI has {nz}")
    relax = args.relaxzone
    if relax < 0:
        relax = min(30, int(min(vis[0].nx, vis[0].ny, nx, ny) / 10))
    log(f"{par.NPROC} ranks, {len(vis)} storm(s), restart {nx}x{ny}x{nz}, vi_cloud={args.vi_cloud}, "
        f"relaxzone={relax}, points={args.interpolation_points}, "
        f"merge: {mode}" + (f", core terrain: {args.core_terrain}" if mode == "hybrid" else ""))
    # hybrid merge: core radii per storm, cores kept apart (r2 <= half the distance to the nearest storm)
    cores = [None] * len(vis)
    if mode == "hybrid":
        cores, msgs = storm_cores(vis, args.core_radius)
        for m in msgs:
            log(m)
    for n, vi in enumerate(vis):
        log(f"  storm {n + 1}: {vi.path}  {vi.nx}x{vi.ny}x{vi.nz}  centre "
            f"{vi.cen_lon:.2f} {vi.cen_lat:.2f}" + (f"\n             minus {inps[n].path}" if inps else ""))

    # ---- phase 0: weights, one (storm, grid) per rank, then broadcast
    tasks = [(s, g) for s in range(len(vis)) for g in ("T", "U", "V")]
    W = {}
    mine = {}
    lont_c = None
    for t, (s, g) in enumerate(tasks):
        if t % par.NPROC == par.RANK:
            t0 = time.time()
            if lont_c is None:
                lont_c = center(read_grid(files["grid"], "T")[0])
            mine[t] = vi_weights(vis[s], files["grid"], g, relax, args.interpolation_points, cores[s], lont_c)
            if args.debug_level >= 2:
                print(f"  rank {par.RANK}: weights storm {s + 1} {g} {time.time() - t0:.1f}s", flush=True)
    for t, (s, g) in enumerate(tasks):
        W[s, g] = bcast_weights(mine.get(t), t % par.NPROC)
    del mine
    for s in range(len(vis)):
        b = W[s, "T"]
        log(f"  storm {s + 1}: VI weights on restart j {b['j0']}:{b['j1']} i {b['i0']}:{b['i1']}"
            if b else f"  storm {s + 1}: VI domain outside the restart domain")
    boxT = union_box([W[s, "T"] for s in range(len(vis))])
    boxW = wind_box(W, len(vis), ny, nx)
    if boxW is not None and not args.winds_full_domain:
        log(f"  winds written on j {boxW[0]}:{boxW[1]} i {boxW[2]}:{boxW[3]} (T grid)")
    log(f"phase 0 (weights) done: {time.time() - t_start:.1f}s")

    # ---- work units
    units = plan_units(nz, args.vi_cloud, boxT, boxW, args.winds_full_domain)
    # writers on the first node: a writer on another node than the one that
    # last wrote the files (the copy) ran 2x slower in testing (Lustre locks)
    writer = {"core": 0, "tracer": 1 % par.NPROC}
    owner = assign_units([COST[u[0]] for u in units], reserved=set(writer.values()))
    my_units = [u for u in range(len(units)) if owner[u] == par.RANK]

    def targets(u):
        """[(file, var, index tuple, shape)] written for unit u."""
        return unit_targets(units[u], boxT, boxW, ny, nx, args.winds_full_domain)

    # ---- phase 1: read, merge all storms, keep results in memory
    t1 = time.time()
    need_wind = any(units[u][0] == "wind" for u in my_units)
    for s in range(len(vis)):
        if not need_wind:
            W[s, "U"] = W[s, "V"] = None
        if all(units[u][0] == "wind" for u in my_units):
            W[s, "T"] = None
    if need_wind:
        with nc.Dataset(files["grid"]) as ds:
            ds.set_auto_mask(False)
            C = uv_coeff(grid_var(ds, "grid_lon"), grid_var(ds, "grid_lat"))
    ds_in = {}
    for key in ("core", "tracer"):
        ds_in[key] = nc.Dataset(files[key])
        ds_in[key].set_auto_mask(False)
    results = {}
    nmiss = {}
    ctx = dict(vis=vis, inps=inps, W=W, C=C if need_wind else None, nz=nz, boxT=boxT, boxW=boxW,
               winds_full_domain=args.winds_full_domain, core_mass=core_mass, ds_in=ds_in, nmiss=nmiss)
    for u in my_units:
        results[u] = merge_unit(units[u], ctx)
    for d in ds_in.values():
        d.close()
    del W
    t_p1 = par.comm.reduce(time.time() - t1, op=par.MPI.MAX, root=0)
    allmiss = par.comm.gather(nmiss, root=0)
    par.comm.Barrier()
    if par.RANK == 0:
        log(f"phase 1 (read + merge {len(units)} units) done: {time.time() - t_start:.1f}s "
            f"(slowest rank {t_p1:.1f}s)")
        miss = {}
        for d in allmiss:
            for k, v in d.items():
                if v:
                    miss[k] = miss.get(k, 0) + v
        if miss:
            log(f"WARNING: points without valid data kept their restart value: {miss}")

    # ---- phase 2: writers receive and write
    t2 = time.time()
    if args.no_write:
        log("--no_write: nothing written")
    else:
        reqs = []
        for u in my_units:
            for m, (fkey, *_rest) in enumerate(targets(u)):
                reqs.append(par.comm.Isend(results[u][m], dest=writer[fkey], tag=4 * u + m))
        for fkey in ("core", "tracer"):
            if writer[fkey] != par.RANK:
                continue
            nbytes = 0
            with nc.Dataset(files[fkey], "r+") as ds:
                ds.set_auto_mask(False)
                ncv = {}
                for u in range(len(units)):
                    for m, (fk, name, index, shape) in enumerate(targets(u)):
                        if fk != fkey:
                            continue
                        buf = np.empty(shape, np.float32)
                        par.comm.Recv(buf, source=owner[u], tag=4 * u + m)
                        if name not in ncv:
                            ncv[name] = nc_var(ds, name)
                        ncv[name][index] = buf
                        nbytes += buf.nbytes
            print(f"[{time.strftime('%H:%M:%S')}] rank {par.RANK}: wrote {nbytes / 1e9:.1f} GB to "
                  f"{os.path.basename(files[fkey])} in {time.time() - t2:.1f}s", flush=True)
        par.MPI.Request.Waitall(reqs)
    par.comm.Barrier()
    log(f"phase 2 (write) done: {time.time() - t_start:.1f}s")
    log("--- hafsvi_postproc completed ---")


if __name__ == "__main__":
    main()
