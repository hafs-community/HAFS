"""
Merge the vortex areas of several HAFS restarts into one domain (vortexreplace), with MPI.

authors and history:
     -- 202102, Fortran sub_hafs_remap.f90 created by Yonghui Weng
     -- 202611, Python version created by Yonghui Weng: all storms and files in one call

Python port of hafs_datool vortexreplace (hafs_remap with tc%vortexrep=1, in
sub_hafs_remap.f90, sub_tools.f90, sub_tcinfo.f90, sub_wind_process.f90) that
takes all storms and files in one call. exhafs_merge.sh (HFSM 00L analysis
merge) runs the Fortran once per storm and file, storm after storm, into the
parent domain; this does the same in one call:

    cp -pr RESTART_00L RESTART_merge
    srun --ntasks=${SLURM_NTASKS} python -u -m hafs_datool vortexreplace \
        --tcvital tmpvit --in_date 2024100518 --vortexradius 650:700 \
        --in_dir RESTART_analysis_12L RESTART_analysis_13L RESTART_analysis_14L \
        --in_tile 2 --in_file fv_core.res fv_tracer.res fv_srf_wnd.res phy_data \
        --out_dir RESTART_merge         [--in_bg_dir 12L/RESTART_init 13L/RESTART_init 14L/RESTART_init]

The restart files in --out_dir are updated IN PLACE: copy them first.

Files (date = in_date as yyyymmdd.hh0000, YMDH = yyyy_mm_dd_hh)
  tile 1 : {date}.{name}.tile1.nc, else {date}.{name}.nc (phy_data, sfc_data);
           grid grid_mspec_{YMDH}.nc, else grid_spec.nc
  tile n : {date}.{name}.nest0n.tilen.nc;
           grid grid_mspec.nest0n_{YMDH}.tilen.nc, else grid_spec.nest0n.tilen.nc
  Sources are tile --in_tile of each --in_dir, the target tile(s) --out_tile
  (default 1, the parent) of --out_dir. With --out_tile 2 3 4 every storm is
  also merged into every nest it overlaps (step 3 of exhafs_merge.sh).

Storms
  Each --in_dir takes the storm of --tcvital whose id (e.g. 12L) is in the
  directory path, else --storm_id, else the storms in file order. The centre is
  the storm's record at --in_date, else interpolated in time between its records
  within 6 h before and after (extrapolated from the two records before if there
  is none after), as rd_interp_besttrack, not rounded (tcvitals.read_tcvitals).

Merges (--merge; --in_bg_dir gives one background folder per --in_dir: the
restart the storm's analysis started from, e.g. the storm's RESTART_init, on
the same grid as the source)
  replace   (default without --in_bg_dir) the source values replace the target
            values, storm after storm, each storm into the result of the ones
            before, as running the Fortran once per storm does.
  increment each storm's analysis change, src - bg, is added:
            new = dst + sum(w * (src - bg)), w tapered to 0 over --vortexradius.
  hybrid    (default with --in_bg_dir) replace in each storm's core, add the
            increment outside it: each storm adds sum(w * (src - ref)),
            ref = c*dst + (1-c)*bg, with c = 1 within R1 km of the storm centre,
            0 beyond R2 (--core_radius R1 R2, default 300 500), linear in
            between; R2 is at most half the distance to the nearest other storm
            (R1 at most 0.6*R2), so cores never overlap.
  For increment and hybrid all storms' changes are taken against the original
  target and added, and fv_tracer variables are kept >= 0. The core replace of
  the hybrid keeps each storm's vortex exactly as its analysis; increments keep
  target detail outside the cores.
  Terrain (--core_terrain, increment and hybrid): replacing phis, delp and DZ
  in the core would put the source grid's terrain (e.g. 2 km nest terrain into
  the parent, whose oro_data is not changed) and the surface pressure on it
  into the target. With keep (default) phis is not changed and delp, DZ take
  the increment everywhere: the target terrain is kept and the column gets the
  analysis' pressure and thickness change. src: replace the three in the core
  (hybrid) and add the phis increment elsewhere.
  The background should have the source's terrain, else the delp, DZ
  increments include the terrain change (reported).
  Choice of background, HFSM: the increments should be the change the target
  does not have yet. The 00L RESTART_init target is close to each storm's
  RESTART_init (2024100518: within 2-4 % of the merge signal in the cores), so
  analysis - RESTART_init (VI + DA change) is that change. A storm's
  RESTART_vi_fgat06 is its DA background (same terrain as the analysis):
  analysis - RESTART_vi_fgat06 is the DA increment only, without the VI's
  vortex change outside the core. The VI may change the nest terrain
  (14L, 2024100518: up to 286 m over Mexico vs RESTART_init).

Method (as in the Fortran)
  * Every target point (T, D-grid u and v points separately) that falls in a
    search bin (0.1 deg or the grid spacing if coarser) holding source points
    (+-1 bin halo) takes the nearest source point in its bin and that point's
    neighbours: the first --interpolation_points (default 4, as the Fortran
    without --interpolation_points) of the 5-point stencil in the Fortran
    order S, W, C, E, N; weights exp(-r/2 km), normalized; edge points folded
    inwards as in cal_grid_weight.
  * Vortex weight from the distance r of that nearest source point to the
    storm centre, with --vortexradius R1:R2 (km, default 600:900):
    target weight dw = 0 (source only) for r < R1, 1 (target only) for r > R2,
    linear in between; new = (1-dw) * sum(w * src) + dw * dst.
  * Values outside [-99999, 9e7] are skipped (combine_grids_for_remap).
  * Every variable with 2 or more dimensions in the target file that the
    source file has is merged level by level (no vertical interpolation).
    u, v: D-grid winds of target and source are rotated to earth winds, the
    earth winds merged on the u and v points, and rotated back. ua, va and all
    other variables are merged as scalars, as in the Fortran.

Differences from the Fortran
  * Double precision. The Fortran earth_dist is single precision, which
    quantizes distances under ~3 km to 0, 2.2 km, 3.1 km, ... (acos of a
    float32 near 1), so its "nearest" point and 5-point weights are largely
    rounding noise; results agree up to that grid-scale interpolation noise.
    Double-precision source and target values (tracers, phy_data) are not
    rounded to float32.
  * Only points that get source data are changed. The Fortran rewrites every
    variable on the whole domain: the same values for scalars, but u, v with
    rounding changes everywhere and different values on the last u row and v
    column (the earthuv2fv3/fv3uv2earth edge stencils are not inverses there).
  * A point without any valid value keeps its target value (the Fortran writes
    9.999e20); the number of such points is reported.
  * A storm missing from --tcvital is an error (the Fortran falls back to a
    plain domain merge with a relax zone).

Parallel layout
  Phase 0: weights for each (storm, grid) on separate ranks, broadcast.
  Then for each file, in rounds bounded by --max_mem_gb per rank:
  Phase 1: (variable, level) work units spread over all ranks; each rank
           reads its target rows (full width, the rows any storm changes)
           and source levels and merges all storms.
  Phase 2: rank 0 receives the merged rows and writes them (netCDF4-python
           here has no working parallel writes).
"""

import argparse
import os
import re
import sys
import time
import traceback
from datetime import datetime

os.environ.setdefault("HDF5_USE_FILE_LOCKING", "FALSE")   # before HDF5 loads

import numpy as np

from . import parallel as par
from .constants import VMAX, VMIN
from .grids import Grid, grid_file, nc_var, open_nc, restart_file
from .parallel import assign_units, bcast_weights, log
from .remap import (affected, check_core_radius, earth_dist, merge, merge_increment, relax_weights, row_band,
                    vortex_weights)
from .tcvitals import read_tcvitals
from .winds import earthuv2fv3, fv3uv2earth, wind_masks

COST = {"wind": 12.0, "scalar": 1.0}       # rough relative run time of a work unit
TERRAIN = ("phis", "delp", "DZ")           # --core_terrain keep: increments only


def main():
    args = parse_args()          # before MPI starts, so --help works without srun
    par.init()
    try:
        run(args)
    except Exception:
        sys.stdout.flush()
        print(f"FATAL ERROR on rank {par.RANK}:\n{traceback.format_exc()}", file=sys.stderr, flush=True)
        par.comm.Abort(1)


def vortex_radius(text):
    """get_tc_info: 'R1:R2', 'R1-R2' or 'R' in km; 600:900 unless 5 < R1 < R2 < 8000."""
    r = [-9999.0, -9999.0]
    if text and len(text.strip()) > 3:
        v = [int(float(x)) for x in re.split(r"[:\-]", text.strip()) if x]
        i, j = (v[0], v[1]) if len(v) > 1 else (v[0], v[0])
        if 5 < i < 8000:
            r[0] = float(i)
        if 5 < j < 8000:
            r[1] = float(j)
        if r[0] > 5 and r[1] > 5 and r[0] > r[1]:
            r = [r[1], r[0]]
    if abs(r[0] - r[1]) < 1.0 or r[0] < 1.0 or r[1] < 1.0:   # cal_grid_weight
        return 600.0, 900.0, True
    return r[0], r[1], False


def make_plan(args, date, ymdh, storms, tile):
    """Files, variables and work units for target tile `tile` (rank 0)."""
    dgrid_path = grid_file(args.out_dir, ymdh, tile)
    if not os.path.exists(dgrid_path):
        raise FileNotFoundError(f"missing target grid {dgrid_path}")
    dgrid = Grid(dgrid_path)
    files = []
    for name in args.in_file:
        dst = restart_file(args.out_dir, date, name, tile)
        if not os.path.exists(dst):
            raise FileNotFoundError(f"missing target file {dst}")
        srcs = []
        for st in storms:
            f = restart_file(st["dir"], date, name, st["tile"])
            if not os.path.exists(f):
                raise FileNotFoundError(f"missing source file {f}")
            srcs.append(f)
        bgs = []                 # increment / hybrid merges: the background of each source
        for st in storms:
            if st.get("bg_dir"):
                f = restart_file(st["bg_dir"], date, name, st["tile"])
                if not os.path.exists(f):
                    raise FileNotFoundError(f"missing background file {f}")
                bgs.append(f)
        units, skipped, notes = [], [], []
        with open_nc(dst) as dd:
            sds = [open_nc(f) for f in srcs]
            bds = [open_nc(f) for f in bgs]
            # the increments are only free of terrain changes if source and background have one terrain
            for st, sd, bd in zip(storms, sds, bds):
                if "phis" in sd.variables and "phis" in bd.variables and sd["phis"].shape == bd["phis"].shape:
                    dz = np.abs(np.asarray(sd["phis"][:], np.float64) - np.asarray(bd["phis"][:], np.float64)) / 9.80665
                    if dz.max() > 1.0:
                        notes.append(f"WARNING: {st['id']}: source and background terrain differ by up to "
                                     f"{dz.max():.0f} m ({int((dz > 1.0).sum())} points): the delp and DZ "
                                     f"increments there include that terrain change; a background with the source's "
                                     f"terrain (the restart the analysis started from) avoids it")
            dvars = dd.variables
            # D-grid u and v are merged together as earth winds
            wind = ("u" in dvars and "v" in dvars and dgrid.stagger(dvars["u"].shape[-2:]) == "U"
                    and dgrid.stagger(dvars["v"].shape[-2:]) == "V")
            for vname, v in dvars.items():
                if v.ndim < 2 or v.ndim > 4 or (wind and vname == "v"):
                    continue
                g = dgrid.stagger(v.shape[-2:])
                if g is None:
                    skipped.append(f"{vname}{v.shape} (not on the grid)")
                    continue
                if vname == "phis" and bds and args.mode != "replace" and args.core_terrain == "keep":
                    notes.append("phis kept: --core_terrain keep")
                    continue
                kind = "wind" if (wind and vname == "u") else "scalar"
                use = []
                for s, (st, sd) in enumerate(zip(storms, sds)):
                    names = ("u", "v") if kind == "wind" else (vname,)
                    ok = all(n in sd.variables and sd[n].shape[:-2] == dvars[n].shape[:-2]
                             and st["grid"].stagger(sd[n].shape[-2:]) == dgrid.stagger(dvars[n].shape[-2:])
                             for n in names)
                    if ok and bds:
                        ok = all(n in bds[s].variables and bds[s][n].shape == sd[n].shape for n in names)
                    if ok:
                        use.append(s)
                if len(use) < len(storms):
                    miss = [storms[s]["id"] for s in range(len(storms)) if s not in use]
                    skipped.append(f"{vname}: not in the source{' or background' if bds else ''} file of "
                                   f"{', '.join(miss)} (or another shape)")
                if not use:
                    continue
                for idx in np.ndindex(*v.shape[:-2]):
                    units.append(dict(kind=kind, var=vname, g=g, idx=tuple(int(i) for i in idx),
                                      storms=use, dtype=v.dtype.str,
                                      vdtype=dvars["v"].dtype.str if kind == "wind" else None))
            for sd in sds + bds:
                sd.close()
        files.append(dict(name=name, dst=dst, srcs=srcs, bgs=bgs, units=units, skipped=skipped, notes=notes,
                          tracer="fv_tracer" in name))
    return dict(tile=tile, dgrid=dgrid_path, files=files)


# ---------------------------------------------------------------- main



def parse_args():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--tcvital", required=True, help="TC-vitals file with the storms of all --in_dir")
    ap.add_argument("--in_date", required=True, help="restart date yyyymmddhh, e.g. 2024100518")
    ap.add_argument("--vortexradius", default="600:900", help="R1:R2 in km (default 600:900)")
    ap.add_argument("--in_dir", nargs="+", required=True, help="source restart folders, one per storm, merged in order")
    ap.add_argument("--in_tile", nargs="+", type=int, default=[2],
                    help="source tile (2 = nest02.tile2) for all --in_dir, or one per --in_dir (default 2)")
    ap.add_argument("--storm_id", nargs="+", default=None,
                    help="storm id of each --in_dir (default: the id in the folder name, else file order)")
    ap.add_argument("--in_file", nargs="+", default=["fv_core.res", "fv_tracer.res", "fv_srf_wnd.res"],
                    help="restart files to merge (default fv_core.res fv_tracer.res fv_srf_wnd.res)")
    ap.add_argument("--out_dir", required=True, help="target restart folder, updated in place")
    ap.add_argument("--out_tile", nargs="+", type=int, default=[1],
                    help="target tile(s) 1-99: 1 = parent, n = nest0n.tilen (default 1); e.g. --out_tile 1 2 3 4")
    ap.add_argument("--in_bg_dir", nargs="+", default=None,
                    help="background of each --in_dir (the restart its analysis started from, same grid, e.g. "
                         "the storm's RESTART_init), for the increment and hybrid merges")
    ap.add_argument("--merge", choices=["replace", "increment", "hybrid"], default=None,
                    help="replace (Fortran), increment, or hybrid: replace in each storm's core, increments "
                         "outside (default: hybrid with --in_bg_dir, replace without)")
    ap.add_argument("--core_radius", nargs=2, type=float, default=[300.0, 500.0], metavar=("R1", "R2"),
                    help="hybrid merge: core weight 1 within R1, 0 beyond R2 km of the storm centre (default 300 500)")
    ap.add_argument("--core_terrain", choices=["keep", "src"], default="keep",
                    help="increment/hybrid merges: keep (default): phis is not changed, delp and DZ take the "
                         "increment in the core too, so the target terrain is kept; src: replace them in the core "
                         "(source-grid terrain)")
    ap.add_argument("--interpolation_points", type=int, default=4,
                    help="source points per target point, at most 5 (default 4, as the Fortran default)")
    ap.add_argument("--max_mem_gb", type=float, default=4.0,
                    help="merged data a rank keeps before it is written (default 4 GB)")
    ap.add_argument("--debug_level", type=int, default=1)
    ap.add_argument("--no_write", action="store_true", help="compute everything, write nothing")
    return ap.parse_args()


def run(args):
    t_start = time.time()
    ind = args.in_date.replace(".", "")
    if not (len(ind) >= 10 and ind[:10].isdigit()):
        raise ValueError(f"--in_date {args.in_date}: expected yyyymmddhh, e.g. 2024100518")
    ind = ind[:10]
    date = f"{ind[:8]}.{ind[8:10]}0000"                 # restart file prefix
    ymdh = f"{ind[0:4]}_{ind[4:6]}_{ind[6:8]}_{ind[8:10]}"
    datetime.strptime(ind, "%Y%m%d%H")                 # a valid date, else ValueError
    r1, r2, reset = vortex_radius(args.vortexradius)
    ndir = len(args.in_dir)
    tiles = args.in_tile * ndir if len(args.in_tile) == 1 else args.in_tile
    if len(tiles) != ndir:
        raise ValueError(f"--in_tile: {len(args.in_tile)} values for {ndir} --in_dir")
    for n in args.in_tile + args.out_tile:
        if not 1 <= n <= 99:
            raise ValueError(f"tile {n}: --in_tile and --out_tile must be 1-99")
    args.out_tile = list(dict.fromkeys(args.out_tile))        # each target tile once, in the given order
    if args.storm_id and len(args.storm_id) != ndir:
        raise ValueError(f"--storm_id: {len(args.storm_id)} values for {ndir} --in_dir")
    args.mode = args.merge or ("hybrid" if args.in_bg_dir else "replace")
    if args.mode != "replace" and not args.in_bg_dir:
        raise ValueError(f"--merge {args.mode} needs --in_bg_dir")
    if args.in_bg_dir and args.mode == "replace":
        log("WARNING: --merge replace: --in_bg_dir is not used")
        args.in_bg_dir = None
    if args.in_bg_dir and len(args.in_bg_dir) != ndir:
        raise ValueError(f"--in_bg_dir: {len(args.in_bg_dir)} folders for {ndir} --in_dir")
    check_core_radius(args.core_radius)

    # ---- storms: one per --in_dir
    vit = {st["id"].upper(): st for st in read_tcvitals(args.tcvital, ind)}   # in file order
    at_date = list(vit)
    storms = []
    for n, d in enumerate(args.in_dir):
        if args.storm_id:
            sid = args.storm_id[n].upper()
        else:
            sid = None
            for path in (os.path.basename(os.path.normpath(d)), os.path.abspath(d)):
                hit = [s for s in vit if re.search(rf"(?<![0-9A-Za-z]){s}(?![0-9A-Za-z])", path, re.I)]
                if len(hit) == 1:
                    sid = hit[0]
                    break
            if sid is None and n < len(at_date):
                sid = at_date[n]
        if sid is None or sid not in vit:
            raise ValueError(f"no storm in {args.tcvital} at {ind} for {d} (storm id {sid})")
        lat, lon, how = vit[sid]["lat_t"], vit[sid]["lon_t"], vit[sid]["how"]
        if lon < 0.0:
            lon += 360.0                                   # check_tc_lon_lat
        storms.append(dict(dir=d, tile=tiles[n], id=sid, lat=lat, lon=lon, how=how,
                           bg_dir=args.in_bg_dir[n] if args.in_bg_dir else None))
    if len({s["id"] for s in storms}) < ndir:
        log(f"WARNING: storms {[s['id'] for s in storms]}: the same storm for several --in_dir")
    log(f"{par.NPROC} ranks, {ndir} storm(s), vortex radius {r1:.0f}:{r2:.0f} km"
        + (f" (--vortexradius {args.vortexradius} not valid)" if reset else "")
        + f", interpolation points {args.interpolation_points}, target tile(s) {args.out_tile}, "
        + f"merge: {args.mode}" + (f", core terrain: {args.core_terrain}" if args.mode == "hybrid" else ""))
    for n, st in enumerate(storms):
        st["grid_path"] = grid_file(st["dir"], ymdh, st["tile"])
        if not os.path.exists(st["grid_path"]):
            raise FileNotFoundError(f"missing source grid {st['grid_path']}")
        log(f"  storm {n + 1}: {st['id']} centre {st['lon']:.2f} {st['lat']:.2f} ({st['how']}), "
            f"{st['dir']} tile {st['tile']}" + (f"\n             minus {st['bg_dir']}" if st["bg_dir"] else ""))
    for st in storms:
        st["grid"] = Grid(st["grid_path"])
        if st["bg_dir"]:
            # the background must be on the source grid (a moving nest elsewhere is not)
            p = grid_file(st["bg_dir"], ymdh, st["tile"])
            if not os.path.exists(p):
                raise FileNotFoundError(f"missing background grid {p}")
            bg = Grid(p)
            dmax = max(float(np.abs(np.mod(a - b + 180.0, 360.0) - 180.0).max()) if a.shape == b.shape else np.inf
                       for a, b in ((bg.lon, st["grid"].lon), (bg.lat, st["grid"].lat)))
            if dmax > 1e-4:
                raise ValueError(f"background grid {p} is not the source grid {st['grid_path']} "
                                 f"(max difference {dmax:.3g} deg)")
    # hybrid merge: core radii per storm, cores kept apart (R2 <= half the distance to the nearest storm)
    for n, st in enumerate(storms):
        st["core"] = None
        if args.mode == "hybrid":
            dmin = min([earth_dist(st["lon"], st["lat"], o["lon"], o["lat"]) / 1000.0
                        for m, o in enumerate(storms) if m != n and o["id"] != st["id"]] or [np.inf])
            c2 = min(args.core_radius[1], 0.5 * dmin)
            c1 = min(args.core_radius[0], 0.6 * c2)
            st["core"] = (c1, c2)
            log(f"  storm {n + 1}: core weight 1 within {c1:.0f} km, 0 beyond {c2:.0f} km"
                + (f" (nearest storm {dmin:.0f} km)" if np.isfinite(dmin) else ""))

    for tile in args.out_tile:
        do_tile(args, date, ymdh, storms, tile, r1, r2)
    par.comm.Barrier()
    log(f"=== finished vortexreplace {args.out_dir} tile(s) {args.out_tile}: {time.time() - t_start:.1f}s ===")


def do_tile(args, date, ymdh, storms, tile, r1, r2):
    t0 = time.time()
    plan = make_plan(args, date, ymdh, storms, tile) if par.RANK == 0 else None
    plan = par.comm.bcast(plan, root=0)
    dgrid = Grid(plan["dgrid"])
    log(f"--- target tile {tile}: {plan['dgrid']} ({dgrid.nx}x{dgrid.ny})")

    # ---- phase 0: weights, one (storm, grid) per rank, then broadcast
    need = set()
    for f in plan["files"]:
        for u in f["units"]:
            need |= {"U", "V"} if u["kind"] == "wind" else {u["g"]}
    tasks = [(s, g) for s in range(len(storms)) for g in ("T", "U", "V") if g in need]
    mine = {}
    for k, (s, g) in enumerate(tasks):
        if k % par.NPROC == par.RANK:
            tw = time.time()
            st = storms[s]
            if st.get("relax") is not None:            # remap (domainmerge.py): relax zone weights
                mine[k] = relax_weights(st["grid"], dgrid, g, st["relax"], args.interpolation_points)
            else:
                mine[k] = vortex_weights(st["grid"], dgrid, g, st["lon"], st["lat"], r1, r2,
                                         args.interpolation_points, st["core"])
            if args.debug_level >= 2:
                print(f"  rank {par.RANK}: weights storm {s + 1} {g} {time.time() - tw:.1f}s", flush=True)
    W = {}
    for k, (s, g) in enumerate(tasks):
        W[s, g] = bcast_weights(mine.get(k), k % par.NPROC)
    del mine
    for s, st in enumerate(storms):
        for g in ("T", "U", "V"):
            b = W.get((s, g))
            if (s, g) in W:
                log(f"  storm {s + 1} {st['id']} {g}: "
                    + (f"{b['nmerge']} points merged ({b['ncore']} source only) on j {b['j0']}:{b['j1']} "
                       f"i {b['i0']}:{b['i1']}" + (f", relax zone {b['relax']}" if "relax" in b else "")
                       if b else "no target point gets source data"))
    # rows written: every point any storm changes, at full width (one contiguous write per level)
    band = {}
    for g in ("T", "U", "V"):
        if g in need:
            m = np.zeros(dgrid.shape(g), bool)
            for s in range(len(storms)):
                m |= affected(W[s, g], dgrid.shape(g))
            band[g] = row_band(m)
    if "U" in need:                                    # winds: rotation back mixes u and v points
        wm = {}
        for s in range(len(storms)):
            wm[s] = wind_masks(affected(W[s, "U"], dgrid.shape("U")), affected(W[s, "V"], dgrid.shape("V")))
        band["windU"] = row_band(np.logical_or.reduce([wm[s][0] for s in wm]))
        band["windV"] = row_band(np.logical_or.reduce([wm[s][1] for s in wm]))
    log(f"phase 0 (weights) done: {time.time() - t0:.1f}s")

    C = dgrid.uv_coeff() if "U" in need else None
    for f in plan["files"]:
        tf = time.time()
        for msg in f["notes"]:
            log(f"  {os.path.basename(f['dst'])}: {msg}")
        for msg in f["skipped"]:
            log(f"  WARNING: {os.path.basename(f['dst'])}: skipped {msg}")
        units = [u for u in f["units"]
                 if (band.get("windU") if u["kind"] == "wind" else band.get(u["g"])) is not None]
        if not units:
            log(f"  {os.path.basename(f['dst'])}: nothing to merge")
            continue
        do_file(args, f, units, storms, dgrid, W, band, C)
        log(f"  {os.path.basename(f['dst'])}: {len(units)} units done in {time.time() - tf:.1f}s")


def do_file(args, f, units, storms, dgrid, W, band, C):
    nx = dgrid.nx

    def targets(u):
        """[(var, index tuple, shape, dtype)] written for unit u."""
        if u["kind"] == "wind":
            return [(name, u["idx"] + (slice(*band[key]), slice(None)),
                     (band[key][1] - band[key][0], nx + (name == "v")), dt)
                    for name, key, dt in (("u", "windU", u["dtype"]), ("v", "windV", u["vdtype"]))
                    if band[key] is not None]
        j0, j1 = band[u["g"]]
        return [(u["var"], u["idx"] + (slice(j0, j1), slice(None)), (j1 - j0, dgrid.shape(u["g"])[1]), u["dtype"])]

    writer = 0
    owner = assign_units([COST[u["kind"]] for u in units], reserved={writer})
    nbytes = [sum(int(np.prod(s)) * np.dtype(d).itemsize for _, _, s, d in targets(u)) for u in units]
    # rounds: a rank keeps at most --max_mem_gb of merged data before it is written
    rounds, cur, mem = {}, {}, {}
    for u in sorted(range(len(units)), key=lambda u: (owner[u], u)):
        r = owner[u]
        if cur.get(r) is None or mem[r] + nbytes[u] > args.max_mem_gb * 1e9 and mem[r] > 0:
            cur[r] = cur.get(r, -1) + 1
            mem[r] = 0
        mem[r] += nbytes[u]
        rounds.setdefault(cur[r], []).append(u)
    wm = None
    if any(u["kind"] == "wind" for u in units):
        wm = {s: wind_masks(affected(W[s, "U"], dgrid.shape("U")), affected(W[s, "V"], dgrid.shape("V")))
              for s in range(len(storms))}
    scoeff = {}
    nmiss = {}
    ctx = dict(mode=args.mode, keep_terrain=args.core_terrain == "keep", tracer=f["tracer"])
    for rnd in sorted(rounds):
        # ---- phase 1: read, merge all storms, keep results in memory
        t1 = time.time()
        mine = [u for u in rounds[rnd] if owner[u] == par.RANK]
        results = {}
        if mine:
            dd = open_nc(f["dst"])
            sds, bds = {}, {}
            for u in mine:
                unit = units[u]
                for s in unit["storms"]:
                    if s not in sds:
                        sds[s] = open_nc(f["srcs"][s])
                        if f["bgs"]:
                            bds[s] = open_nc(f["bgs"][s])
                if unit["kind"] == "wind":
                    results[u] = merge_wind(unit, dd, sds, bds, storms, W, wm, C, scoeff, band, ctx)
                else:
                    results[u] = merge_scalar(unit, dd, sds, bds, W, band, nmiss, ctx)
            dd.close()
            for sd in list(sds.values()) + list(bds.values()):
                sd.close()
        t_p1 = par.comm.reduce(time.time() - t1, op=par.MPI.MAX, root=0)
        par.comm.Barrier()
        if par.RANK == 0:
            log(f"    round {rnd + 1}/{len(rounds)}: phase 1 (read + merge {len(rounds[rnd])} units, "
                f"slowest rank {t_p1:.1f}s)")

        # ---- phase 2: the writer receives and writes
        t2 = time.time()
        if not args.no_write:
            reqs = []
            for u in mine:
                for m, a in enumerate(results[u]):
                    reqs.append(par.comm.Isend(a, dest=writer, tag=2 * u + m))
            if par.RANK == writer:
                nb = 0
                with open_nc(f["dst"], "r+") as ds:
                    ncv = {}
                    for u in rounds[rnd]:
                        for m, (name, index, shape, dtype) in enumerate(targets(units[u])):
                            buf = np.empty(shape, np.dtype(dtype))
                            par.comm.Recv(buf, source=owner[u], tag=2 * u + m)
                            if name not in ncv:
                                ncv[name] = nc_var(ds, name)
                            ncv[name][index] = buf
                            nb += buf.nbytes
                log(f"    round {rnd + 1}/{len(rounds)}: phase 2 (wrote {nb / 1e9:.2f} GB in {time.time() - t2:.1f}s)")
            par.MPI.Request.Waitall(reqs)
        par.comm.Barrier()
        del results
    allmiss = par.comm.gather(nmiss, root=0)
    if par.RANK == 0:
        miss = {}
        for d in allmiss:
            for k, v in d.items():
                miss[k] = miss.get(k, 0) + v
        miss = {k: v for k, v in miss.items() if v}
        if miss:
            log(f"  WARNING: points without valid data kept their target value: {miss}")


def read2d(ds, name, idx, rows=None):
    v = nc_var(ds, name)
    return np.asarray(v[idx + ((slice(*rows),) if rows else (slice(None),)) + (slice(None),)])


def merge_scalar(unit, dd, sds, bds, W, band, nmiss, ctx):
    g, name = unit["g"], unit["var"]
    j0, j1 = band[g]
    a = read2d(dd, name, unit["idx"], (j0, j1))
    if ctx["mode"] != "replace":
        # all storms' changes against the original target; terrain fields take increments only
        a0 = a.copy()
        a64 = a.astype(np.float64)
        core = not (ctx["keep_terrain"] and name in TERRAIN)
        for s in unit["storms"]:
            if W[s, g] is not None:
                merge_increment(read2d(sds[s], name, unit["idx"]), read2d(bds[s], name, unit["idx"]),
                          a64, a0, W[s, g], j0, 0, core=core)
        if ctx["tracer"]:
            np.maximum(a64, 0.0, out=a64, where=(a64 >= VMIN) & (a64 <= VMAX))
        return [np.ascontiguousarray(a64, dtype=np.dtype(unit["dtype"]))]
    for s in unit["storms"]:
        if W[s, g] is None:
            continue
        src = read2d(sds[s], name, unit["idx"])
        n = merge(src, a, W[s, g], j0, 0)
        nmiss[name] = nmiss.get(name, 0) + n
    return [np.ascontiguousarray(a, dtype=np.dtype(unit["dtype"]))]


def merge_wind(unit, dd, sds, bds, storms, W, wm, C, scoeff, band, ctx):
    idx = unit["idx"]
    u0 = read2d(dd, "u", idx)
    v0 = read2d(dd, "v", idx)
    uu, vv = u0.astype(np.float64), v0.astype(np.float64)
    if ctx["mode"] != "replace":
        # earth-wind changes of all storms against the original winds, rotated back to the D-grid
        ue0, ve0 = fv3uv2earth(uu, vv, C)
        ue, ve = ue0.copy(), ve0.copy()
        mu = np.zeros(u0.shape, bool)
        mv = np.zeros(v0.shape, bool)
        for s in unit["storms"]:
            if W[s, "U"] is None and W[s, "V"] is None:
                continue
            if s not in scoeff:
                scoeff[s] = storms[s]["grid"].uv_coeff()
            sue, sve = fv3uv2earth(read2d(sds[s], "u", idx).astype(np.float64),
                                   read2d(sds[s], "v", idx).astype(np.float64), scoeff[s])
            bue, bve = fv3uv2earth(read2d(bds[s], "u", idx).astype(np.float64),
                                   read2d(bds[s], "v", idx).astype(np.float64), scoeff[s])
            merge_increment(sue, bue, ue, ue0, W[s, "U"])
            merge_increment(sve, bve, ve, ve0, W[s, "V"])
            mu |= wm[s][0]
            mv |= wm[s][1]
        du, dv = earthuv2fv3(ue - ue0, ve - ve0, C)
        uu = np.where(mu, uu + du, uu)
        vv = np.where(mv, vv + dv, vv)
    for s in (unit["storms"] if ctx["mode"] == "replace" else []):
        if W[s, "U"] is None and W[s, "V"] is None:
            continue
        if s not in scoeff:
            scoeff[s] = storms[s]["grid"].uv_coeff()
        sue, sve = fv3uv2earth(read2d(sds[s], "u", idx).astype(np.float64),
                               read2d(sds[s], "v", idx).astype(np.float64), scoeff[s])
        ue, ve = fv3uv2earth(uu, vv, C)
        merge(sue, ue, W[s, "U"])
        merge(sve, ve, W[s, "V"])
        un, vn = earthuv2fv3(ue, ve, C)
        # only the points this storm changes; rounded to the file type between storms, as the
        # Fortran does by writing the file after each storm
        mu, mv = wm[s]
        uu = np.where(mu, un.astype(u0.dtype).astype(np.float64), uu)
        vv = np.where(mv, vn.astype(v0.dtype).astype(np.float64), vv)
    out = []
    for a, key, dt in ((uu, "windU", unit["dtype"]), (vv, "windV", unit["vdtype"])):
        if band[key] is not None:
            out.append(np.ascontiguousarray(a[band[key][0]:band[key][1]], dtype=np.dtype(dt)))
    return out


if __name__ == "__main__":
    main()
