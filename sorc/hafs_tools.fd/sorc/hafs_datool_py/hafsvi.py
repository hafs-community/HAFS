"""
HAFS vortex initialization (VI) from restart to restart, all storms and domains in one call.

authors and history:
     -- 202201, exhafs_atm_vi.sh (HAFS): tcvitals, hafsvi_preproc, VI stages 1-3, hafsvi_postproc
     -- 202611, Python version created by Yonghui Weng: all storms and domains in one call,
                each storm's VI from its own nest, parent from the VI analyses or the nests
     -- 202611, stages 1-3 of a storm in one MPI program (vi_storm), netCDF VI files, by Yonghui Weng
     -- 202611, --gesfhr passed to vi_storm (FGAT03/09), for exhafs_atm_vi.sh

One call runs every stage of exhafs_atm_vi.sh for all storms of a restart folder and updates
the restart files IN PLACE (copy them first):

    srun --ntasks=1 --cpus-per-task=192 python -u -m hafs_datool hafsvi \
        --in_dir RESTART_vi --in_date 2024100518 --tc_vitals syndat_tcvitals.2024 \
        --bg_files gfs.t18z.analysis.atm.a006.nc gfs.t18z.analysis.sfc.a006.nc \
        --vi_threshold 9 --vi_radius 45 --vi_cloud 2 --nproc 192 \
        [--atcf_init 00l.2024100518.trak.atcfunix.all] [--guess_dir prior_cycle_RESTART] \
        [--parent_merge vi|nest] [--work_dir hafsvi_2024100518]

Stages (the work files go to --work_dir)
  storms   The storms of --tc_vitals at --in_date (time-interpolated when that date has no
           record, as hafsvi_preproc), vmax > --vi_threshold, centre inside the parent domain.
           Each storm's domains are the parent (tile 1) and every nest whose grid contains its
           centre: in HFSM (nests nest02.tile2 ... nestNN.tileN, one per storm) the parent and
           the storm's own nest; a storm in no nest has the parent only. The TC-vitals line of
           each storm (1800W/0000W written as 1800E/0000E, as exhafs_atm_vi.sh) is the VI's
           tcvitals.vi; the storm's record 6 h earlier gives int_mode (intensity change >= 5 m/s).
           Storms are processed and merged in the order of tcutil_multistorm_sort.py -r: invests
           first, then by vmax, strongest last.
  0        hafsvi_preproc, once per resolution for all storms: 0.02 deg over --vi_radius box1
           and 0.20 deg over box2 (45: 30 and 45 deg, 25: 25 and 25, 15: 15 and 15), each storm
           from its own domains (nest over parent over --bg_files), from --in_dir (init) and,
           for a warm start, --guess_dir (guess): vi_prep/{init,guess}/vi_inp_{0p02,0p20}_{id}.nc.
  1-3      The VI of each storm, all storms at the same time, each storm one MPI program
           (vi_storm, launched with --vi_aprun): Stage 1 (guess: create_trak_guess, split,
           anl_pert) when --guess_dir has the storm and vmax >= --vi_warm_start_vmax_threshold;
           Stage 2 (init: create_trak_init, split, anl_pert); Stage 3 anl_bogus (vmax >=
           --vi_bogus_vmax_threshold without a guess vortex), else anl_combine and, if it flags
           the storm too weak, anl_enhance. Logic as exhafs_atm_vi.sh; the fields pass between
           the stages in memory. Output storm{n}_{id}/storm_anl.nc.
  4        The VI analyses (storm_anl) into the restart, hybrid merge of hafsvi_postproc: the VI
           analysis in each storm's core, the VI increment (storm_anl - the vi_inp it started
           from) outside, so storms whose VI domains overlap add up.
             nests  every nest gets every storm whose VI domain reaches it.
             parent --parent_merge vi (default): the VI analyses, as the nests (Stage 4 of
                    exhafs_atm_vi.sh): the parent gets each VI's whole change.
                    --parent_merge nest: the updated nests, as vortexreplace (hybrid merge,
                    background = the nest before the VI, phis kept): the parent matches the nests
                    in each storm's core and stops at the nest edge (VI change beyond it is not
                    in the parent); --vortexradius R1:R2 km, or auto (default): per storm R2 = 0.9
                    x the distance from the centre to its nest edge, R1 = 0.75 R2. Only the VI
                    variables are merged (u, v, ua, va, W, T, delp, DZ, sphum and the vi_cloud
                    fields). A storm without a nest goes in with its VI analysis.
           The last storm's storm_txt is copied to --in_dir (as exhafs_atm_vi.sh).

Parallel layout: one process; hafsvi_preproc and the restart merges use --nproc worker
processes (fork); the VI of each storm is an MPI child program (vi_storm, --vi_aprun). The restart
merges read and merge in the workers and write in the main process, in rounds of at most
--max_mem_gb of merged data, with all reads of a round done before its writes.
"""

import argparse
import glob
import json
import os
import re
import shutil
import subprocess
import sys
import time
import traceback
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timedelta
from multiprocessing import get_context

os.environ.setdefault("HDF5_USE_FILE_LOCKING", "FALSE")   # before HDF5 loads

import numpy as np
import netCDF4 as nc

from . import vi_preproc
from .constants import DEG_KM
from .grids import Grid, center, domain_files, grid_file, grid_var, nc_var, open_nc, read_grid
from .remap import affected, check_core_radius, earth_dist, row_band, union_box, vortex_weights
from .tcvitals import read_tcvitals
from .vi_io import ViNC
from .vi_postproc import (NSCALAR, SCALARS, check_vi_files, merge_unit, plan_units, storm_cores, unit_targets,
                          vi_weights, wind_box)
from .vortexreplace import make_plan, merge_scalar, merge_wind
from .winds import uv_coeff, wind_masks

VI_BOX = {"45": (30, 45), "25": (25, 25), "15": (15, 15)}     # vi_domain_size -> deg_box1, deg_box2
BASIN = {"L": "AL", "W": "WP", "E": "EP", "C": "CP", "A": "IO", "B": "IO", "P": "SH", "S": "SH", "Q": "SL"}

_G = {}                        # state shared with the worker processes (fork)


def log(msg):
    print(f"[{time.strftime('%H:%M:%S')}] {msg}", flush=True)


# ---------------------------------------------------------------- arguments
def parse_args(argv=None):
    ap = argparse.ArgumentParser(prog="hafs_datool hafsvi", description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--in_dir", required=True, help="restart folder (parent and nests), updated in place")
    ap.add_argument("--in_date", required=True, help="restart date yyyymmddhh, e.g. 2024100518")
    ap.add_argument("--gesfhr", type=int, default=6,
                    help="hours from the prior cycle to --in_date, the guess forecast hour (vi_storm --gesfhr; "
                         "FGAT: 3, 6 or 9; default 6)")
    ap.add_argument("--tc_vitals", required=True, help="TC-vitals file with the storms at --in_date")
    ap.add_argument("--bg_files", nargs="+", default=None,
                    help="GFS/GDAS netCDF atm and sfc files valid at --in_date, for the VI domain parts outside "
                         "the restart (hafsvi_preproc)")
    ap.add_argument("--vi_threshold", "--vi_threashold", dest="vi_threshold", type=float, default=9.0,
                    help="no VI for storms with vmax (m/s) <= this (vi_min_wind_for_init, default 9)")
    ap.add_argument("--vi_radius", choices=list(VI_BOX), default="45",
                    help="VI domain size in deg (vi_domain_size): 45 (default; 30-deg 0.02-deg and 45-deg 0.20-deg "
                         "boxes), 25 or 15")
    ap.add_argument("--nproc", type=int, default=None,
                    help="worker processes and the CPUs of the VI (default: SLURM_CPUS_PER_TASK or the CPUs this process "
                         "may use)")
    ap.add_argument("--work_dir", default=None, help="work folder (default ./hafsvi_{in_date})")
    ap.add_argument("--vi_cloud", choices=list(NSCALAR), default="0",
                    help="0: no cloud fields, 1: GFDL, 2: Thompson (default 0)")
    ap.add_argument("--vi_ntasks", type=int, default=8,
                    help="MPI ranks of the VI of each storm (vi_storm, stages 1-3), default 8")
    ap.add_argument("--vi_aprun", default=None,
                    help="MPI launcher of the VI of each storm (default: 'srun --overlap --cpu-bind=none --nodes=1 "
                         "--ntasks=N --cpus-per-task=C', N = --vi_ntasks, C = --nproc / (N x number of storms); "
                         "--overlap --cpu-bind=none: inside the hafsvi job step), e.g. 'mpirun -np 8'")
    ap.add_argument("--vi_diag", action="store_true",
                    help="vi_storm --diag: also write the intermediate VI states (netCDF)")
    ap.add_argument("--fix_dir", default=None,
                    help="fix_vi folder (default $FIXhafs/fix_vi, $HOMEhafs/fix/fix_vi or the HAFS fix folder "
                         "of this package)")
    ap.add_argument("--atcf_init", default=None,
                    help="tracker ATCF file (trak.atcfunix.all) of the --in_dir restart (default: none, the "
                         "TC-vitals centre)")
    ap.add_argument("--guess_dir", default=None,
                    help="prior-cycle forecast restart valid at --in_date, for the warm start (Stage 1)")
    ap.add_argument("--atcf_guess", default=None, help="tracker ATCF file of the prior-cycle forecast")
    ap.add_argument("--vi_force_cold_start", choices=["yes", "no"], default="no")
    ap.add_argument("--vi_storm_modification", choices=["yes", "no", "auto", "vmax_threshold"], default="yes")
    ap.add_argument("--vi_warm_start_vmax_threshold", type=float, default=20.0, help="m/s (default 20)")
    ap.add_argument("--vi_bogus_vmax_threshold", type=float, default=50.0, help="m/s (default 50)")
    ap.add_argument("--vi_pert_smth", type=int, default=0)
    ap.add_argument("--vi_slp_adjust", type=int, default=0)
    ap.add_argument("--crfactor", type=float, default=1.0)
    ap.add_argument("--parent_merge", choices=["vi", "nest"], default="vi",
                    help="parent (tile 1): vi (default) the VI analyses, as the nests; nest: the updated nests, "
                         "as vortexreplace")
    ap.add_argument("--vortexradius", default="auto",
                    help="--parent_merge nest: R1:R2 in km, or auto (default): per storm R2 = 0.9 x distance to "
                         "its nest edge, R1 = 0.75 R2")
    ap.add_argument("--core_radius", nargs=2, type=float, default=[3.0 * DEG_KM, 5.0 * DEG_KM], metavar=("R1", "R2"),
                    help="hybrid merge: core weight 1 within R1, 0 beyond R2 km of the storm centre "
                         "(default 333.7 556.2 km = 3 and 5 deg)")
    ap.add_argument("--relaxzone", type=int, default=30,
                    help="relax zone at the VI domain edge, VI grid points (default 30, as exhafs_atm_vi.sh)")
    ap.add_argument("--interpolation_points", type=int, default=5, help="default 5")
    ap.add_argument("--min_boundary_dist", type=float, default=0.0,
                    help="skip storms closer than this (deg) to the parent domain edge (default 0: no check)")
    ap.add_argument("--max_mem_gb", type=float, default=8.0,
                    help="merged restart data kept before it is written (default 8 GB)")
    ap.add_argument("--stages", default="0123,4",
                    help="stages to run (default all); e.g. 4 to merge VI output of an earlier run")
    return ap.parse_args(argv)


def main():
    args = parse_args()
    try:
        run(args)
    except Exception:
        sys.stdout.flush()
        print(f"FATAL ERROR:\n{traceback.format_exc()}", file=sys.stderr, flush=True)
        sys.exit(1)


def hafs_dir(arg, env, env_sub, home_sub):
    """--fix_dir default: ${env}{env_sub}, $HOMEhafs/{home_sub}, or the HAFS folder of this
    package (HOMEhafs/sorc/hafs_tools.fd/sorc/hafs_datool_py); None if none exists."""
    if arg:
        return arg
    cands = []
    if os.environ.get(env):
        cands.append(os.environ[env] + env_sub)
    if os.environ.get("HOMEhafs"):
        cands.append(f"{os.environ['HOMEhafs']}/{home_sub}")
    cands.append(os.path.normpath(f"{os.path.dirname(os.path.abspath(__file__))}/../../../../{home_sub}"))
    return next((c for c in cands if os.path.isdir(c)), None)


# ---------------------------------------------------------------- storms
def nest_tiles(d, date):
    """Tiles of the restart folder d at date: 1 (parent) and every nest with an fv_core file."""
    tiles = {1}
    for f in glob.glob(f"{d}/{date}.fv_core.res.nest*.tile*.nc"):
        m = re.search(r"\.nest(\d+)\.tile(\d+)\.nc$", f)
        if m and int(m.group(1)) == int(m.group(2)):
            tiles.add(int(m.group(2)))
    return sorted(tiles)


def edge_dist(glon, glat, lon, lat):
    """Distance (km) from (lon, lat) to the nearest edge point of the grid glon, glat (ny, nx)."""
    e = np.concatenate([np.stack([glon[0], glat[0]], 1), np.stack([glon[-1], glat[-1]], 1),
                        np.stack([glon[:, 0], glat[:, 0]], 1), np.stack([glon[:, -1], glat[:, -1]], 1)])
    return float(earth_dist(e[:, 0], e[:, 1], lon, lat).min() / 1000.0)


def storm_domains(d, date, st):
    """Domains of folder d whose T grid contains the storm centre (parent first, None if not in the
    parent) and the distance (km) to the edge of each."""
    out = {}
    for t in nest_tiles(d, date):
        glon, glat = read_grid(domain_files(d, date, t)["grid"], "T")
        if vi_preproc.inside_domain(st["lon"] % 360.0, st["lat"], glon, glat):
            out[t] = edge_dist(glon, glat, st["lon"], st["lat"])
        elif t == 1:
            return None
    return out


def vit_line(line):
    """tcvitals.vi line: 1800W -> 1800E, 0000W -> 0000E (exhafs_atm_vi.sh)."""
    return line.replace("1800W", "1800E").replace("0000W", "0000E")


def select_storms(args, date):
    prior = (datetime.strptime(args.in_date, "%Y%m%d%H") - timedelta(hours=6)).strftime("%Y%m%d%H")
    old = {st["id"]: st for st in read_tcvitals(args.tc_vitals, prior)}
    storms = []
    bad = []
    current = read_tcvitals(args.tc_vitals, args.in_date, skipped=bad)
    if bad:
        log(f"  skip storm ids outside 01-49 and 90-99 in {os.path.basename(args.tc_vitals)}: {' '.join(bad)}")
    for st in current:
        tag = f"{st['id']} {st['name']}"
        if st["vmax"] <= args.vi_threshold:
            log(f"  skip {tag}: vmax {st['vmax']:.0f} <= {args.vi_threshold:g} m/s")
            continue
        doms = storm_domains(args.in_dir, date, st)
        if doms is None:
            log(f"  skip {tag}: centre {st['lat']:.1f}, {st['lon']:.1f} outside the parent domain")
            continue
        if doms[1] / DEG_KM < args.min_boundary_dist:
            log(f"  skip {tag}: {doms[1] / DEG_KM:.1f} deg from the parent domain edge (< {args.min_boundary_dist:g})")
            continue
        st = dict(st, doms=sorted(doms), edge=doms, basin=BASIN.get(st["id"][-1].upper(), "AL"))
        st["vit"] = vit_line(st["line"])
        st["vmax_vit"] = int(float(st["line"].split()[12]))
        st["int_mode"] = 0
        if st["id"] in old:
            old_vmax = int(float(old[st["id"]]["line"].split()[12]))
            st["int_mode"] = int(st["vmax_vit"] - old_vmax >= 5)
        storms.append(st)
    # tcutil_multistorm_sort.py -r: invests first, then by vmax, strongest last
    storms.sort(key=lambda s: (s["name"].upper() != "INVEST", s["vmax"]))
    for n, st in enumerate(storms):
        st["n"] = n + 1
        nests = [t for t in st["doms"] if t > 1]
        log(f"  storm {n + 1}: {st['id']} {st['name']} {st['lat']:.1f}, {st['lon']:.1f}, vmax {st['vmax_vit']} m/s "
            f"({st['how']}), int_mode {st['int_mode']}, domains {st['doms']}: "
            + ", ".join(f"tile {t} edge {st['edge'][t]:.0f} km" for t in st["doms"])
            + ("" if nests or len(nest_tiles(args.in_dir, date)) == 1 else "  (in no nest: parent only)"))
    return storms


# ---------------------------------------------------------------- stage 0
def preproc(args, src, src_dir, storms, out_dir, nproc):
    """hafsvi_preproc of all storms from src_dir, both resolutions; returns {(res tag, id): file}."""
    box1, box2 = VI_BOX[args.vi_radius]
    files = {}
    for res, radius in ((0.02, box1), (0.20, box2)):
        ns = argparse.Namespace(in_dir=src_dir, in_date=args.in_date, bg_files=args.bg_files, tc_vitals=None,
                                vi_threshold=args.vi_threshold, vortexradius=radius, res=res, nestdoms=0,
                                vi_cloud=args.vi_cloud, relaxzone=-99, interpolation_points=5, out_dir=out_dir,
                                nproc=nproc)
        log(f"stage 0 ({src}): hafsvi_preproc res {res}, {radius} deg")
        out = vi_preproc.run(ns, storms)
        tag = f"{res:.2f}".replace(".", "p")
        files.update({(tag, s): p for s, p in out.items()})
    return files


# ---------------------------------------------------------------- stages 1-3
def vi_storm(st, cfg, args, prep):
    """Stages 1-3 of one storm: vi_storm, an MPI program; returns (storm_anl, vi_inp it started from, storm_txt,
    messages)."""
    sid = st["id"]
    D = f"{cfg['work_dir']}/storm{st['n']}_{sid}"
    os.makedirs(D, exist_ok=True)
    with open(f"{D}/tcvitals.vi", "w") as fh:
        fh.write(st["vit"] + "\n")
    argv = ["--tcvital", f"{D}/tcvitals.vi", "--in_date", args.in_date, "--gesfhr", args.gesfhr,
            "--vi_inp", prep["init", "0p02", sid], "--vi_inp_coarse", prep["init", "0p20", sid],
            "--fix_dir", cfg["fix_dir"], "--int_mode", st["int_mode"], "--vi_cloud", args.vi_cloud,
            "--vi_radius", args.vi_radius, "--vi_force_cold_start", args.vi_force_cold_start,
            "--vi_storm_modification", args.vi_storm_modification,
            "--vi_warm_start_vmax_threshold", args.vi_warm_start_vmax_threshold,
            "--vi_bogus_vmax_threshold", args.vi_bogus_vmax_threshold, "--vi_pert_smth", args.vi_pert_smth,
            "--vi_slp_adjust", args.vi_slp_adjust, "--crfactor", args.crfactor, "--out_dir", D]
    if ("guess", "0p02", sid) in prep and ("guess", "0p20", sid) in prep:
        argv += ["--guess_inp", prep["guess", "0p02", sid], "--guess_inp_coarse", prep["guess", "0p20", sid]]
    for opt in ("atcf_init", "atcf_guess"):
        if getattr(args, opt):
            argv += [f"--{opt}", getattr(args, opt)]
    if args.vi_diag:
        argv.append("--diag")
    for f in ("storm_anl.nc", "storm_txt", "vi_storm.json"):
        if os.path.lexists(f"{D}/{f}"):
            os.remove(f"{D}/{f}")
    log_path = f"{D}/vi_storm.log"
    pkg = __package__ or "hafs_datool"
    root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    env = dict(os.environ, OMP_NUM_THREADS="1")
    # The MPI child must import what this process imports. On WCOSS2 (ve/hafs) the child started with
    # sys.executable did not see the venv's site-packages (No module named 'netCDF4'), so pass this
    # process's site-packages on through PYTHONPATH.
    site_dirs = [p for p in sys.path if p and ("site-packages" in p or "dist-packages" in p) and os.path.isdir(p)]
    paths = [root, *(env["PYTHONPATH"].split(os.pathsep) if env.get("PYTHONPATH") else []), *site_dirs]
    env["PYTHONPATH"] = os.pathsep.join(dict.fromkeys(p for p in paths if p))
    cmd = cfg["aprun"] + [sys.executable, "-u", "-m", pkg, "vi_storm", *(str(a) for a in argv)]
    with open(log_path, "w") as fh:
        fh.write(" ".join(cmd) + "\n")
        fh.flush()
        r = subprocess.run(cmd, text=True, cwd=D, stdout=fh, stderr=subprocess.STDOUT, env=env)
    if r.returncode != 0 or not os.path.exists(f"{D}/vi_storm.json"):
        with open(log_path) as fh:
            tail = "".join(fh.readlines()[-20:])
        raise RuntimeError(f"vi_storm {sid} failed (exit {r.returncode}); last lines of {log_path}:\n{tail}")
    with open(f"{D}/vi_storm.json") as fh:
        res = json.load(fh)
    txt = f"{D}/storm_txt"
    return res["storm_anl"], res["vi_inp"], (txt if os.path.exists(txt) else None), \
        res["messages"] + [f"{res['path']}, {res['seconds']:.0f}s"]


def write_round(results, targets, paths):
    """Write the merged arrays: results {unit: [arrays]}, targets(unit) -> [(file key, var, index)],
    paths {file key: restart file}. Returns bytes written."""
    nbytes = 0
    order = sorted(results)
    for fkey in sorted({t[0] for u in order for t in targets(u)}):
        with nc.Dataset(paths[fkey], "r+") as ds:
            ds.set_auto_mask(False)
            ncv = {}
            for u in order:
                for a, (fk, name, index) in zip(results[u], targets(u)):
                    if fk != fkey:
                        continue
                    if name not in ncv:
                        ncv[name] = nc_var(ds, name)
                    ncv[name][index] = a
                    nbytes += a.nbytes
    return nbytes


def run_rounds(pool, task, nunits, nbytes, max_bytes, targets, paths, label):
    """Merge the units in rounds of at most max_bytes: all reads and merges of a round (workers),
    then its writes (this process). Returns {var: points without valid data}."""
    rounds, cur, mem = [], [], 0
    for u in range(nunits):
        if cur and mem + nbytes[u] > max_bytes:
            rounds.append(cur)
            cur, mem = [], 0
        cur.append(u)
        mem += nbytes[u]
    if cur:
        rounds.append(cur)
    miss = {}
    for r, units in enumerate(rounds):
        t1 = time.time()
        results = {}
        for u, arrays, nmiss in pool.imap_unordered(task, units, chunksize=1):
            results[u] = arrays
            for k, v in nmiss.items():
                miss[k] = miss.get(k, 0) + v
        t2 = time.time()
        nb = write_round(results, targets, paths)
        log(f"    {label} round {r + 1}/{len(rounds)}: read + merge {len(units)} units {t2 - t1:.1f}s, "
            f"wrote {nb / 1e9:.2f} GB {time.time() - t2:.1f}s")
        del results
    return {k: v for k, v in miss.items() if v}


def _vi_weights_task(t):
    s, g = t
    return vi_weights(_G["vis"][s], _G["grid"], g, _G["relax"], _G["points"], _G["cores"][s], _G["lont_c"])


def _vi_unit_task(u):
    unit = _G["units"][u]
    fkey = SCALARS[unit[1]][0] if unit[0] == "scalar" else "core"
    ds = nc.Dataset(_G["files"][fkey])
    ds.set_auto_mask(False)
    ctx = dict(_G["ctx"], ds_in={fkey: ds}, nmiss={})
    try:
        out = merge_unit(unit, ctx)
    finally:
        ds.close()
    return u, out, ctx["nmiss"]


def vi_merge_tile(cfg, tile, vis, inps, cores, ids):
    """hafsvi_postproc (hybrid merge) of the VI analyses into tile `tile` of the restart folder."""
    t0 = time.time()
    files = domain_files(cfg["in_dir"], cfg["date"], tile)
    for k in ("grid", "core", "tracer"):
        if not os.path.exists(files[k]):
            raise FileNotFoundError(f"missing {files[k]}")
    with nc.Dataset(files["core"]) as ds:
        nzr = ds.dimensions["zaxis_1"].size
        ny, nx = ds["T"].shape[-2:]
    nz = vis[0].nz
    if nzr != nz:
        raise ValueError(f"{files['core']} has {nzr} levels, VI has {nz}")
    _G.clear()
    _G.update(vis=vis, grid=files["grid"], relax=cfg["relaxzone"], points=cfg["points"], cores=cores,
              lont_c=center(read_grid(files["grid"], "T")[0]))
    tasks = [(s, g) for s in range(len(vis)) for g in ("T", "U", "V")]
    with get_context("fork").Pool(min(cfg["nproc"], len(tasks))) as pool:
        wl = pool.map(_vi_weights_task, tasks, chunksize=1)
    Wall = dict(zip(tasks, wl))
    use = [s for s in range(len(vis)) if any(Wall[s, g] is not None for g in ("T", "U", "V"))]
    if not use:
        log(f"  tile {tile}: no VI domain reaches it")
        return
    vis_u, inps_u = [vis[s] for s in use], [inps[s] for s in use]
    W = {(n, g): Wall[s, g] for n, s in enumerate(use) for g in ("T", "U", "V")}
    for n, s in enumerate(use):
        b = W[n, "T"]
        log(f"  tile {tile}: storm {ids[s]} VI weights on j {b['j0']}:{b['j1']} i {b['i0']}:{b['i1']}"
            if b else f"  tile {tile}: storm {ids[s]} touches only the wind points")
    boxT = union_box([W[n, "T"] for n in range(len(use))])
    boxW = wind_box(W, len(use), ny, nx)
    units = plan_units(nz, cfg["vi_cloud"], boxT, boxW)
    with nc.Dataset(files["grid"]) as ds:
        ds.set_auto_mask(False)
        C = uv_coeff(grid_var(ds, "grid_lon"), grid_var(ds, "grid_lat"))
    ctx = dict(vis=vis_u, inps=inps_u, W=W, C=C, nz=nz, boxT=boxT, boxW=boxW, winds_full_domain=False,
               core_mass=False)
    tg = [unit_targets(u, boxT, boxW, ny, nx) for u in units]
    nbytes = [sum(int(np.prod(t[3])) * 4 for t in tl) for tl in tg]
    _G.clear()
    _G.update(units=units, files=files, ctx=ctx)
    log(f"  tile {tile} ({nx}x{ny}): {len(use)} storm(s) {[ids[s] for s in use]}, {len(units)} units, "
        f"weights {time.time() - t0:.1f}s")
    with get_context("fork").Pool(cfg["nproc"]) as pool:
        miss = run_rounds(pool, _vi_unit_task, len(units), nbytes, cfg["max_bytes"],
                          lambda u: [t[:3] for t in tg[u]], {"core": files["core"], "tracer": files["tracer"]},
                          f"tile {tile}")
    if miss:
        log(f"  WARNING: tile {tile}: points without valid data kept their restart value: {miss}")
    log(f"  tile {tile} done: {time.time() - t0:.1f}s")


def _vr_weights_task(t):
    s, g = t
    st = _G["storms"][s]
    return vortex_weights(st["grid"], _G["dgrid"], g, st["lon"], st["lat"], st["r1"], st["r2"], _G["points"],
                          st["core"])


def _vr_unit_task(u):
    f, unit = _G["file"], _G["units"][u]
    dd = open_nc(f["dst"])
    sds = {s: open_nc(f["srcs"][s]) for s in unit["storms"]}
    bds = {s: open_nc(f["bgs"][s]) for s in unit["storms"]}
    nmiss = {}
    try:
        if unit["kind"] == "wind":
            out = merge_wind(unit, dd, sds, bds, _G["storms"], _G["W"], _G["wm"], _G["C"], {}, _G["band"],
                             _G["ctx"])
        else:
            out = merge_scalar(unit, dd, sds, bds, _G["W"], _G["band"], nmiss, _G["ctx"])
    finally:
        for d in [dd, *sds.values(), *bds.values()]:
            d.close()
    return u, out, nmiss


def nest_to_parent(cfg, vstorms, bg_dir):
    """vortexreplace (hybrid, phis kept) of the updated nests into the parent, VI variables only."""
    t0 = time.time()
    date, ymdh = cfg["date"], cfg["ymdh"]
    ns = argparse.Namespace(in_file=["fv_core.res", "fv_tracer.res"], out_dir=cfg["in_dir"], mode="hybrid",
                            core_terrain="keep")
    plan = make_plan(ns, date, ymdh, vstorms, 1)
    dgrid = Grid(plan["dgrid"])
    keep = {"u", "ua", "va"} | {v[1] for v in SCALARS[:NSCALAR[cfg["vi_cloud"]]]}
    for f in plan["files"]:
        dropped = sorted({u["var"] for u in f["units"] if u["var"] not in keep})
        f["units"] = [u for u in f["units"] if u["var"] in keep]
        log(f"  {os.path.basename(f['dst'])}: merged " + ", ".join(sorted({u['var'] for u in f['units']}))
            + (f"; not changed by the VI: {', '.join(dropped)}" if dropped else ""))
        for msg in f["notes"]:
            log(f"  {os.path.basename(f['dst'])}: {msg}")
    need = set()
    for f in plan["files"]:
        for u in f["units"]:
            need |= {"U", "V"} if u["kind"] == "wind" else {u["g"]}
    tasks = [(s, g) for s in range(len(vstorms)) for g in ("T", "U", "V") if g in need]
    _G.clear()
    _G.update(storms=vstorms, dgrid=dgrid, points=cfg["points"])
    with get_context("fork").Pool(min(cfg["nproc"], len(tasks))) as pool:
        wl = pool.map(_vr_weights_task, tasks, chunksize=1)
    W = {(s, g): None for s in range(len(vstorms)) for g in ("T", "U", "V")}
    W.update(zip(tasks, wl))
    for s, st in enumerate(vstorms):
        b = W[s, "T"]
        log(f"  storm {st['id']} tile {st['tile']} -> parent, vortex radius {st['r1']:.0f}:{st['r2']:.0f} km, "
            f"core {st['core'][0]:.0f}:{st['core'][1]:.0f} km: "
            + (f"{b['nmerge']} T points ({b['ncore']} nest only) on j {b['j0']}:{b['j1']} i {b['i0']}:{b['i1']}"
               if b else "no parent point"))
    band = {}
    for g in ("T", "U", "V"):
        if g in need:
            m = np.zeros(dgrid.shape(g), bool)
            for s in range(len(vstorms)):
                m |= affected(W[s, g], dgrid.shape(g))
            band[g] = row_band(m)
    wm = None
    if "U" in need:
        wm = {s: wind_masks(affected(W[s, "U"], dgrid.shape("U")), affected(W[s, "V"], dgrid.shape("V")))
              for s in range(len(vstorms))}
        band["windU"] = row_band(np.logical_or.reduce([wm[s][0] for s in wm]))
        band["windV"] = row_band(np.logical_or.reduce([wm[s][1] for s in wm]))
    C = dgrid.uv_coeff() if "U" in need else None
    for st in vstorms:
        st["grid"].uv_coeff()                      # cached before the workers fork
    nx = dgrid.nx
    for f in plan["files"]:
        units = [u for u in f["units"]
                 if (band.get("windU") if u["kind"] == "wind" else band.get(u["g"])) is not None]
        if not units:
            continue

        def targets(u, units=units):
            unit = units[u]
            if unit["kind"] == "wind":
                return [("dst", name, unit["idx"] + (slice(*band[key]), slice(None)))
                        for name, key in (("u", "windU"), ("v", "windV")) if band[key] is not None]
            j0, j1 = band[unit["g"]]
            return [("dst", unit["var"], unit["idx"] + (slice(j0, j1), slice(None)))]

        def size(unit):
            if unit["kind"] == "wind":
                return sum((band[k][1] - band[k][0]) * (nx + (k == "windV")) * np.dtype(unit["dtype"]).itemsize
                           for k in ("windU", "windV") if band[k] is not None)
            j0, j1 = band[unit["g"]]
            return (j1 - j0) * dgrid.shape(unit["g"])[1] * np.dtype(unit["dtype"]).itemsize

        _G.clear()
        _G.update(file=f, units=units, storms=vstorms, W=W, wm=wm, C=C, band=band,
                  ctx=dict(mode="hybrid", keep_terrain=True, tracer=f["tracer"]))
        with get_context("fork").Pool(cfg["nproc"]) as pool:
            miss = run_rounds(pool, _vr_unit_task, len(units), [size(u) for u in units], cfg["max_bytes"],
                              targets, {"dst": f["dst"]}, os.path.basename(f["dst"]))
        if miss:
            log(f"  WARNING: {os.path.basename(f['dst'])}: points without valid data kept their value: {miss}")
    log(f"  parent from the nests done: {time.time() - t0:.1f}s")


def vortex_radius(text):
    """--vortexradius R1:R2 (km) or auto (None)."""
    if text.strip().lower() == "auto":
        return None
    v = [float(x) for x in re.split(r"[:\-]", text.strip()) if x]
    if len(v) != 2 or not 0 <= v[0] < v[1]:
        raise ValueError(f"--vortexradius {text}: expected R1:R2 km with R1 < R2, or auto")
    return v


def copy_files(pairs, nthreads=8):
    with ThreadPoolExecutor(nthreads) as ex:
        list(ex.map(lambda p: shutil.copy2(*p), pairs))


# ---------------------------------------------------------------- main
def run(args):
    t_start = time.time()
    if not re.fullmatch(r"\d{10}", args.in_date):
        raise ValueError(f"--in_date {args.in_date}: expected yyyymmddhh, e.g. 2024100518")
    datetime.strptime(args.in_date, "%Y%m%d%H")
    check_core_radius(args.core_radius)
    vrad = vortex_radius(args.vortexradius)
    stages = set(args.stages.replace(",", ""))
    nproc = args.nproc or int(os.environ.get("SLURM_CPUS_PER_TASK", len(os.sched_getaffinity(0))))
    date = f"{args.in_date[:8]}.{args.in_date[8:]}0000"
    ymdh = f"{args.in_date[0:4]}_{args.in_date[4:6]}_{args.in_date[6:8]}_{args.in_date[8:10]}"
    work_dir = os.path.abspath(args.work_dir or f"hafsvi_{args.in_date}")
    os.makedirs(work_dir, exist_ok=True)
    args.in_dir = os.path.abspath(args.in_dir)
    fix_dir = hafs_dir(args.fix_dir, "FIXhafs", "/fix_vi", "fix/fix_vi")
    if stages & set("123"):
        if not (fix_dir and os.path.exists(f"{fix_dir}/hafs_storm_axisy_47")):
            raise FileNotFoundError(f"hafs_storm_axisy_47 not in --fix_dir {fix_dir}")
    for f in args.bg_files or []:
        if not os.path.exists(f):
            log(f"WARNING: --bg_files {f} not found: VI domain parts outside the restart get missing values")
            args.bg_files = None
    tiles = nest_tiles(args.in_dir, date)
    log(f"hafsvi: {args.in_dir} {date}, tiles {tiles}, {nproc} processes, VI domain {args.vi_radius} deg "
        f"{VI_BOX[args.vi_radius]}, vi_cloud {args.vi_cloud}, parent merge {args.parent_merge}, work {work_dir}")
    log(f"  fix {fix_dir}")

    # ---- storms
    storms = select_storms(args, date)
    if not storms:
        log("no storm for VI: the restart files are unchanged")
        return
    ids = [st["id"] for st in storms]

    # ---- stage 0: VI input of all storms
    prep = {}
    pre_dir = f"{work_dir}/vi_prep"
    if "0" in stages:
        t0 = time.time()
        srcs = [("init", args.in_dir, storms)]
        if args.guess_dir and args.vi_force_cold_start != "yes":
            warm = [st for st in storms if st["vmax_vit"] >= args.vi_warm_start_vmax_threshold]
            gs = []
            for st in warm:
                d = storm_domains(args.guess_dir, date, st)
                if d is None:
                    log(f"  storm {st['id']}: not in the --guess_dir parent domain, no warm start")
                else:
                    gs.append(dict(st, doms=sorted(d)))
            if gs:
                srcs.insert(0, ("guess", args.guess_dir, gs))
        for src, d, sts in srcs:
            out = preproc(args, src, d, sts, f"{pre_dir}/{src}", nproc)
            prep.update({(src, r, s): p for (r, s), p in out.items()})
        log(f"stage 0 done: {time.time() - t0:.1f}s")
    else:
        for src in ("guess", "init"):
            for st in storms:
                for r in ("0p02", "0p20"):
                    p = f"{pre_dir}/{src}/vi_inp_{r}_{st['id']}.nc"
                    if os.path.exists(p):
                        prep[src, r, st["id"]] = p

    # ---- stages 1-3: the VI of every storm, all at once
    if args.vi_aprun:
        aprun = args.vi_aprun.split()
    else:
        cpt = max(1, nproc // (args.vi_ntasks * len(storms)))
        aprun = ["srun", "--overlap", "--cpu-bind=none", "--nodes=1", f"--ntasks={args.vi_ntasks}",
                 f"--cpus-per-task={cpt}"]
    cfg = dict(work_dir=work_dir, fix_dir=fix_dir, aprun=aprun)
    anl, inp, txt = {}, {}, None
    if stages & set("123"):
        t0 = time.time()
        log(f"stages 1-3: the VI of {len(storms)} storm(s) at once, each launched with '{' '.join(aprun)}'")
        with ThreadPoolExecutor(len(storms)) as ex:
            futs = {st["id"]: ex.submit(vi_storm, st, cfg, args, prep) for st in storms}
        for st in storms:
            a, i, t, msgs = futs[st["id"]].result()
            anl[st["id"]], inp[st["id"]] = a, i
            txt = t or txt
            for m in msgs:
                log(f"  storm {st['id']}: {m}")
        log(f"stages 1-3 done: {time.time() - t0:.1f}s")
    else:
        for st in storms:
            D = f"{work_dir}/storm{st['n']}_{st['id']}"
            anl[st["id"]] = f"{D}/storm_anl.nc"
            inp[st["id"]] = prep.get(("init", "0p02", st["id"]), f"{pre_dir}/init/vi_inp_0p02_{st['id']}.nc")
            if os.path.exists(f"{D}/vi_storm.json"):
                with open(f"{D}/vi_storm.json") as fh:
                    inp[st["id"]] = json.load(fh)["vi_inp"]
            if os.path.exists(f"{D}/storm_txt"):
                txt = f"{D}/storm_txt"

    # ---- stage 4: restart update
    if "4" not in stages:
        log(f"--- hafsvi completed (no stage 4) in {time.time() - t_start:.1f}s ---")
        return
    t4 = time.time()
    vis = [ViNC(anl[s]) for s in ids]
    inps = [ViNC(inp[s]) for s in ids]
    check_vi_files(vis, inps, args.vi_cloud)
    cores, msgs = storm_cores(vis, args.core_radius)
    log("stage 4: hybrid merge of the VI analyses")
    for s, m in zip(ids, msgs):
        log(f"{m} [{s}]")
    mcfg = dict(in_dir=args.in_dir, date=date, ymdh=ymdh, nproc=nproc, relaxzone=args.relaxzone,
                points=args.interpolation_points, vi_cloud=args.vi_cloud, max_bytes=args.max_mem_gb * 1e9)
    nested = [st for st in storms if max(st["doms"]) > 1]
    bg_dir = f"{work_dir}/RESTART_before_vi"
    if args.parent_merge == "nest" and nested:
        # the nests before the VI: the background of the nest -> parent increments
        os.makedirs(bg_dir, exist_ok=True)
        t0 = time.time()
        pairs = []
        for t in sorted({max(st["doms"]) for st in nested}):
            fl = domain_files(args.in_dir, date, t)
            pairs += [(fl[k], f"{bg_dir}/{os.path.basename(fl[k])}") for k in ("core", "tracer")]
        copy_files(pairs)
        log(f"  copied the nests before the VI to {bg_dir}: {time.time() - t0:.1f}s")
    for t in [t for t in tiles if t > 1]:
        vi_merge_tile(mcfg, t, vis, inps, cores, ids)
    if args.parent_merge == "vi" or not nested:
        vi_merge_tile(mcfg, 1, vis, inps, cores, ids)
    else:
        vstorms = []
        for st in nested:
            n = ids.index(st["id"])
            src = max(st["doms"])
            r1, r2 = vrad if vrad else (0.75 * 0.9 * st["edge"][src], 0.9 * st["edge"][src])
            lon = st["lon_t"] % 360.0
            p = grid_file(args.in_dir, ymdh, src)
            vstorms.append(dict(dir=args.in_dir, tile=src, id=st["id"], lon=lon, lat=st["lat_t"], bg_dir=bg_dir,
                                grid=Grid(p), grid_path=p, r1=r1, r2=r2, core=(cores[n][2], cores[n][3])))
        nest_to_parent(mcfg, vstorms, bg_dir)
        rest = [ids.index(st["id"]) for st in storms if max(st["doms"]) == 1]
        if rest:
            log(f"  storms in no nest into the parent with their VI analysis: {[ids[n] for n in rest]}")
            vi_merge_tile(mcfg, 1, [vis[n] for n in rest], [inps[n] for n in rest], [cores[n] for n in rest],
                          [ids[n] for n in rest])
    if txt:
        shutil.copy2(txt, f"{args.in_dir}/storm_txt")
        log(f"  copied {txt} to {args.in_dir}/storm_txt")
    log(f"stage 4 done: {time.time() - t4:.1f}s")
    for s in ids:
        log(f"  {s}: {anl[s]}")
    log(f"--- hafsvi completed in {time.time() - t_start:.1f}s ---")


if __name__ == "__main__":
    main()
