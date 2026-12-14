"""
HAFS VI of one storm, stages 1-3 of exhafs_atm_vi.sh in one MPI program: split, anl_pert, and anl_bogus or
anl_combine (+ anl_enhance), from the VI input (hafsvi_preproc) to the VI analysis.

authors and history:
     -- 202201, exhafs_atm_vi.sh (HAFS): the VI stages, one executable each, linked by fort.NN files
     -- 202611, Python version created by Yonghui Weng: the stages in one MPI program, the fields passed in
                memory, netCDF input and output

    srun -n 8 python -u -m hafs_datool vi_storm --tcvital tcvitals.vi --in_date 2024100518 \
        --vi_inp prep_init/vi_inp_0p02_12L.nc --vi_inp_coarse prep_init/vi_inp_0p20_12L.nc \
        [--guess_inp prep_guess/vi_inp_0p02_12L.nc --guess_inp_coarse prep_guess/vi_inp_0p20_12L.nc] \
        [--atcf_init trak.atcfunix.all] [--atcf_guess prior_trak.atcfunix.all] \
        --fix_dir fix/fix_vi --vi_cloud 2 --vi_radius 45 --out_dir storm1_12L [--diag]

Stages (the logic of exhafs_atm_vi.sh)
  1  prior cycle's vortex (warm start), when --guess_inp is given, --vi_force_cold_start is no and the
     TC-vitals vmax >= --vi_warm_start_vmax_threshold: the model track (create_trak_guess), split, anl_pert.
  2  this cycle's vortex: the model track (create_trak_init), split (with the guess's filter radius after
     stage 1), anl_pert.
  3  anl_bogus when vmax >= --vi_bogus_vmax_threshold and there is no guess vortex; else anl_combine of the
     guess vortex (warm start) or this cycle's vortex into this cycle's environment, and anl_enhance when
     the combined vortex is weaker than observed.
Outputs in --out_dir: storm_anl.nc (the VI analysis, on the grid of --vi_inp), storm_txt (vmax and psfc,
observed and of the analysis; not after anl_bogus) and vi_storm.json (what ran, for hafsvi); with --diag
also the intermediate states: env_{guess,init}.nc (split's environment), pert_{guess,init}.nc (the smoothed
storm perturbation on the pressure levels) and env_new.nc (anl_combine's input of anl_enhance).

Every rank holds rows of the 3-D fields (vi_io.ViData); the VI input is read from its netCDF file on first
use. The stages are the functions of vi_split, vi_pert, vi_combine, vi_enhance and vi_bogus.
"""

import argparse
import json
import os
import sys
import time
from datetime import datetime, timedelta

os.environ.setdefault("HDF5_USE_FILE_LOCKING", "FALSE")   # before HDF5 loads

from . import parallel as par
from . import vi_io as vio
from . import vi_trak
from .vi_bogus import anl_bogus
from .vi_combine import anl_combine
from .vi_enhance import anl_enhance
from .vi_pert import anl_pert
from .vi_split import split

VI_DOMSIZE = (45, 25, 15)


def log(msg):
    par.log(msg)


def parse_args(argv=None):
    ap = argparse.ArgumentParser(prog="hafs_datool vi_storm", description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--tcvital", required=True, help="the storm's TC-vitals line (tcvitals.vi)")
    ap.add_argument("--in_date", required=True, help="analysis date yyyymmddhh")
    ap.add_argument("--gesfhr", type=int, default=6,
                    help="hours from the prior cycle to --in_date: the guess forecast hour (default 6)")
    ap.add_argument("--vi_inp", required=True, help="0.02-deg VI input of this cycle (hafsvi_preproc, netCDF)")
    ap.add_argument("--vi_inp_coarse", required=True, help="0.20-deg VI input of this cycle")
    ap.add_argument("--guess_inp", default=None, help="0.02-deg VI input of the prior-cycle forecast (warm start)")
    ap.add_argument("--guess_inp_coarse", default=None, help="0.20-deg VI input of the prior-cycle forecast")
    ap.add_argument("--atcf_init", default=None, help="tracker ATCF file (trak.atcfunix.all) of this cycle")
    ap.add_argument("--atcf_guess", default=None, help="tracker ATCF file of the prior-cycle forecast")
    ap.add_argument("--fix_dir", required=True, help="fix_vi: hafs_storm_deep[_jtwc], hafs_storm_shallow")
    ap.add_argument("--int_mode", type=int, default=0, help="1: vmax rose >= 5 m/s in 6 h (default 0)")
    ap.add_argument("--vi_cloud", type=int, choices=[0, 1, 2], default=0)
    ap.add_argument("--vi_radius", type=int, choices=VI_DOMSIZE, default=45, help="vi_domain_size (default 45)")
    ap.add_argument("--vi_force_cold_start", choices=["yes", "no"], default="no")
    ap.add_argument("--vi_storm_modification", choices=["yes", "no", "auto", "vmax_threshold"], default="yes")
    ap.add_argument("--vi_warm_start_vmax_threshold", type=float, default=20.0, help="m/s (default 20)")
    ap.add_argument("--vi_bogus_vmax_threshold", type=float, default=50.0, help="m/s (default 50)")
    ap.add_argument("--vi_pert_smth", type=int, default=0)
    ap.add_argument("--vi_slp_adjust", type=int, default=0)
    ap.add_argument("--crfactor", type=float, default=1.0)
    ap.add_argument("--out_dir", required=True)
    ap.add_argument("--diag", action="store_true", help="also write the intermediate states (netCDF)")
    return ap.parse_args(argv)


def main():
    args = parse_args()
    par.init()
    try:
        run(args)
    except Exception:
        import traceback
        sys.stdout.flush()
        print(f"FATAL ERROR on rank {par.RANK}:\n{traceback.format_exc()}", file=sys.stderr, flush=True)
        par.comm.Abort(1)


def initopt(mode, vdif, vmax_trk, vmax_vit):
    """Storm modification (0) or not (1), vi_storm_modification of exhafs_atm_vi.sh."""
    if mode == "auto":
        return 0 if (vdif >= 5 or vdif >= int(round(vmax_vit * 0.15))) else 1
    if mode == "vmax_threshold":
        return 0 if (vmax_trk >= 30 or vmax_vit >= 30) else 1
    return 1 if mode == "no" else 0


def write_pert(path, pert):
    """The storm perturbation (vi_io.StormPert) to a netCDF file (rank 0)."""
    import netCDF4 as nc
    if par.RANK != 0:
        return
    i0, i1, j0, j1 = pert.box
    with nc.Dataset(path, "w", format="NETCDF4") as ds:
        ds.createDimension("plev", len(pert.pcst))
        ds.createDimension("y", j1 - j0 + 1)
        ds.createDimension("x", i1 - i0 + 1)
        ds.setncatts(dict(storm=pert.name, box_i0=i0, box_i1=i1, box_j0=j0, box_j1=j1, clon_new=pert.clon_new,
                          clat_new=pert.clat_new, clon_nhc=pert.clon_nhc, clat_nhc=pert.clat_nhc, rmn=pert.rmn,
                          comment="storm perturbation (full - environment) in the box i0:i1, j0:j1 (0-based) of "
                                  "the VI grid, on the pressure levels plev"))
        v = ds.createVariable("plev", "f4", ("plev",))
        v.units = "Pa"
        v[:] = pert.pcst
        for n, a, units in (("slp", pert.slp, "Pa"), ("t", pert.t, "K"), ("u", pert.u, "m s-1"),
                            ("v", pert.v, "m s-1"), ("q", pert.q, "kg kg-1")):
            v = ds.createVariable(n, "f4", ("plev", "y", "x")[3 - a.ndim:])
            v.units = units
            v[:] = a


def run(args):
    t_start = time.time()
    c = vio.comm()
    os.makedirs(args.out_dir, exist_ok=True)
    out = args.out_dir
    with open(args.tcvital) as fh:
        vit = fh.readline().rstrip("\n")
    sid = vit[5:8]
    basin, id2 = vi_trak.BASINS.get(sid[2:3].upper(), "AL"), sid[:2]
    vmax_vit = int(float(vit.split()[12]))
    cdate = args.in_date
    itim = args.gesfhr
    cprior = (datetime.strptime(cdate, "%Y%m%d%H") - timedelta(hours=itim)).strftime("%Y%m%d%H")
    vc, dsize = args.vi_cloud, args.vi_radius
    log(f"vi_storm {sid}: vmax {vmax_vit} m/s, {c.Get_size()} ranks, vi_cloud {vc}, domain {dsize}")
    msgs = []

    def diag(state, name, names=None):
        if args.diag:
            state.write(f"{out}/{name}.nc", names or (vio.ATM + vio.cloud_names(vc)))

    inp = {"init": vio.ViData.open(args.vi_inp)}
    coarse = {"init": vio.ViData.open(args.vi_inp_coarse)}
    lines, perts, syms = {}, {}, {}

    # ---- Stage 1: prior cycle's vortex (warm start)
    initopt_guess = initopt_init = 0
    if (args.vi_force_cold_start != "yes" and vmax_vit >= args.vi_warm_start_vmax_threshold and args.guess_inp
            and args.guess_inp_coarse):
        t0 = time.time()
        inp["guess"] = vio.ViData.open(args.guess_inp)
        coarse["guess"] = vio.ViData.open(args.guess_inp_coarse)
        lines["guess"] = vi_trak.atcfunix_storm(args.atcf_guess, basin, id2)
        trak = vi_trak.create_trak_guess(vit, lines["guess"], sid)
        vmax_guess = vi_trak.track_vmax(lines["guess"], basin, id2, cprior, itim)
        env, perts["guess"] = split(inp["guess"], coarse["guess"], vit, [trak], ibgs=0, iflag_cold=0,
                                    crfactor=args.crfactor, vi_cloud=vc, domsize=dsize, itim=itim)
        diag(env, "env_guess")
        initopt_guess = initopt(args.vi_storm_modification, abs(vmax_guess - vmax_vit), vmax_guess, vmax_vit)
        syms["guess"] = anl_pert(env, inp["guess"], perts["guess"], vit, basin, initopt_guess, args.vi_pert_smth,
                                 args.int_mode)
        if args.diag:
            write_pert(f"{out}/pert_guess.nc", perts["guess"])
        del env
        msgs.append(f"stage 1 (guess): vmax_guess {vmax_guess} m/s, initopt {initopt_guess}, {time.time() - t0:.0f}s")

    # ---- Stage 2: this cycle's vortex (the environment is always this cycle's)
    t0 = time.time()
    lines["init"] = vi_trak.atcfunix_storm(args.atcf_init, basin, id2)
    trak = vi_trak.create_trak_init(vit, lines["init"], sid)
    vmax_init = vi_trak.track_vmax(lines["init"], basin, id2, cdate, 0)
    if "guess" in perts:
        ibgs, iflag_cold, rmn_guess = 1, 0, perts["guess"].rmn
    else:
        ibgs, iflag_cold, rmn_guess = 2, 1, None
    env, perts["init"] = split(inp["init"], coarse["init"], vit, [trak], ibgs=ibgs,
                               iflag_cold=iflag_cold, crfactor=1.0, vi_cloud=vc, domsize=dsize, rmn_guess=rmn_guess,
                               itim=itim)
    del coarse
    diag(env, "env_init")
    initopt_init = initopt(args.vi_storm_modification, abs(vmax_init - vmax_vit), vmax_init, vmax_vit)
    syms["init"] = anl_pert(env, inp["init"], perts["init"], vit, basin, initopt_init, args.vi_pert_smth,
                            args.int_mode)
    if args.diag:
        write_pert(f"{out}/pert_init.nc", perts["init"])
    msgs.append(f"stage 2 (init): vmax_init {vmax_init} m/s, ibgs {ibgs}, initopt {initopt_init}, tracker lines "
                f"{len(lines['init'])}, {time.time() - t0:.0f}s")

    # ---- Stage 3
    t0 = time.time()
    txt, path = None, None
    if vmax_vit >= args.vi_bogus_vmax_threshold and "guess" not in perts:
        anl = anl_bogus(env, inp["init"], perts["init"], vit, args.fix_dir, basin, vc)
        path = "bogus"
        msgs.append(f"stage 3: anl_bogus (vmax {vmax_vit} >= {args.vi_bogus_vmax_threshold:g} m/s, no guess vortex), "
                    f"{time.time() - t0:.0f}s")
    else:
        if vmax_vit >= args.vi_warm_start_vmax_threshold and "guess" in perts:
            src, iopt = "guess", initopt_guess
        else:
            src, iopt = "init", initopt_init
        gfs_flag = 0 if src == "init" else 6
        res = anl_combine(env, inp[src], perts[src], syms[src], vit, lines[src], basin, gfs_flag, iopt, vc, dsize,
                          itim)
        del env
        msgs.append(f"stage 3: anl_combine ({src} vortex, gfs_flag {gfs_flag}, initopt {iopt}), "
                    f"{time.time() - t0:.0f}s")
        if res.weak:
            t0 = time.time()
            diag(res.state, "env_new")
            anl, txt = anl_enhance(res.state, inp[src], vit, res.flag, res.param, args.fix_dir, basin, iflag_cold, vc,
                                   args.vi_slp_adjust)
            path = "combine+enhance"
            msgs.append(f"stage 3: anl_enhance (combined storm weaker than the TC-vitals), {time.time() - t0:.0f}s")
        else:
            anl, txt, path = res.state, res.txt, "combine"
    del perts, syms

    # ---- the VI analysis
    t0 = time.time()
    attrs = {k: v for k, v in inp["init"].attrs.items() if k in ("storm_id", "storm_name", "res", "vi_cloud")}
    attrs.update(title=f"HAFS VI analysis of {sid}", date=cdate, vi_path=path, tcvitals=vit,
                 source=os.path.abspath(args.vi_inp))
    anl.write(f"{out}/storm_anl.nc", vio.ATM + vio.cloud_names(vc), attrs)
    msgs.append(f"storm_anl.nc written in {time.time() - t0:.0f}s")
    if c.Get_rank() == 0:
        if txt is not None:
            with open(f"{out}/storm_txt", "w") as fh:
                fh.write("".join(f"{float(x):16.6f}" for x in txt) + "\n")
        elif os.path.exists(f"{out}/storm_txt"):
            os.remove(f"{out}/storm_txt")
        with open(f"{out}/vi_storm.json", "w") as fh:
            json.dump(dict(storm=sid, path=path, storm_anl=os.path.abspath(f"{out}/storm_anl.nc"),
                           vi_inp=os.path.abspath(args.vi_inp), messages=msgs,
                           storm_txt=None if txt is None else [float(x) for x in txt],
                           seconds=round(time.time() - t_start, 1)), fh, indent=1)
    for m in msgs:
        log(f"  {m}")
    log(f"--- vi_storm {sid} completed in {time.time() - t_start:.1f}s ---")
