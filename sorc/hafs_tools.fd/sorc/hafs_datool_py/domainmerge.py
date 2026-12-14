"""
Merge whole source domains into a target domain, with MPI (hafs_datool.x remap: hafs_remap with
tc%vortexrep=0, sub_hafs_remap.f90 and sub_tools.f90; the domainmerge merge method of
exhafs_merge.sh).

authors and history:
     -- 202102, Fortran sub_hafs_remap.f90 created by Yonghui Weng
     -- 202611, Python version created by Yonghui Weng

    srun --ntasks=${SLURM_NTASKS} python -u -m hafs_datool remap \
        --in_dir RESTARTtmp --in_tile 1 --in_date 2024100518 \
        --in_file fv_core.res fv_tracer.res fv_srf_wnd.res \
        --out_dir RESTART_merge --out_tile 2 [--relaxzone 30]

The restart files in --out_dir are updated IN PLACE: copy them first.

Files and tiles as vortexreplace: tile --in_tile of each --in_dir into tile(s) --out_tile of
--out_dir, {date}.{name}.tile1.nc / {date}.{name}.nc for tile 1, {date}.{name}.nest0n.tilen.nc
for tile n, grids grid_mspec, else grid_spec. Several --in_dir are merged one after the other,
each into the result of the ones before, as running the Fortran once per source.

Method (as in the Fortran): every target point that falls inside the source domain takes the
source value (nearest source point and its 5-point stencil neighbours, the first
--interpolation_points, weights exp(-r/2 km)); within --relaxzone points of the source domain
edge (target points more than 2 points from the target edge) the target weight grows linearly
from 0 to 1 at the edge; outside the source domain the target keeps its value. --relaxzone
default: min(30, min(source and target grid sizes) / 10) as the Fortran; 0 turns it off. u, v
are merged as earth winds. Every variable with two or more dimensions that the target file and
the source file share is merged level by level.

Differences from the Fortran: those of vortexreplace (double precision distances, only the
merged area is written, no 9.999e20 in restarts).
"""

import argparse
import os
import sys
import time
import traceback
from datetime import datetime

os.environ.setdefault("HDF5_USE_FILE_LOCKING", "FALSE")   # before HDF5 loads

from . import parallel as par
from .grids import Grid, grid_file
from .parallel import log
from .vortexreplace import do_tile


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
    ap = argparse.ArgumentParser(prog="hafs_datool remap", description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--in_date", required=True, help="restart date yyyymmddhh, e.g. 2024100518")
    ap.add_argument("--in_dir", nargs="+", required=True, help="source restart folders, merged in order")
    ap.add_argument("--in_tile", nargs="+", type=int, default=[1],
                    help="source tile (1 = parent, n = nest0n.tilen) for all --in_dir, or one per --in_dir (default 1)")
    ap.add_argument("--in_file", nargs="+", default=["fv_core.res", "fv_tracer.res", "fv_srf_wnd.res"],
                    help="restart file names (default fv_core.res fv_tracer.res fv_srf_wnd.res)")
    ap.add_argument("--out_dir", required=True, help="target restart folder, updated in place")
    ap.add_argument("--out_tile", nargs="+", type=int, default=[1],
                    help="target tile(s) 1-99: 1 = parent, n = nest0n.tilen (default 1)")
    ap.add_argument("--relaxzone", type=int, default=-1,
                    help="relax zone at the source domain edge, grid points (default: the Fortran's "
                         "min(30, smallest grid size / 10); 0 = none)")
    ap.add_argument("--interpolation_points", type=int, default=4,
                    help="first N points of the 5-point stencil S, W, C, E, N (default 4, as the Fortran)")
    ap.add_argument("--max_mem_gb", type=float, default=4.0,
                    help="merged data a rank keeps before writing (default 4)")
    ap.add_argument("--debug_level", type=int, default=1)
    ap.add_argument("--no_write", action="store_true", help="compute everything, write nothing")
    return ap.parse_args()


def run(args):
    t_start = time.time()
    ind = args.in_date.replace(".", "")[:10]
    datetime.strptime(ind, "%Y%m%d%H")                 # a valid date, else ValueError
    date = f"{ind[:8]}.{ind[8:10]}0000"
    ymdh = f"{ind[0:4]}_{ind[4:6]}_{ind[6:8]}_{ind[8:10]}"
    ndir = len(args.in_dir)
    tiles = args.in_tile * ndir if len(args.in_tile) == 1 else args.in_tile
    if len(tiles) != ndir:
        raise ValueError(f"--in_tile: {len(args.in_tile)} values for {ndir} --in_dir")
    for n in args.in_tile + args.out_tile:
        if not 1 <= n <= 99:
            raise ValueError(f"tile {n}: --in_tile and --out_tile must be 1-99")
    if not 1 <= args.interpolation_points <= 9999:
        args.interpolation_points = 4                  # as the Fortran
    args.out_tile = list(dict.fromkeys(args.out_tile))
    # what vortexreplace.do_tile and make_plan read: a plain replace merge
    args.mode, args.core_terrain, args.in_bg_dir = "replace", "keep", None

    sources = []
    for n, d in enumerate(args.in_dir):
        p = grid_file(d, ymdh, tiles[n])
        if not os.path.exists(p):
            raise FileNotFoundError(f"missing source grid {p}")
        sources.append(dict(dir=d, tile=tiles[n], id=f"source {n + 1}", grid_path=p, grid=Grid(p),
                            relax=args.relaxzone, core=None, bg_dir=None, lon=None, lat=None))
    log(f"{par.NPROC} ranks, {ndir} source domain(s), relax zone "
        + (f"{args.relaxzone}" if args.relaxzone >= 0 else "default (min(30, grid size / 10))")
        + f", interpolation points {args.interpolation_points}, target tile(s) {args.out_tile}")
    for n, s in enumerate(sources):
        log(f"  source {n + 1}: {s['dir']} tile {s['tile']} ({s['grid'].nx}x{s['grid'].ny})")
    for tile in args.out_tile:
        do_tile(args, date, ymdh, sources, tile, None, None)
    par.comm.Barrier()
    log(f"=== finished remap {args.out_dir} tile(s) {args.out_tile}: {time.time() - t_start:.1f}s ===")


if __name__ == "__main__":
    main()
