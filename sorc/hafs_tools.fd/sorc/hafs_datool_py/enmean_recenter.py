"""
Ensemble mean and recenter of the ensemble around a control (the deterministic analysis), with MPI
(hafs_tools_enmean_recenter.x, sorc/hafs_enmean_recenter/ens_mean_recenter.f90 of HAFS, from the
RRFS ens_mean_recenter by Ming Hu), on the restart folders directly.

authors and history:
     -- 202202, Fortran ens_mean_recenter.f90 created by Ming Hu (GSL)
     -- 202611, Fortran: abort on netCDF errors (nc_check), by Yonghui Weng
     -- 202611, Python version created by Yonghui Weng: restart folders and arguments instead of
                the namelist and the fv3sar_tile1_memNNN_* / control_* / rec_* files
     -- 202611, --mean_dir with the recenter: the mean of the recentered members

    # recenter the EnKF analysis members around the control, in place, + their mean
    srun -n 40 python -u -m hafs_datool enmean_recenter --in_date 2025101606 --ens_size 40 \\
        --in_dir RESTART_analysis_ens --in_file fv_core.res fv_tracer.res \\
        --vars W DZ T delp ua va sphum liq_wat ice_wat rainwat snowwat graupel ice_nc rain_nc o3mr \\
        --bg_dir RESTART_ens --control_dir control --out_dir RESTART_analysis_ens \\
        --mean_dir RESTART_analysis_ens/anlmean
    # the ensemble mean only
    srun -n 40 python -u -m hafs_datool enmean_recenter --in_date 2025101606 --ens_size 40 \\
        --in_dir RESTART_ens --in_file fv_core.res fv_tracer.res sfc_data --vars T ua va sphum t2m ... \\
        --mean_dir RESTART_analysis_ens/ensmean

Files: member NNN is the folder {in_dir}/memNNN (--member_format, default mem{:03d}); its files are
--in_file, named as in the other tools with --in_date ({date}.{name}.tile1.nc, else {date}.{name}.nc,
e.g. fv_core.res, sfc_data), or taken as given without --in_date. --control_dir and --bg_dir/memNNN
hold files of the same names. Each variable of --vars is taken from the --in_file that has it.

  mean       = (1 / ens_size) sum of the members
  rec_member = member - mean + control, written to {out_dir}/memNNN/{file} (--control_dir, --out_dir);
               the moisture, hydrometeor and number variables are kept >= 0
  --mean_dir: {mean_dir}/{file} gets the mean of the recentered members when recentering (the
               control, except where values were clipped at 0), else the mean of the members

--bg_dir: complete restarts of the members, e.g. the backgrounds of a JEDI EnKF analysis, which
writes only the analysis variables (no u, v, sgs_tke, ...). A variable missing from a member file
is read from its background, and the output files are copies of the backgrounds, so the variables
not in --vars keep the background values. Without --bg_dir the output files are copies of the
member files (the mean files: of member 1).

Outputs are written to {file}.enmean_tmp and renamed when all ranks are done, so --out_dir may be
--in_dir (the members updated in place). Nothing is written if a file or variable is missing.

Precision as the Fortran: the fields are read as 4-byte reals (double variables too), the mean is
computed in double precision, the recentered members are rounded to 4-byte reals (written in the
variable's type); the mean is written in the variable's type from its double value.

Parallel layout, one pass: the (variable, level) units are done in rounds, one unit per rank; a
rank reads the slab of every member (and the control), computes the mean and the recentered
slabs, and sends each slab to the rank that owns its output file (MPI alltoall). Every output
file is owned and written by one rank, with netCDF4 serial writes (compressed files work).
"""

import argparse
import os
import shutil
import sys
import time
import traceback

os.environ.setdefault("HDF5_USE_FILE_LOCKING", "FALSE")   # before HDF5 loads

import numpy as np
import netCDF4 as nc

from . import parallel as par
from .grids import restart_file
from .parallel import log

# variables kept >= 0 after the recenter (ens_mean_recenter.f90)
POSITIVE = {"ref_f3d", "sphum", "liq_wat", "snowwat", "rainwat", "ice_wat", "o3mr", "q2m", "smois",
            "water_nc", "rain_nc", "ice_nc", "graupel"}
TMP = ".enmean_tmp"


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
    ap = argparse.ArgumentParser(prog="hafs_datool enmean_recenter", description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--in_dir", required=True, help="folder of the member folders memNNN")
    ap.add_argument("--ens_size", type=int, required=True, help="number of members (memNNN, NNN = 1 .. ens_size)")
    ap.add_argument("--member_format", default="mem{:03d}", help="member folder name (default mem{:03d})")
    ap.add_argument("--in_date", default=None,
                    help="restart date yyyymmddhh: --in_file are restart names (fv_core.res, sfc_data, ...)")
    ap.add_argument("--in_file", nargs="+", required=True,
                    help="files of each member: restart names with --in_date, else file names")
    ap.add_argument("--vars", nargs="+", required=True, help="variables to average / recenter (any of the files)")
    ap.add_argument("--bg_dir", default=None,
                    help="folder of complete member restarts (memNNN): missing variables and the output template")
    ap.add_argument("--control_dir", default=None, help="folder of the control files (recenter)")
    ap.add_argument("--out_dir", default=None, help="folder for the recentered members memNNN (may be --in_dir)")
    ap.add_argument("--mean_dir", default=None,
                    help="folder for the ensemble mean files: of the recentered members when recentering, "
                         "else of the members")
    ap.add_argument("--debug_level", type=int, default=1)
    args = ap.parse_args()
    if args.ens_size < 1:
        ap.error("--ens_size must be >= 1")
    if bool(args.control_dir) != bool(args.out_dir):
        ap.error("the recenter needs both --control_dir and --out_dir")
    if not (args.out_dir or args.mean_dir):
        ap.error("nothing to do: give --control_dir and --out_dir (recenter) and/or --mean_dir (mean)")
    if args.in_date and not (len(args.in_date) == 10 and args.in_date.isdigit()):
        ap.error(f"--in_date {args.in_date}: expected yyyymmddhh")
    if len(set(args.vars)) != len(args.vars):
        ap.error("--vars: a variable is given twice")
    return args


def run(args):
    t0 = time.time()
    ens, files = args.ens_size, args.in_file
    date = f"{args.in_date[:8]}.{args.in_date[8:]}0000" if args.in_date else None
    recenter = bool(args.out_dir)
    absd = {k: (os.path.abspath(getattr(args, k)) if getattr(args, k) else None)
            for k in ("in_dir", "bg_dir", "control_dir", "out_dir", "mean_dir")}

    def mdir(root, n):
        return f"{root}/{args.member_format.format(n)}"

    def fpath(folder, name):
        """A file of a folder: the restart name resolved with --in_date, else the name as given."""
        return restart_file(folder, date, name, 1) if date else f"{folder}/{name}"

    def fname(name):
        return os.path.basename(fpath(absd["in_dir"], name))     # same name in every folder

    log(f"enmean_recenter: {ens} members in {absd['in_dir']}, files {files}, {len(args.vars)} variables, "
        f"recenter {recenter}, mean {bool(args.mean_dir)}, {par.NPROC} ranks")

    # ---- variable -> file, checks of every input (rank 0), before anything is written
    problems, var_file, src, units = [], {}, {}, []
    if par.RANK == 0:
        first = {f: fpath(mdir(absd["in_dir"], 1), f) for f in files}
        firstbg = {f: fpath(mdir(absd["bg_dir"], 1), f) for f in files} if absd["bg_dir"] else {}
        for p in list(first.values()) + list(firstbg.values()):
            if not os.path.exists(p):
                problems.append(f"missing {p}")
        if not problems:
            def varnames(p):
                with nc.Dataset(p) as ds:
                    return set(ds.variables)
            names = {f: varnames(p) for f, p in first.items()}
            bgnames = {f: varnames(p) for f, p in firstbg.items()}
            for v in args.vars:
                where = [f for f in files if v in names[f]] or [f for f in files if v in bgnames.get(f, ())]
                if len(where) != 1:
                    problems.append(f"{v} is in {len(where)} of the files {files} of member 1"
                                    + (" (or its background)" if firstbg else ""))
                else:
                    var_file[v] = where[0]
        shapes = {}
        for n in range(1, ens + 1):
            if problems:
                break
            for f in files:
                pm = fpath(mdir(absd["in_dir"], n), f)
                pb = fpath(mdir(absd["bg_dir"], n), f) if absd["bg_dir"] else None
                missing = [p for p in (pm, pb) if p and not os.path.exists(p)]
                if missing:
                    problems += [f"missing {p}" for p in missing]
                    continue
                dm = nc.Dataset(pm)
                db = nc.Dataset(pb) if pb else None
                for v in (v for v in args.vars if var_file.get(v) == f):
                    ds = dm if v in dm.variables else db if db is not None and v in db.variables else None
                    if ds is None:
                        problems.append(f"{v} not in {pm}" + (f" nor {pb}" if pb else ""))
                        continue
                    src[n, v] = "m" if ds is dm else "b"
                    shapes.setdefault(v, ds[v].shape)
                    if ds[v].shape != shapes[v]:
                        problems.append(f"{v}{ds[v].shape} in {ds.filepath()}, {shapes[v]} in member 1")
                dm.close()
                if db is not None:
                    db.close()
        if recenter and not problems:
            for f in set(var_file.values()):
                p = fpath(absd["control_dir"], f)
                if not os.path.exists(p):
                    problems.append(f"missing {p}")
                    continue
                with nc.Dataset(p) as dc:
                    for v in (v for v in args.vars if var_file[v] == f):
                        if v not in dc.variables:
                            problems.append(f"{v} not in {p}")
                        elif dc[v].shape != shapes[v]:
                            problems.append(f"{v}{dc[v].shape} in {p}, {shapes[v]} in the members")
        if not problems:
            units = [(v, i) for v in args.vars for i in np.ndindex(*shapes[v][:-2])]
    problems = par.comm.bcast(problems, root=0)
    if problems:
        if par.RANK == 0:
            for p in problems[:50]:
                print(f"FATAL ERROR: {p}", flush=True)
        par.comm.Abort(1)
    var_file, src, units = par.comm.bcast((var_file, src, units), root=0)
    used = [f for f in files if f in var_file.values()]
    log(f"  {len(units)} (variable, level) units; "
        + "; ".join(f"{f}: {' '.join(v for v in args.vars if var_file[v] == f)}" for f in used))

    # ---- output files, their owners and templates
    outputs = []      # (kind, file, member)
    if args.mean_dir:
        outputs += [("mean", f, 0) for f in used]
    if recenter:
        outputs += [("rec", f, n) for f in used for n in range(1, ens + 1)]
    owner = {o: k % par.NPROC for k, o in enumerate(outputs)}

    def final(o):
        kind, f, n = o
        return f"{absd['mean_dir']}/{fname(f)}" if kind == "mean" else f"{mdir(absd['out_dir'], n)}/{fname(f)}"

    def template(o):
        kind, f, n = o
        return fpath(mdir(absd["bg_dir"] or absd["in_dir"], max(n, 1)), f)

    mine = {}
    for o in outputs:
        if owner[o] == par.RANK:
            os.makedirs(os.path.dirname(final(o)), exist_ok=True)
            shutil.copyfile(template(o), final(o) + TMP)
            ds = nc.Dataset(final(o) + TMP, "r+")
            ds.set_auto_mask(False)
            mine[o] = ds
    par.comm.Barrier()
    log(f"  {len(outputs)} output files prepared: {time.time() - t0:.1f}s")

    open_in = {}

    def dset(p):
        if p not in open_in:
            ds = nc.Dataset(p)
            ds.set_auto_mask(False)
            open_in[p] = ds
        return open_in[p]

    def member_slab(n, v, idx):
        root = absd["in_dir"] if src[n, v] == "m" else absd["bg_dir"]
        return np.asarray(dset(fpath(mdir(root, n), var_file[v]))[v][idx], np.float32)

    # ---- rounds of one unit per rank: read, mean, recenter, send each slab to its file's owner
    t1 = time.time()
    nround = (len(units) + par.NPROC - 1) // par.NPROC
    for rnd in range(nround):
        send = [[] for _ in range(par.NPROC)]
        k = rnd * par.NPROC + par.RANK
        if k < len(units):
            v, lead = units[k]
            idx = lead + (slice(None), slice(None))
            f = var_file[v]
            mem, mean = [], None
            for n in range(1, ens + 1):                    # members as real 4, the mean in double
                a = member_slab(n, v, idx)
                mem.append(a)
                mean = a.astype(np.float64) if mean is None else mean + a.astype(np.float64)
            mean = mean * (1.0 / ens)
            out_mean = mean                                # mean-only: the members' mean
            if recenter:
                c = np.asarray(dset(fpath(absd["control_dir"], f))[v][idx], np.float32).astype(np.float64)
                rsum = None
                for n in range(1, ens + 1):
                    r = (mem[n - 1].astype(np.float64) - mean + c).astype(np.float32)   # as d4r4 (real 4)
                    if v in POSITIVE:
                        r = np.maximum(r, np.float32(0.0))
                    send[owner[("rec", f, n)]].append((("rec", f, n), v, idx, r))
                    rsum = r.astype(np.float64) if rsum is None else rsum + r.astype(np.float64)
                out_mean = rsum * (1.0 / ens)              # recenter: the recentered members' mean
            if args.mean_dir:
                send[owner[("mean", f, 0)]].append((("mean", f, 0), v, idx, out_mean))
        for items in par.comm.alltoall(send):
            for o, v, idx, a in items:
                var = mine[o][v]
                var[idx] = a.astype(var.dtype)        # mean: real 4 or double; rec: the real 4 value
        if args.debug_level > 1 or (args.debug_level > 0 and (rnd + 1) % max(1, nround // 10) == 0):
            log(f"  round {rnd + 1}/{nround}: {time.time() - t1:.1f}s")
    for ds in list(open_in.values()) + list(mine.values()):
        ds.close()
    par.comm.Barrier()                 # every rank has read its inputs: now replace the outputs
    for o in mine:
        os.replace(final(o) + TMP, final(o))
    par.comm.Barrier()
    if args.mean_dir:
        log(f"  ensemble mean ({'of the recentered members' if recenter else 'of the members'}): "
            f"{', '.join(final(o) for o in outputs if o[0] == 'mean')}")
    if recenter:
        log(f"  recentered members: {mdir(absd['out_dir'], 1)} .. {args.member_format.format(ens)}: "
            f"{', '.join(fname(f) for f in used)}")
    log(f"=== enmean_recenter completed in {time.time() - t0:.1f}s ===")


if __name__ == "__main__":
    main()
