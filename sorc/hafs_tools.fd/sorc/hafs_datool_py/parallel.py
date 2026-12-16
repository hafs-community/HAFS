"""MPI state and helpers shared by the MPI tools (vortexreplace, hafsvi_postproc, vi_storm).

authors and history:
     -- 202102, Fortran module_mpi.f90 created by Yonghui Weng
     -- 202611, Python version created by Yonghui Weng (mpi4py)

MPI starts in init(), called by each tool's main(), so the other modules can be imported
without it (plot and compare scripts, hafsvi_preproc). Use the state as parallel.RANK etc.
"""

import os
import sys
import time

import numpy as np

MPI = comm = None
RANK, NPROC = 0, 1


def init():
    """Start MPI (mpi4py) and set MPI, comm, RANK, NPROC."""
    global MPI, comm, RANK, NPROC
    from mpi4py import MPI as _MPI
    MPI = _MPI
    comm = MPI.COMM_WORLD
    RANK, NPROC = comm.Get_rank(), comm.Get_size()
    _check_launcher_size()


def _check_launcher_size():
    """Stop if the launcher started more ranks than MPI sees.

    When mpi4py loads a libmpi other than the launcher's (WCOSS2: Intel MPI's libmpi.so.12 under
    cray-pals mpiexec instead of Cray MPICH), every rank is an MPI singleton: each runs the whole
    job as rank 0 and they all write the same files. Set DATOOL_PY_ALLOW_SINGLETON=1 to skip.
    """
    if NPROC > 1 or os.environ.get("DATOOL_PY_ALLOW_SINGLETON"):
        return
    for var in ("PMI_SIZE", "SLURM_STEP_NUM_TASKS", "OMPI_COMM_WORLD_SIZE"):
        try:
            launched = int(os.environ.get(var, "1"))
        except ValueError:
            continue
        if launched > 1:
            lib = MPI.Get_library_version().splitlines()[0].strip()
            sys.stderr.write(
                f"FATAL ERROR: the launcher started {launched} ranks ({var}) but MPI sees 1: mpi4py "
                f"{os.path.dirname(MPI.__file__)} is using '{lib}', not the launcher's MPI. "
                f"On WCOSS2 see ush/hafs_datool_py_env.sh.inc (Cray MPICH lib-abi-mpich, "
                f"MPI4PY_MPIABI=mpich, MPI4PY_LIBMPI) and its output in the job log.\n")
            sys.stderr.flush()
            raise SystemExit(1)


def log(msg):
    if RANK == 0:
        print(f"[{time.strftime('%H:%M:%S')}] {msg}", flush=True)


def bcast_weights(wt, root):
    """Broadcast a grid_weights() result (dict of arrays or None) from root."""
    meta = None
    if RANK == root:
        meta = None if wt is None else {k: (v.shape, v.dtype.str) if isinstance(v, np.ndarray) else v
                                        for k, v in wt.items()}
    meta = comm.bcast(meta, root=root)
    if meta is None:
        return None
    out = {}
    for k, m in meta.items():
        if isinstance(m, tuple):
            a = wt[k] if RANK == root else np.empty(m[0], np.dtype(m[1]))
            comm.Bcast(a, root=root)
            out[k] = a
        else:
            out[k] = m
    return out


def assign_units(costs, reserved=()):
    """Longest-processing-time-first assignment; identical on all ranks.

    costs: relative run time of each work unit; returns {unit index: rank}.
    reserved ranks (the writers) get no units when there are more than 8 ranks.
    """
    load = np.zeros(NPROC)
    if NPROC > 8:
        load[list(reserved)] = np.inf
    owner = {}
    for uid in sorted(range(len(costs)), key=lambda u: (-costs[u], u)):
        r = int(np.argmin(load))
        owner[uid] = r
        load[r] += costs[uid]
    return owner
