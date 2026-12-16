################################################################################
# Script Name: hafs_datool_py_env.sh.inc
# Abstract:
#   Python environment for hafs_datool_py (sorc/hafs_tools.fd/sorc/hafs_datool_py).
#   Sourced by exhafs_atm_vi.sh, exhafs_merge.sh and exhafs_atm_recenter.sh after
#   DATOOL_PY_DIR is set; prepends DATOOL_PY_DIR to PYTHONPATH.
#
#   WCOSS2: ve/hafs (loaded by hafs.wcoss2) has numpy, scipy and netCDF4 but no mpi4py,
#   which the datool_py MPI tools (vi_storm, vortexreplace, hafsvi_postproc, enmean_recenter)
#   need. Use the NCO ve/rrfs venv instead (DATOOL_PY_VE): it is built on the same
#   python/3.12.0, intel, cray-mpich and netcdf-D as ve/hafs and has mpi4py.
#   A python started by mpiexec (cray-pals) does not detect its venv: in module_test5 the
#   ve/rrfs python imported mpi4py serially but not under mpiexec. So the venv's
#   site-packages also go on PYTHONPATH, which the MPI ranks inherit. Its mpi4py loads
#   libmpi.so.12, so Cray MPICH's MPICH-ABI copy (lib-abi-mpich) goes first on LD_LIBRARY_PATH
#   and is named in MPI4PY_LIBMPI (with MPI4PY_MPIABI=mpich).
# History:
#   12/16/2026: created for the hafsv2p2p1d WCOSS2 port.
################################################################################

if [ "${machine:-}" = wcoss2 ] && [ -n "${DATOOL_PY_VE:=ve/rrfs/1.0}" ]; then
  type module > /dev/null 2>&1 || source ${MODULESHOME:-/usr/share/lmod/lmod}/init/sh
  _datool_pp=${PYTHONPATH:-}
  # Unloading ve/hafs also unloads the intel compiler it depends on, so reload the compiler
  # (versions from run.ver) before the venv; ve/rrfs reloads cray-mpich, hdf5-D, netcdf-D, ...
  module unload ve/hafs
  module load PrgEnv-intel/${PrgEnv_intel_ver:-8.5.0} intel/${intel_ver:-19.1.3.304}
  module load python/${python_ver:-3.12.0} ${DATOOL_PY_VE}
  # the ve modules unset PYTHONPATH
  export PYTHONPATH=${_datool_pp}
  # ve/rrfs's mpi4py (MPICH ABI build) loads libmpi.so.12. Without this the first one found is
  # Intel MPI's (from the intel module), which does not talk to cray-pals: every mpiexec rank
  # became an MPI singleton (module_test6). Cray MPICH's MPICH-ABI libmpi.so.12 is in lib-abi-mpich
  # (what the cray-mpich-abi module sets); put it first.
  _datool_abi=""
  for _d in ${CRAY_MPICH_DIR:-} ${CRAY_MPICH_PREFIX:-} /opt/cray/pe/mpich/${cray_mpich_ver:-8.1.19}/ofi/intel/19.0; do
    if [ -n "${_d}" ] && [ -e "${_d}/lib-abi-mpich/libmpi.so.12" ]; then _datool_abi=${_d}/lib-abi-mpich; break; fi
  done
  if [ -n "${_datool_abi}" ]; then
    export LD_LIBRARY_PATH=${_datool_abi}${LD_LIBRARY_PATH:+:${LD_LIBRARY_PATH}}
    # mpi4py >= 4.1 picks its libmpi itself before loading MPI.so: it dlopens "libmpi.so" (then
    # libmpi.so.12) along the search path, and lib-abi-mpich has no libmpi.so, so it found Intel
    # MPI's libmpi.so further down LD_LIBRARY_PATH and kept using it (module_test9: still
    # "rank 0 of 1"). Tell it the ABI and the library instead of letting it search.
    export MPI4PY_MPIABI=mpich
    export MPI4PY_LIBMPI=${_datool_abi}/libmpi.so.12
    echo "hafs_datool_py_env: mpi4py uses Cray MPICH ABI library ${MPI4PY_LIBMPI} (MPI4PY_MPIABI=mpich)"
  else
    echo "WARNING hafs_datool_py_env: no Cray MPICH lib-abi-mpich/libmpi.so.12 found (CRAY_MPICH_DIR=${CRAY_MPICH_DIR:-unset}); mpi4py may run every rank as a singleton"
  fi
  unset _d _datool_abi
  _datool_site=$(python -c 'import site; print(":".join(site.getsitepackages()))')
  export PYTHONPATH=${PYTHONPATH:+${PYTHONPATH}:}${_datool_site}
  unset _datool_pp _datool_site
  module list 2>&1 | grep -E "python|ve/|intel|cray-mpich|netcdf|hdf5"
fi

export PYTHONPATH=${DATOOL_PY_DIR:?}${PYTHONPATH:+:${PYTHONPATH}}
