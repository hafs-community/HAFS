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
#   site-packages also go on PYTHONPATH, which the MPI ranks inherit.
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
  _datool_site=$(python -c 'import site; print(":".join(site.getsitepackages()))')
  export PYTHONPATH=${PYTHONPATH:+${PYTHONPATH}:}${_datool_site}
  unset _datool_pp _datool_site
  module list 2>&1 | grep -E "python|ve/|intel|cray-mpich|netcdf|hdf5"
fi

export PYTHONPATH=${DATOOL_PY_DIR:?}${PYTHONPATH:+:${PYTHONPATH}}
