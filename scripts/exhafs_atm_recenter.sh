#!/bin/sh
################################################################################
# Script Name: exhafs_atm_recenter.sh
# Abstract:
#   Depending on ldo_enscalc_option:
#     1: enkf_mean, the ensemble mean of the prior-cycle forecast members
#        (RESTARTens_anl/ensmean)
#     2: enkf_recenter, the EnKF analysis members (RESTARTens_anl/memNNN) recentered
#        around the deterministic analysis (RESTART_analysis on the ensemble grid),
#        plus the mean of the recentered members (RESTARTens_anl/anlmean)
#   with the Python hafs_datool enmean_recenter (the RRFS/HAFS ens_mean_recenter),
#   which reads and writes the restart folders directly.
# History:
#   11/27/2026: Python hafs_datool remap, enmean_recenter and ua_update_u; the
#               members are the EnKF analyses (completed from their backgrounds);
#               no fv3sar_tile1_*/rec_* work files and no namelist
################################################################################
set -xe -o pipefail

# Select the HAFS datool implementation.
source "${USHhafs:-${HOMEhafs}/ush}/hafs_datool_backend.sh.inc" || exit $?
if [ "${datool_backend}" = executable ]; then
  exec bash "${HOMEhafs}/scripts/exhafs_atm_recenter_executable.sh" "$@"
fi

if [ ${ENSDA} = YES ]; then
  export CASE=${CASE_ENS:-C768}
else
  export CASE=${CASE:-C768}
fi

export ldo_enscalc_option=${ldo_enscalc_option:-1}
export nens=${ENS_SIZE:-40}
CDATE=${CDATE:-${YMDH}}

export RESTARTens_inp=${COMOLD}/${old_out_prefix}.RESTART_ens
export RESTARTens_anl=${WORKhafs}/intercom/RESTART_analysis_ens
export GRID_RATIO_ENS=${GRID_RATIO_ENS:-1}
# PYTHONPATH (and on WCOSS2 the python venv with mpi4py) for hafs_datool_py
source ${USHhafs}/hafs_datool_py_env.sh.inc
mkdir -p ${RESTARTens_anl}

if [ ! -d ${RESTARTens_inp} ]; then
  echo "WARNING: No previous cycle ensemble"
  echo "WARNING: Do nothing, Exiting"
  exit
fi

DATA=${DATA:-${WORKhafs}/enkf_mean}
mkdir -p ${DATA}
cd ${DATA}

# Variables of the mean / recenter. Number concentrations: Thompson MP only.
# The recenter leaves u, v (recomputed from ua, va below), phis (terrain of the
# ensemble grid) and sgs_tke as in the background restarts.
nc_vars="ice_nc rain_nc"
if [ ${imp_physics:-11} = 11 ]; then
  nc_vars=""
fi
dyn_vars="W DZ T delp ua va"
trc_vars="sphum liq_wat ice_wat rainwat snowwat graupel ${nc_vars} o3mr"
sfc_vars="t2m q2m f10m tsfc tsfcl emis_ice emis_lnd"
# Restart files of a member that enmean_recenter does not write
static_files="${PDY}.${cyc}0000.coupler.res ${PDY}.${cyc}0000.fv_core.res.nc
              ${PDY}.${cyc}0000.fv_srf_wnd.res.tile1.nc grid_spec.nc oro_data.nc atmos_static.nc"

run_cmdfile() {  # cmdfile: run its commands in parallel (CFP or mpiserial)
  local cmdfile=$1 ncmd ncmd_max
  chmod +x ${cmdfile}
  ncmd=$(wc -l < ${cmdfile})
  ncmd_max=$((ncmd < TOTAL_TASKS ? ncmd : TOTAL_TASKS))
  echo "Running ${cmdfile}: ncmd=${ncmd}, ncmd_max=${ncmd_max}"
  if [ "${USE_CFP:-NO}" = "YES" ]; then
    ${APRUNCFP} -n ${ncmd_max} cfp ${cmdfile} && export err=0 || export err=$?
  else
    ${APRUNC} ${MPISERIAL} -m ${cmdfile} && export err=0 || export err=$?
  fi
  err_chk
}

if [ ${ldo_enscalc_option} -eq 1 ]; then # enkf_mean
  #-----------------------------------------------------------------------------
  # Ensemble mean of the prior-cycle forecast members, read from COM directly
  mean_dir=${RESTARTens_anl}/ensmean
  ${APRUNC} ${DATOOL_PY} enmean_recenter --in_date ${CDATE} --ens_size ${nens} \
      --in_dir ${RESTARTens_inp} --in_file fv_core.res fv_tracer.res sfc_data \
      --vars u v ${dyn_vars} phis ${trc_vars} sgs_tke ${sfc_vars} \
      --mean_dir ${mean_dir} 2>&1 | tee ./enmean_recenter.log && export err=0 || export err=$?
  err_chk
  for f in ${static_files}; do
    ${NCP} ${RESTARTens_inp}/mem001/${f} ${mean_dir}/
  done

elif [ ${ldo_enscalc_option} -eq 2 ]; then # enkf_recenter
  #-----------------------------------------------------------------------------
  # Control (the deterministic analysis) on the ensemble grid, in ./control:
  # GRID_RATIO_ENS=1 the analysis files; otherwise mem001's files with the
  # analysis remapped into them (remap updates them in place)
  anl_dir=${WORKhafs}/intercom/RESTART_analysis
  ctl_dir=${DATA}/control
  rm -rf ${ctl_dir}
  mkdir -p ${ctl_dir}
  ${NLN} ${RESTARTens_inp}/mem001/grid_spec.nc ${ctl_dir}/grid_spec.nc
  for name in fv_core.res.tile1 fv_tracer.res.tile1; do
    in_file=${anl_dir}/${PDY}.${cyc}0000.${name}.nc
    ens_file=${RESTARTens_inp}/mem001/${PDY}.${cyc}0000.${name}.nc
    if [ ! -s ${anl_dir}/grid_spec.nc ] || [ ! -s ${in_file} ] || [ ! -s ${ens_file} ]; then
      echo "FATAL ERROR: Missing ${anl_dir}/grid_spec.nc, ${in_file} or ${ens_file}"
      exit 1
    fi
    if [ ${GRID_RATIO_ENS} -eq 1 ]; then
      ${NCP} ${in_file} ${ctl_dir}/
    else
      ${NCP} ${ens_file} ${ctl_dir}/
    fi
  done
  if [ ${GRID_RATIO_ENS} -ne 1 ]; then
    ${APRUNC} ${DATOOL_PY} remap --in_dir ${anl_dir} --in_tile 1 --in_date ${CDATE} \
        --in_file fv_core.res fv_tracer.res --out_dir ${ctl_dir} --out_tile 1
  fi

  #-----------------------------------------------------------------------------
  # Recenter the EnKF analysis members (RESTARTens_anl/memNNN, from enkf_update)
  # around the control, in place, and write the mean of the recentered members
# (the control, except where values were clipped at 0) to anlmean. The JEDI
  # EnKF writes only the analysis variables: the outputs are copies of the
  # members' backgrounds (--bg_dir) with the recentered variables written in.
  ${APRUNC} ${DATOOL_PY} enmean_recenter --in_date ${CDATE} --ens_size ${nens} \
      --in_dir ${RESTARTens_anl} --bg_dir ${RESTARTens_inp} --in_file fv_core.res fv_tracer.res \
      --vars ${dyn_vars} ${trc_vars} --control_dir ${ctl_dir} --out_dir ${RESTARTens_anl} \
      --mean_dir ${RESTARTens_anl}/anlmean 2>&1 | tee ./enmean_recenter.log && export err=0 || export err=$?
  err_chk

  #-----------------------------------------------------------------------------
  # The other restart files of each member and of anlmean
  if [[ ${ANALYSIS_MODEL} = "JEDI" ]]; then
    mean_src=${RESTARTens_inp}/mem001   # fv_srf_wnd from the background
  else
    mean_src=${RESTARTens_anl}/ensmean
  fi
  rm -f cmdfile_copy
  for f in ${static_files}; do
    echo "${NCP} ${mean_src}/${f} ${RESTARTens_anl}/anlmean/" >> cmdfile_copy
    for memstr in $(seq -f 'mem%03g' 1 ${nens}); do
      echo "${NCP} ${RESTARTens_inp}/${memstr}/${f} ${RESTARTens_anl}/${memstr}/" >> cmdfile_copy
    done
  done
  run_cmdfile cmdfile_copy

  #-----------------------------------------------------------------------------
  # JEDI analysis winds are ua, va: u, v from the recentered ua, va, in place
  # (Python ua_update_u, one task per member)
  if [ "${ANALYSIS_MODEL}" = "JEDI" ]; then
    export OMP_NUM_THREADS=1 HDF5_USE_FILE_LOCKING=FALSE
    rm -f cmdfile_ua_update_u
    for memstr in $(seq -f 'mem%03g' 1 ${nens}); do
      echo "${DATOOL_PY} ua_update_u --in_grid ${RESTARTens_anl}/${memstr}/grid_spec.nc --in_file ${RESTARTens_anl}/${memstr}/${PDY}.${cyc}0000.fv_core.res.tile1.nc > ./log_ua_update_u_${memstr} 2>&1" >> cmdfile_ua_update_u
    done
    run_cmdfile cmdfile_ua_update_u
  fi

else
  echo "FATAL ERROR: wrong ldo_enscalc_option: ${ldo_enscalc_option}"
  exit 1
fi
