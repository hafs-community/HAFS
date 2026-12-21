#!/bin/sh
################################################################################
# Script Name: exhafs_atm_vi.sh
# Authors: NECP/EMC Hurricane Project Team and UFS Hurricane Application Team
# Abstract:
#   This script runs the HAFS atmopsheric vortex initialization steps to
#   relocate and modify the storm vortex (if desired).
# History:
#   01/25/2022: Enable vortex initialization tasks in HAFS application workflow
#   02/06/2022: Use hafs_datool to prepare VI input and interpolate VI analysis
#               back to restart files
#   03/02/2022: Enable handling the regional moving nesting configuration
#   06/12/2023: Improvements for HAFSv1 operational implementation
#      10/2026: Expand to support vortex initialization for multiple storms
#      11/2026: Merge all storms' VI analyses into the restart files with one
#               call of the Python/MPI hafsvi_postproc after the storm loop
#      11/2026: Prepare the VI input of all storms with hafsvi_preproc
#               (one call per VI box, restart and resolution) before the loop
#      11/2026: Hybrid merge in Stage 4 (VI analysis in each storm's core, VI
#               increment storm_anl - vi_inp outside), so storms whose VI
#               domains overlap no longer erase each other's vortex
#      11/2026: Stage 4 uses the VI input the VI started from for every
#               domain, also the parent of a nested run (not _grid01)
#   11/04/2026: hafsvi_preproc and hafsvi_postproc from the Python hafs_datool
#               package (sorc/hafs_tools.fd/sorc/hafs_datool_py)
#   11/27/2026: The whole VI (storm selection, hafsvi_preproc, VI stages 1-3
#               and the restart merge) in one call of hafsvi from the Python
#               hafs_datool package v2.1 (netCDF VI files); no Fortran VI
#               executables and no hafs_datool.x (hafsvi_domaincheck) anymore
#   11/27/2026: hafsvi reads the TC-vitals archive (syndat_tcvitals.YYYY) and
#               does the VI of every storm in the domain (no multistorm sort
#               or launch tcvitals)
# Condition codes:
#   == 0 : success
#   != 0 : fatal error encounted
################################################################################
set -x -o pipefail
# Select the HAFS datool implementation.
source "${USHhafs:-${HOMEhafs}/ush}/hafs_datool_backend.sh.inc" || exit $?
if [ "${datool_backend}" = executable ]; then
  exec bash "${HOMEhafs}/scripts/exhafs_atm_vi_executable.sh" "$@"
fi
vi_force_cold_start=${vi_force_cold_start:-no}
vi_min_wind_for_init=${vi_min_wind_for_init:-9} # m/s
vi_warm_start_vmax_threshold=$(printf "%.0f" ${vi_warm_start_vmax_threshold:-20}) # m/s
vi_bogus_vmax_threshold=$(printf "%.0f" ${vi_bogus_vmax_threshold:-50}) # m/s
vi_storm_env=${vi_storm_env:-init} # init: from gfs/gdas init; pert: from the same source for the storm perturbation
vi_storm_modification=${vi_storm_modification:-yes}
vi_cloud=${vi_cloud:-0}
vi_pert_smth=${vi_pert_smth:-0}
vi_slp_adjust=${vi_slp_adjust:-0}
crfactor=${crfactor:-1.0}
vi_domain_size=${vi_domain_size:-45}
vi_multi_storm=${vi_multi_storm:-no}

FGAT_MODEL=${FGAT_MODEL:-gfs}
FGAT_HR=${FGAT_HR:-00}

if [ "${ENSDA}" = YES ]; then
  export nest_grids=${nest_grids_ens:-${nest_grids}}
  export RESTARTinp=${COMOLD}/${old_out_prefix}.RESTART_ens/mem${ENSID}
  export RESTARTmrg=${WORKhafs}/intercom/RESTART_analysis_merge_ens/mem${ENSID}
  export INTCOMinit=${WORKhafs}/intercom/atm_init_ens/mem${ENSID}
  export RESTARTinit=${WORKhafs}/intercom/RESTART_init_ens/mem${ENSID}
  export RESTARTout=${WORKhafs}/intercom/RESTART_vi_ens/mem${ENSID}
  export CDATE=${CDATE:-${YMDH}}
elif [ ${FGAT_MODEL} = gdas ]; then
  export RESTARTinp=${COMOLD}/${old_out_prefix}.RESTART
  export RESTARTmrg=${WORKhafs}/intercom/RESTART_merge_fgat${FGAT_HR}
  export INTCOMinit=${WORKhafs}/intercom/atm_init_fgat${FGAT_HR}
  export RESTARTinit=${WORKhafs}/intercom/RESTART_init_fgat${FGAT_HR}
  export RESTARTout=${WORKhafs}/intercom/RESTART_vi_fgat${FGAT_HR}
  export CDATE=$(${NDATE} $(awk "BEGIN {print ${FGAT_HR}-6}") ${YMDH})
else
  export RESTARTinp=${COMOLD}/${old_out_prefix}.RESTART
  export RESTARTmrg=${WORKhafs}/intercom/RESTART_merge
  export INTCOMinit=${WORKhafs}/intercom/atm_init
  export RESTARTinit=${WORKhafs}/intercom/RESTART_init
  export RESTARTout=${WORKhafs}/intercom/RESTART_vi
  export CDATE=${CDATE:-${YMDH}}
fi

CDATEprior=$(${NDATE} -6 $YMDH)
# Guess forecast hour: hours from the prior cycle to CDATE
if [ ${FGAT_HR} = 03 ]; then
  gesfhr=3
elif [ ${FGAT_HR} = 09 ]; then
  gesfhr=9
else
  gesfhr=6
fi

# Python hafs_datool package (sorc/hafs_tools.fd/sorc/hafs_datool_py)
# Python backend only: preserve the current WCOSS2 MPI environment.
source "${USHhafs}/hafs_datool_py_env.sh.inc" || exit $?
# hafsvi runs as one process in the job script (VI_APRUN empty) with VI_NPROC
# CPUs: hafsvi_preproc and the restart merge use VI_NPROC fork workers, and
# the VI of each storm (vi_storm) is an MPI program of VI_NTASKS ranks that
# hafsvi launches with VI_STORM_APRUN (default on Slurm: srun --overlap
# --cpu-bind=none --nodes=1 --ntasks=VI_NTASKS ..., chosen by hafsvi).
VI_APRUN=${VI_APRUN:-}
VI_NPROC=${VI_NPROC:-$(nproc)}
VI_NTASKS=${VI_NTASKS:-8}
if [ -z "${VI_STORM_APRUN:-}" ] && [ "${machine}" = wcoss2 ]; then
  VI_STORM_APRUN="mpiexec -n ${VI_NTASKS} --ppn ${VI_NTASKS} --cpu-bind none"
fi
VI_STORM_APRUN=${VI_STORM_APRUN:-}

# VI domain size (deg): 45, 25 or 15 (45auto/25auto: 45/25, hafsvi skips a
# storm whose centre is outside the parent domain)
vi_radius=${vi_domain_size%auto}
if [ "${vi_radius}" != 45 ] && [ "${vi_radius}" != 25 ] && [ "${vi_radius}" != 15 ]; then
  echo "FATAL ERROR: unsupported vi_domain_size: ${vi_domain_size}. Exiting ..."
  exit 1
fi

DATA=${DATA:-${WORKhafs}/atm_vi}
mkdir -p ${DATA}

cd $DATA

if [ ${vi_multi_storm} = yes ] && [ ${vi_storm_env} = pert ] && [ ! -s ${RESTARTinp}/${CDATE:0:8}.${CDATE:8:2}0000.fv_core.res.nc ]; then
  echo "INFO: vi_multi_storm = yes, vi_storm_env = pert, first guess from prior cycle for VI missing"
  echo "INFO: exiting after skipping vortex initialization ..."
  exit
fi

#===============================================================================
# TC-vitals: hafsvi reads the TC-vitals archive (syndat_tcvitals.YYYY) and does
# the VI of every storm at CDATE (time-interpolated for FGAT) whose centre is in
# the domain and whose vmax > vi_min_wind_for_init; the records 6 h earlier give
# int_mode. A time without records (e.g. FGAT03) is interpolated by hafsvi
# between the records before and after (00Z and 06Z), or extrapolated from the
# two before (18Z and 00Z) when there is no later record.
SYNDAT=${SYNDAThafs:-/scratch3/HFIP/hwrfv3/noscrub/input/SYNDAT-PLUS}
vi_tcvitals=${vi_tcvitals:-${SYNDAT}/syndat_tcvitals.${CDATE:0:4}}
# Across a new year (CDATE - 6 h in the prior year), joining the two years'
# files would also give int_mode its prior record; not needed for the VI:
#CDATEm6=$(${NDATE} -6 ${CDATE})
#if [ ${CDATEm6:0:4} != ${CDATE:0:4} ] && [ -s ${SYNDAT}/syndat_tcvitals.${CDATEm6:0:4} ]; then
#  cat ${SYNDAT}/syndat_tcvitals.${CDATEm6:0:4} ${vi_tcvitals} > ${DATA}/tcvitals.vi
#  vi_tcvitals=${DATA}/tcvitals.vi
#fi

# No TC-vitals: no storm for the VI; RESTARTout is the copy
#if [ ! -s ${vi_tcvitals} ]; then
#  echo "WARNING: TC-vitals file ${vi_tcvitals} not found: no storm for the VI."
#  echo "INFO: copied the restart files from ${RESTARTdst} to ${RESTARTout}; skipping the VI."
#  exit 0
#fi

#===============================================================================
# Restart files the VI updates: copied to RESTARTout, which hafsvi updates in
# place. No storm for VI: RESTARTout is the copy.
if [ ${vi_storm_env} = init ] && [ -d ${RESTARTinit} ]; then
  RESTARTdst=${RESTARTinit}
elif [ -d ${RESTARTmrg} ]; then
  RESTARTdst=${RESTARTmrg}
else
  RESTARTdst=${RESTARTinp}
fi
mkdir -p ${RESTARTout}
rm -f ${RESTARTout}/storm_txt
rm -f cmdfile
for file in $(/bin/ls -1 ${RESTARTdst}/${CDATE:0:8}.${CDATE:8:2}0000* \
                         ${RESTARTdst}/atmos_static*.nc \
                         ${RESTARTdst}/grid_*spec*.nc \
                         ${RESTARTdst}/oro_data*.nc) ; do
  fname=$(basename ${file})
  echo ${NCP} -rp ${RESTARTdst}/${fname} ${RESTARTout}/${fname} >> cmdfile
done
chmod +x cmdfile
if [ $USE_CFP = "YES" ] ; then
  ncmd=$(cat ./cmdfile | wc -l)
  ncmd_max=$((ncmd < TOTAL_TASKS ? ncmd : TOTAL_TASKS))
  $APRUNCFP -n $ncmd_max cfp ./cmdfile
else
  ${APRUNC} ${MPISERIAL} -m cmdfile
fi
export err=$?; err_chk
# Flush the copy before the in-place update: unflushed copy data made the
# update's netCDF writes about 10x slower in testing
sync

#===============================================================================
# Warm start from the prior cycle's forecast, and the tracker files
vi_extra_args=""
if [[ ${vi_force_cold_start,,} != "yes" ]] && [ -s ${RESTARTinp}/${CDATE:0:8}.${CDATE:8:2}0000.fv_core.res.nc ]; then
  vi_extra_args="--guess_dir ${RESTARTinp}"
  atcf_guess=${COMOLD}/${old_out_prefix}.${RUN}.trak.atcfunix.all
  if [ -s ${atcf_guess} ]; then
    vi_extra_args="${vi_extra_args} --atcf_guess ${atcf_guess}"
  fi
fi
# Tracker of this cycle's init (the vortex of RESTARTinit)
atcf_init=${INTCOMinit}/${STORMID,,}.${CDATE}.${RUN}.trak.atcfunix.all
if [ ${vi_storm_env} = init ] && [ -s ${atcf_init} ]; then
  vi_extra_args="${vi_extra_args} --atcf_init ${atcf_init}"
fi

#===============================================================================
# GFS/GDAS background for the VI domain parts outside the restart domain
# Background files (atm and sfc), chosen as in exhafs_atm_ic.sh
if [ -z "${vi_preproc_background:-}" ]; then
  PDYp=${CDATEprior:0:8}
  cycp=${CDATEprior:8:2}
  if [ "${GFSVER}" = "PROD2021" ]; then
    if [ "${ENSDA}" = YES ]; then
      bgdir=${COMINgdas}/enkfgdas.${PDYp}/${cycp}/atmos/mem${ENSID}
      vi_preproc_background="${bgdir}/gdas.t${cycp}z.atmf006.nc ${bgdir}/gdas.t${cycp}z.sfcf006.nc"
    elif [ ${FGAT_MODEL} = gdas ]; then
      bgdir=${COMINgdas}/gdas.${PDYp}/${cycp}/atmos
      vi_preproc_background="${bgdir}/gdas.t${cycp}z.atmf0${FGAT_HR}.nc ${bgdir}/gdas.t${cycp}z.sfcf0${FGAT_HR}.nc"
    else
      bgdir=${COMINgfs}/gfs.${CDATE:0:8}/${CDATE:8:2}/atmos
      vi_preproc_background="${bgdir}/gfs.t${CDATE:8:2}z.atmanl.nc ${bgdir}/gfs.t${CDATE:8:2}z.sfcanl.nc"
    fi
  else
    if [ "${ENSDA}" = YES ]; then
      bgdir=${COMINgdas}/enkfgdas.${PDYp}/${cycp}/mem${ENSID}/model/atmos/history
      vi_preproc_background="${bgdir}/enkfgdas.t${cycp}z.atm.f006.nc ${bgdir}/enkfgdas.t${cycp}z.sfc.f006.nc"
    elif [ ${FGAT_MODEL} = gdas ]; then
      bgdir=${COMINgdas}/gdas.${PDYp}/${cycp}/model/atmos/history
      vi_preproc_background="${bgdir}/gdas.t${cycp}z.atm.f0${FGAT_HR}.nc ${bgdir}/gdas.t${cycp}z.sfc.f0${FGAT_HR}.nc"
    else
      bgdir=${COMINgfs}/gfs.${CDATE:0:8}/${CDATE:8:2}/analysis/atmos
      vi_preproc_background="${bgdir}/gfs.t${CDATE:8:2}z.analysis.atm.a006.nc ${bgdir}/gfs.t${CDATE:8:2}z.analysis.sfc.a006.nc"
    fi
  fi
fi
vi_bg_args="--bg_files ${vi_preproc_background}"
for file in ${vi_preproc_background}; do
  if [ ! -s ${file} ]; then
    echo "WARNING: VI background ${file} not found: VI domain parts outside the restart get missing values."
    vi_bg_args=""
  fi
done

#===============================================================================
# The VI of all storms: hafsvi (storm selection, hafsvi_preproc, VI stages 1-3,
# and the hybrid merge of the VI analyses into RESTARTout)
set --
if [ -n "${VI_STORM_APRUN}" ]; then
  set -- --vi_aprun "${VI_STORM_APRUN}"
fi
# OMP_NUM_THREADS=1: the parallelism is hafsvi's worker processes
OMP_NUM_THREADS=1 ${VI_APRUN} ${DATOOL_PY} hafsvi \
    --in_dir ${RESTARTout} --in_date ${CDATE} --gesfhr ${gesfhr} \
    --tc_vitals ${vi_tcvitals} ${vi_bg_args} \
    --vi_threshold ${vi_min_wind_for_init} --vi_radius ${vi_radius} --vi_cloud ${vi_cloud} \
    --vi_force_cold_start ${vi_force_cold_start,,} \
    --vi_storm_modification ${vi_storm_modification,,} \
    --vi_warm_start_vmax_threshold ${vi_warm_start_vmax_threshold} \
    --vi_bogus_vmax_threshold ${vi_bogus_vmax_threshold} \
    --vi_pert_smth ${vi_pert_smth} --vi_slp_adjust ${vi_slp_adjust} --crfactor ${crfactor} \
    --fix_dir ${FIXhafs}/fix_vi --nproc ${VI_NPROC} --vi_ntasks ${VI_NTASKS} "$@" \
    ${vi_extra_args} --work_dir ${DATA}/hafsvi 2>&1 | tee ./hafsvi.log
export err=$?; err_chk

#===============================================================================

date
