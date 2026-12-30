#!/bin/sh
# exhafs_recenter: Depend upon the value of ldo_enscalc_option, this script can
# perform the EnKF mean, and recenter functions by running the RRFS's recenter/mean code
# ldo_enscalc_option=1: enkf_mean, calculate the ensemble mean
# ldo_enscalc_option=2: enkf_recenter, recenter the ensemble memmber analysis around the deterministic EnVar analysis

set -xe
set -o pipefail

if [ ${ENSDA} = YES ]; then
  export NHRS=${NHRS_ENS:-126}
  export NBDYHRS=${NBDYHRS_ENS:-3}
  export NOUTHRS=${NOUTHRS_ENS:-3}
  export CASE=${CASE_ENS:-C768}
  export CRES=$(echo $CASE | cut -c 2-)
  export gtype=${gtype_ens:-regional}
  export LEVS=${LEVS_ENS:-65}
else
  export NHRS=${NHRS:-126}
  export NBDYHRS=${NBDYHRS:-3}
  export NOUTHRS=${NOUTHRS:-3}
  export CASE=${CASE:-C768}
  export CRES=$(echo $CASE | cut -c 2-)
  export gtype=${gtype:-regional}
  export LEVS=${LEVS:-65}
fi

if [ $GFSVER = PROD2021 ]; then
  export atmos="atmos/"
elif [ $GFSVER = PROD2019 ]; then
  export atmos=""
else
  export atmos="atmos/"
fi

export RUN_ENVAR=${RUN_ENVAR:-NO}
export ldo_enscalc_option=${ldo_enscalc_option:-1}
export nens=${ENS_SIZE:-40}
export PARMgsi=${PARMgsi:-${PARMhafs}/analysis/gsi}

CDATE=${CDATE:-${YMDH}}
yr=$(echo $CDATE | cut -c1-4)
mn=$(echo $CDATE | cut -c5-6)
dy=$(echo $CDATE | cut -c7-8)
CDATEprior=$(${NDATE} -6 $CDATE)
ymdprior=$(echo ${CDATEprior} | cut -c1-8)
hhprior=$(echo ${CDATEprior} | cut -c9-10)

export RESTARTens_inp=${COMOLD}/${old_out_prefix}.RESTART_ens
export RESTARTens_anl=${WORKhafs}/intercom/RESTART_analysis_ens
export RESTARTens_src=${RESTARTens_inp}
if [ "${ldo_enscalc_option}" -eq 2 ]; then
  export RESTARTens_src=${RESTARTens_anl}
fi
export DIAGens_anl=${COMhafs}
export GRID_RATIO_ENS=${GRID_RATIO_ENS:-1}
DATOOL=${DATOOL:-${EXEChafs}/hafs_tools_datool.x}
NCKS=${NCKS:-ncks}
mkdir -p ${RESTARTens_anl}
mkdir -p ${DIAGens_anl}

if [ ! -d ${RESTARTens_inp} ]; then
  echo "WARNING: No previous cycle ensemble"
  echo "WARNING: Do nothing, Exiting"
  exit
fi

DATA=${DATA:-${WORKhafs}/enkf_mean}
mkdir -p ${DATA}
cd ${DATA}

if [ $ldo_enscalc_option -eq 1 ]; then # enkf_mean
  MEAN='.true.'
  RECENTER='.false.'
  # prepare ensemble mean files
  memstr="mem001"
  ${NCKS} -4 -L 0 -O ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.fv_core.res.tile1.nc fv3sar_tile1_dynvar
  ${NCKS} -4 -L 0 -O ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.fv_tracer.res.tile1.nc fv3sar_tile1_tracer
  ${NCKS} -4 -L 0 -O ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.sfc_data.nc fv3sar_tile1_sfcvar
  ${NCP} ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.coupler.res coupler.res
  ${NLN} ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.fv_core.res.nc fv_core.res.nc
  ${NLN} ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.fv_srf_wnd.res.tile1.nc fv_srf_wnd.res.tile1.nc
  for memstr in $(seq -f 'mem%03g' 1 $nens); do
    ${NLN} ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.fv_core.res.tile1.nc fv3sar_tile1_${memstr}_dynvar
    ${NLN} ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.fv_tracer.res.tile1.nc fv3sar_tile1_${memstr}_tracer
    ${NLN} ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.sfc_data.nc fv3sar_tile1_${memstr}_sfcvar
  done
else # enkf_recenter
  MEAN='.false.'
  RECENTER='.true.'
  memstr="mem001"
  ${NCKS} -4 -L 0 -O ${RESTARTens_src}/${memstr}/${PDY}.${cyc}0000.fv_core.res.tile1.nc control_dynvar
  ${NCKS} -4 -L 0 -O ${RESTARTens_src}/${memstr}/${PDY}.${cyc}0000.fv_tracer.res.tile1.nc control_tracer
  ${NLN} control_tracer control_fv_tracer.res.tile1.nc
  ${NLN} control_dynvar control_fv_core.res.tile1.nc
  MERGE_CMD="${APRUNS} ${DATOOL} remap"
  for var in fv_core.res.tile1 fv_tracer.res.tile1; do
    in_grid=${WORKhafs}/intercom/RESTART_analysis/grid_spec.nc
    out_grid=${RESTARTens_inp}/${memstr}/grid_spec.nc
    in_file=${WORKhafs}/intercom/RESTART_analysis/${PDY}.${cyc}0000.${var}.nc
    out_file=./control_${var}.nc
    if [ ! -s ${in_grid} ] || [ ! -s ${in_file} ] || \
       [ ! -s ${out_grid} ] || [ ! -s ${out_file} ]; then
      echo "FATAL ERROR: Missing in/out_grid or in/out_file"
      exit 1
    fi
    if [ ${GRID_RATIO_ENS} -eq 1 ]; then
      ${NCP} $in_file $out_file
    else
      ${MERGE_CMD} \
        --in_grid=${in_grid} \
        --out_grid=${out_grid} \
        --in_file=${in_file} \
        --out_file=${out_file} 2>&1 | tee "log_remap_${var}"
      grep -Fq '=== finished remap' "log_remap_${var}"
    fi
  done

  # ----------------------------------------------------------------------
  # Prepare ensemble member files for recenter in parallel
  # ----------------------------------------------------------------------
  ENBATCH_FILE="./enkf_recenter_prep_cmdfile"
  rm -f "${ENBATCH_FILE}"
  for memstr in $(seq -f 'mem%03g' 1 "${nens}"); do
    # Read-only inputs. Only the rec_* outputs need writable, uncompressed copies.
    src=${RESTARTens_src}/${memstr}/${PDY}.${cyc}0000
    bg=${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000
    for field in fv_core.res.tile1.nc fv_tracer.res.tile1.nc; do
      if [[ ! -s ${src}.${field} || ${src}.${field} -ef ${bg}.${field} ]]; then
        echo "ERROR: Missing analysis or linked forecast: ${src}.${field}" >&2
        exit 1
      fi
    done
    test -s "${bg}.sfc_data.nc"
    ${NLN} ${src}.fv_core.res.tile1.nc fv3sar_tile1_${memstr}_dynvar
    ${NLN} ${src}.fv_tracer.res.tile1.nc fv3sar_tile1_${memstr}_tracer
    ${NLN} ${bg}.sfc_data.nc fv3sar_tile1_${memstr}_sfcvar
    echo "${NCKS} -4 -L 0 -O ${src}.fv_core.res.tile1.nc rec_fv3sar_tile1_${memstr}_dynvar && \
          ${NCKS} -4 -L 0 -O ${src}.fv_tracer.res.tile1.nc rec_fv3sar_tile1_${memstr}_tracer" >> "${ENBATCH_FILE}"
  done
  chmod +x "${ENBATCH_FILE}"
  ncmd=$(wc -l < "${ENBATCH_FILE}")
  ncmd_max=$(( ncmd < TOTAL_TASKS ? ncmd : TOTAL_TASKS ))

  echo "Running recenter preparation copy commands: ncmd=${ncmd}, ncmd_max=${ncmd_max}"

  if [ "${ncmd}" -gt 0 ]; then
    if [ "${USE_CFP:-YES}" = "YES" ]; then
      ${APRUNCFP} -n "${ncmd_max}" cfp "${ENBATCH_FILE}"
    else
      ${APRUNC} ${MPISERIAL} -m "${ENBATCH_FILE}"
    fi
    CFP_STATUS=$?
    if [ ${CFP_STATUS} -ne 0 ]; then
      echo "ERROR: recenter preparation copy phase failed with status ${CFP_STATUS}"
      exit ${CFP_STATUS}
    fi
  fi
fi

${NCP}  ${PARMgsi}/hafs_mean_recenter.nml.tmp ./
sed -e "s/_ENS_SIZE_/${nens:-40}/g" \
    -e "s/_L_WRITE_MEAN_/${MEAN:-.false.}/g" \
    -e "s/_L_RECENTER_/${RECENTER:-.false.}/g" \
    hafs_mean_recenter.nml.tmp > hafs_mean_recenter.nml
if [ "${ldo_enscalc_option}" -eq 2 ]; then
  # No land/surface analysis. Disable file 3 only for the recenter pass.
  sed -i 's/numvar(3)[[:space:]]*=.*/numvar(3)=0/' hafs_mean_recenter.nml
fi

RECENTEREXEC=${RECENTEREXEC:-$HOMEhafs/exec/hafs_tools_enmean_recenter.x}
${APRUNC} ${RECENTEREXEC} < hafs_mean_recenter.nml 2>&1 | tee stdout
export err=$?; err_chk
grep -Fq 'RRFS ENS MEAN and RECENTER SUCCESS' stdout

if  [ $ldo_enscalc_option -eq 1 ]; then # enkf_mean
  memstr="ensmean"
  mkdir -p ${RESTARTens_anl}/${memstr}
  ${NCP} fv3sar_tile1_dynvar ${RESTARTens_anl}/${memstr}/${PDY}.${cyc}0000.fv_core.res.tile1.nc
  ${NCP} fv3sar_tile1_tracer ${RESTARTens_anl}/${memstr}/${PDY}.${cyc}0000.fv_tracer.res.tile1.nc
  ${NCP} fv3sar_tile1_sfcvar ${RESTARTens_anl}/${memstr}/${PDY}.${cyc}0000.sfc_data.nc
  ${NCP} ${RESTARTens_inp}/mem001/${PDY}.${cyc}0000.coupler.res ${RESTARTens_anl}/${memstr}/
  ${NCP} ${RESTARTens_inp}/mem001/${PDY}.${cyc}0000.fv_core.res.nc ${RESTARTens_anl}/${memstr}/
  ${NCP} ${RESTARTens_inp}/mem001/${PDY}.${cyc}0000.fv_srf_wnd.res.tile1.nc ${RESTARTens_anl}/${memstr}/
  #${NCP} ${RESTARTens_inp}/mem001/${PDY}.${cyc}0000.phy_data.nc ${RESTARTens_anl}/${memstr}/
  ${NCP} ${RESTARTens_inp}/mem001/grid_spec.nc ${RESTARTens_anl}/${memstr}/
  ${NCP} ${RESTARTens_inp}/mem001/oro_data.nc ${RESTARTens_anl}/${memstr}/
  ${NCP} ${RESTARTens_inp}/mem001/atmos_static.nc ${RESTARTens_anl}/${memstr}/
elif [ $ldo_enscalc_option -eq 2 ]; then # enkf_recenter
  # ----------------------------------------------------------------------
  # JEDI-specific update on staged members before the final mean and delivery
  if [ "${ANALYSIS_MODEL}" = "JEDI" ]; then
    DATOOL=${DATOOL:-${EXEChafs}/hafs_tools_datool.x}
    NCKS=${NCKS:-ncks}
    cmdfile="./cmdfile_datool_ua_update_u"
    rm -f "${cmdfile}"
    touch "${cmdfile}"
    # Optional but usually safer for many independent NetCDF tools
    export OMP_NUM_THREADS=${OMP_NUM_THREADS:-1}
    export MKL_NUM_THREADS=${MKL_NUM_THREADS:-1}
    export OPENBLAS_NUM_THREADS=${OPENBLAS_NUM_THREADS:-1}
    export HDF5_USE_FILE_LOCKING=${HDF5_USE_FILE_LOCKING:-FALSE}
    for memstr in $(seq -f 'mem%03g' 1 "${nens}"); do
      IN_FILE="${DATA}/rec_fv3sar_tile1_${memstr}_dynvar"
      IN_GRID="${RESTARTens_inp}/${memstr}/grid_spec.nc"
      OUT_FILE="${IN_FILE}"
      TRACER_IN="${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.fv_tracer.res.tile1.nc"
      TRACER_OUT="${DATA}/rec_fv3sar_tile1_${memstr}_tracer"
      LOG_DATOOL="./log_datool_${memstr}"
      LOG_NCKS="./log_sgs_tke_${memstr}"
      rm -f ".wind_${memstr}.done"
      # ua_update_u runs serially within each CFP/mpiserial worker.
      echo "${DATOOL} ua_update_u --in_grid=${IN_GRID} --in_file=${IN_FILE} --out_file=${OUT_FILE} > ${LOG_DATOOL} 2>&1 && \
            grep -Fq '=== finished ua_update_u' ${LOG_DATOOL} && \
            ${NCKS} -A -C -v sgs_tke ${TRACER_IN} ${TRACER_OUT} > ${LOG_NCKS} 2>&1 && touch .wind_${memstr}.done" >> "${cmdfile}"
    done
    chmod +x "${cmdfile}"
    ncmd=$(wc -l < "${cmdfile}")
    ncmd_max=$((ncmd < TOTAL_TASKS ? ncmd : TOTAL_TASKS))
    if [ "${USE_CFP:-YES}" = "YES" ]; then
      ${APRUNCFP} -n ${ncmd_max} cfp "${cmdfile}"
    else
      ${APRUNC} ${MPISERIAL} -m "${cmdfile}"
    fi
    export err=$?; err_chk
    for memstr in $(seq -f 'mem%03g' 1 "${nens}"); do
      test -f ".wind_${memstr}.done" || { echo "ERROR: JEDI wind/SGS update failed for ${memstr}" >&2; exit 1; }
    done
  fi

  # The executable computes its mean before recentering and clipping.
  # Average the finished members, including unchanged background surfaces.
  for memstr in $(seq -f 'mem%03g' 1 "${nens}"); do
    ln -sf rec_fv3sar_tile1_${memstr}_dynvar fv3sar_tile1_${memstr}_dynvar
    ln -sf rec_fv3sar_tile1_${memstr}_tracer fv3sar_tile1_${memstr}_tracer
  done
  ${NCKS} -4 -L 0 -O rec_fv3sar_tile1_mem001_dynvar fv3sar_tile1_dynvar
  ${NCKS} -4 -L 0 -O rec_fv3sar_tile1_mem001_tracer fv3sar_tile1_tracer
  ${NCKS} -4 -L 0 -O fv3sar_tile1_mem001_sfcvar fv3sar_tile1_sfcvar
  mv -f hafs_mean_recenter.nml hafs_recenter.nml
  sed -e "s/_ENS_SIZE_/${nens}/g" \
      -e "s/_L_WRITE_MEAN_/.true./g" \
      -e "s/_L_RECENTER_/.false./g" \
      hafs_mean_recenter.nml.tmp > hafs_mean_recenter.nml
  ${APRUNC} ${RECENTEREXEC} < hafs_mean_recenter.nml 2>&1 | tee stdout_anlmean
  export err=$?; err_chk
  grep -Fq 'RRFS ENS MEAN and RECENTER SUCCESS' stdout_anlmean

  mkdir -p ${RESTARTens_anl}/anlmean
  ${NCP} fv3sar_tile1_dynvar ${RESTARTens_anl}/anlmean/${PDY}.${cyc}0000.fv_core.res.tile1.nc
  ${NCP} fv3sar_tile1_tracer ${RESTARTens_anl}/anlmean/${PDY}.${cyc}0000.fv_tracer.res.tile1.nc
  ${NCP} fv3sar_tile1_sfcvar ${RESTARTens_anl}/anlmean/${PDY}.${cyc}0000.sfc_data.nc
  #${NCP} ${COMhafs}/RESTART_analysis/{*grid_spec.nc,*sfc_data.nc,*coupler.res,gfs_ctrl.nc,fv_core.res.nc,*bndy*} ${RESTARTens_anl}/anlmean/
  if [[ ${ANALYSIS_MODEL} = "JEDI" ]]; then #Use old data to fill. But fv_srf_wnd can be questionable, and it might not not necessary
    ${NCP} ${RESTARTens_inp}/mem001/${PDY}.${cyc}0000.coupler.res ${RESTARTens_anl}/anlmean/
    ${NCP} ${RESTARTens_inp}/mem001/${PDY}.${cyc}0000.fv_core.res.nc ${RESTARTens_anl}/anlmean/
    ${NCP} ${RESTARTens_inp}/mem001/${PDY}.${cyc}0000.fv_srf_wnd.res.tile1.nc ${RESTARTens_anl}/anlmean/
    ${NCP} ${RESTARTens_inp}/mem001/grid_spec.nc ${RESTARTens_anl}/anlmean/
    ${NCP} ${RESTARTens_inp}/mem001/oro_data.nc ${RESTARTens_anl}/anlmean/
    ${NCP} ${RESTARTens_inp}/mem001/atmos_static.nc ${RESTARTens_anl}/anlmean/
  else
    ${NCP} ${RESTARTens_anl}/ensmean/${PDY}.${cyc}0000.coupler.res ${RESTARTens_anl}/anlmean/
    ${NCP} ${RESTARTens_anl}/ensmean/${PDY}.${cyc}0000.fv_core.res.nc ${RESTARTens_anl}/anlmean/
    ${NCP} ${RESTARTens_anl}/ensmean/${PDY}.${cyc}0000.fv_srf_wnd.res.tile1.nc ${RESTARTens_anl}/anlmean/
    ${NCP} ${RESTARTens_anl}/ensmean/grid_spec.nc ${RESTARTens_anl}/anlmean/
    ${NCP} ${RESTARTens_anl}/ensmean/oro_data.nc ${RESTARTens_anl}/anlmean/
    ${NCP} ${RESTARTens_anl}/ensmean/atmos_static.nc ${RESTARTens_anl}/anlmean/
  fi

# ----------------------------------------------------------------------
# Copy recentered ensemble analysis files in parallel with CFP/mpiserial
# ----------------------------------------------------------------------
  ENBATCH_FILE="./enkf_recenter_copy_cmdfile"
  rm -f "${ENBATCH_FILE}"
  for memstr in $(seq -f 'mem%03g' 1 "${nens}"); do
    mkdir -p "${RESTARTens_anl}/${memstr}"
    echo "${NCP} rec_fv3sar_tile1_${memstr}_dynvar ${RESTARTens_anl}/${memstr}/${PDY}.${cyc}0000.fv_core.res.tile1.nc" >> "${ENBATCH_FILE}"
    echo "${NCP} rec_fv3sar_tile1_${memstr}_tracer ${RESTARTens_anl}/${memstr}/${PDY}.${cyc}0000.fv_tracer.res.tile1.nc" >> "${ENBATCH_FILE}"
    if [[ ! ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.sfc_data.nc -ef ${RESTARTens_anl}/${memstr}/${PDY}.${cyc}0000.sfc_data.nc ]]; then
      echo "${NCP} ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.sfc_data.nc ${RESTARTens_anl}/${memstr}/" >> "${ENBATCH_FILE}"
    fi
    echo "${NCP} ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.coupler.res ${RESTARTens_anl}/${memstr}/" >> "${ENBATCH_FILE}"
    echo "${NCP} ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.fv_core.res.nc ${RESTARTens_anl}/${memstr}/" >> "${ENBATCH_FILE}"
    echo "${NCP} ${RESTARTens_inp}/${memstr}/${PDY}.${cyc}0000.fv_srf_wnd.res.tile1.nc ${RESTARTens_anl}/${memstr}/" >> "${ENBATCH_FILE}"
    echo "${NCP} ${RESTARTens_inp}/${memstr}/grid_spec.nc ${RESTARTens_anl}/${memstr}/" >> "${ENBATCH_FILE}"
    echo "${NCP} ${RESTARTens_inp}/${memstr}/oro_data.nc ${RESTARTens_anl}/${memstr}/" >> "${ENBATCH_FILE}"
    echo "${NCP} ${RESTARTens_inp}/${memstr}/atmos_static.nc ${RESTARTens_anl}/${memstr}/" >> "${ENBATCH_FILE}"
  done
  chmod +x "${ENBATCH_FILE}"
  ncmd=$(wc -l < "${ENBATCH_FILE}")
  ncmd_max=$(( ncmd < TOTAL_TASKS ? ncmd : TOTAL_TASKS ))
  echo "Running recentered ensemble copy commands: ncmd=${ncmd}, ncmd_max=${ncmd_max}"
  if [ "${ncmd}" -gt 0 ]; then
    if [ "${USE_CFP:-YES}" = "YES" ]; then
      ${APRUNCFP} -n "${ncmd_max}" cfp "${ENBATCH_FILE}"
    else
      ${APRUNC} ${MPISERIAL} -m "${ENBATCH_FILE}"
    fi
    CFP_STATUS=$?
    if [ ${CFP_STATUS} -ne 0 ]; then
      echo "ERROR: recentered ensemble copy phase failed with status ${CFP_STATUS}"
      exit ${CFP_STATUS}
    fi
  fi
else
  echo "Wrong ldo_enscalc_option: $ldo_enscalc_option"
fi
