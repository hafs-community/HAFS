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
# Condition codes:
#   == 0 : success
#   != 0 : fatal error encounted
################################################################################
set -x -o pipefail

vi_min_wind_for_init=${vi_min_wind_for_init:-9} # m/s
vi_warm_start_vmax_threshold=$(printf "%.0f" ${vi_warm_start_vmax_threshold:-20}) # m/s
vi_bogus_vmax_threshold=$(printf "%.0f" ${vi_bogus_vmax_threshold:-50}) # m/s
vi_storm_env=${vi_storm_env:-init} # init: from gfs/gdas init; pert: from the same source for the storm perturbation
vi_storm_relocation=${vi_storm_relocation:-yes}
vi_storm_modification=${vi_storm_modification:-yes}
vi_adjust_intensity=${vi_adjust_intensity:-yes}
vi_adjust_size=${vi_adjust_size:-yes}
vi_cloud=${vi_cloud:-0}
vi_pert_smth=${vi_pert_smth:-0}
vi_slp_adjust=${vi_slp_adjust:-0}
crfactor=${crfactor:-1.0}
pubbasin2=${pubbasin2:-AL}

FGAT_MODEL=${FGAT_MODEL:-gfs}
FGAT_HR=${FGAT_HR:-00}

vi_force_cold_start=${vi_force_cold_start:-no}

# Multistorm (basin-scale) settings
RUN_MULTISTORM=${RUN_MULTISTORM:-NO}
fakestormid=${fakestormid:-00L}
# For a real storm in a multistorm run, use the fake storm (basin-scale) init
# as the current cycle's VI input instead of the storm's own init.
# Lew.Gramer@noaa.gov 2026-07-13
if [ "${RUN_MULTISTORM}" = YES ] && [ "${STORMID^^}" != "${fakestormid^^}" ]; then
  useFakestormInit=${vi_use_fakestorm_init:-true}
else
  useFakestormInit=false
fi
# Half width (deg) of the VI box, and the number of grid cells, that must fit
# inside the basin-scale parent domain for a warm start. The default of 15 deg
# is the 30-deg box used for the storm vortex itself.
vi_domain_check_halfwidth=${vi_domain_check_halfwidth:-15}
vi_domain_check_margin=${vi_domain_check_margin:-10}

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

  if [ "${useFakestormInit}" = "true" ]; then
    # #### Lew.Gramer@noaa.gov 2026-07-13
    echo "WARNING: FORCING VI from ${fakestormid} init: Initial position ${target_lon},${target_lat}"
    WORKhafs_fakestorm=${WORKhafs:0:-3}${fakestormid}
    export RESTARTinit_fakestorm=${WORKhafs_fakestorm}/intercom/RESTART_init
    if [ ! -d ${RESTARTinit_fakestorm} ]; then
      echo "FATAL ERROR: MISSING RESTARTinit=${RESTARTinit_fakestorm}"
      exit 1
    fi
    # The fake storm init has the basin-scale parent plus one nest per storm
    # (nest02 for the first storm in multistorm_sids, nest03 for the second,
    # ...), while the VI tools always work on the parent and nest02. Build a
    # view of the fake storm init in which this storm's nest appears as nest02.
    vi_nestno=0
    nestno=1
    for sid in $(echo ${multistorm_sids} | tr ',' ' '); do
      nestno=$((nestno+1))
      if [ "${sid^^}" = "${STORMID^^}" ]; then
        vi_nestno=${nestno}
        break
      fi
    done
    if [ ${vi_nestno} -lt 2 ]; then
      echo "FATAL ERROR: ${STORMID} not found in multistorm_sids=${multistorm_sids}"
      exit 1
    fi
    vi_neststr=nest$(printf "%02d" ${vi_nestno})
    echo "INFO: ${STORMID} is ${vi_neststr} of the ${fakestormid} init"
    export RESTARTinit=${WORKhafs}/intercom/RESTART_init_${fakestormid,,}_view
    rm -rf ${RESTARTinit}
    mkdir -p ${RESTARTinit}
    nlinked=0
    for file in ${RESTARTinit_fakestorm}/*; do
      fname=$(basename ${file})
      case ${fname} in
        *${vi_neststr}*)
          fview=${fname//${vi_neststr}/nest02}
          fview=${fview//.tile${vi_nestno}./.tile2.}
          nlinked=$((nlinked+1))
          ;;
        *nest[0-9][0-9]*)
          continue
          ;;
        *)
          fview=${fname}
          ;;
      esac
      ${NLN} ${file} ${RESTARTinit}/${fview}
    done
    if [ ${nlinked} -eq 0 ]; then
      echo "FATAL ERROR: no ${vi_neststr} files found in ${RESTARTinit_fakestorm}"
      exit 1
    fi
  fi
fi

# Force cold start if the VI box around the storm does not fit inside the
# basin-scale parent domain of the prior cycle (multistorm only; a storm-centric
# parent domain always contains the box).
if [[ ${vi_force_cold_start,,} != "yes" ]] && [ "${RUN_MULTISTORM}" = YES ] && [ -d ${RESTARTinp} ]; then
  vi_grid_file=${RESTARTinp}/grid_mspec_${CDATE:0:4}_${CDATE:4:2}_${CDATE:6:2}_${CDATE:8:2}.nc
  if [ ! -s ${vi_grid_file} ]; then
    vi_grid_file=${RESTARTinp}/grid_spec.nc
  fi
  vi_domain_msg=$(${USHhafs}/hafs_vi_domain_check.py ${vi_grid_file} ${target_lon} ${target_lat} \
                    --halfwidth=${vi_domain_check_halfwidth} --margin=${vi_domain_check_margin} 2>&1)
  vi_domain_rc=$?
  echo "INFO: VI domain check: ${vi_domain_msg}"
  if [ ${vi_domain_rc} -eq 1 ]; then
    echo "WARNING: FORCING COLD START: Initial position ${target_lon},${target_lat} too close to D01 boundary"
    vi_force_cold_start=yes
  elif [ ${vi_domain_rc} -ne 0 ]; then
    # Could not do the check: fall back to the fixed limits
    # Lew.Gramer@noaa.gov 2026-07-16
    echo "WARNING: VI domain check failed, using fixed position limits"
    if [[ ${pubbasin2} == AL ]]; then
      if [[ ${target_lat%[.][0-9]*} -ge 32 ]] || [[ ${target_lon%[.][0-9]*} -le -97 ]] || [[ ${target_lon%[.][0-9]*} -ge -40 ]]; then # Atl domain
        vi_force_cold_start=yes
      fi
    elif [[ ${pubbasin2} == EP ]]; then
      if [[ ${target_lat%[.][0-9]*} -ge 32 ]] || [[ ${target_lon%[.][0-9]*} -le -140 ]] || [[ ${target_lon%[.][0-9]*} -ge -103 ]]; then # Pac domain
        vi_force_cold_start=yes
      fi
    else
      if [[ ${target_lat%[.][0-9]*} -ge 32 ]] || [[ ${target_lon%[.][0-9]*} -le -110 ]] || [[ ${target_lon%[.][0-9]*} -ge -40 ]]; then # M domain
        vi_force_cold_start=yes
      fi
    fi
    if [[ ${vi_force_cold_start,,} == "yes" ]]; then
      echo "WARNING: FORCING COLD START: Initial position ${target_lon},${target_lat} too close to D01 boundary"
    fi
  fi
fi

CDATEprior=$(${NDATE} -6 $YMDH)
DATOOL=${DATOOL:-${EXEChafs}/hafs_tools_datool.x}

DATA=${DATA:-${WORKhafs}/atm_vi}
mkdir -p ${DATA}

cd $DATA
# Prepare tcvitals file
if [ ${FGAT_HR} = 03 ]; then
  ${NCP} ${WORKhafs}/intercom/launch/tm03vit tcvitals.vi
  gesfhr=3
elif [ ${FGAT_HR} = 06 ]; then
  ${NCP} ${WORKhafs}/intercom/launch/tmpvit tcvitals.vi
  gesfhr=6
elif [ ${FGAT_HR} = 09 ]; then
  ${NCP} ${WORKhafs}/intercom/launch/tp03vit tcvitals.vi
  gesfhr=9
else
  ${NCP} ${WORKhafs}/intercom/launch/tmpvit tcvitals.vi
  gesfhr=6
fi
# Convert 1800W to 1800E for date line TCs
sed -i 's/1800W/1800E/g' ./tcvitals.vi
# Convert 0000W to 0000E for Greenwich line TCs
sed -i 's/0000W/0000E/g' ./tcvitals.vi
tcvital=${DATA}/tcvitals.vi
# Extract vmax from tcvitals (m/s)
vmax_vit=$(cat ${tcvital} | cut -c68-69 | bc -l)

int_mode=0
#----------------------------------------------------------------------
#-----------------------------------------------------------------------

cd $DATA

# Skip atm_vi if vmax is weaker than vi_min_wind_for_init (e.g., 9 m/s)
if [[ ${vmax_vit} -le ${vi_min_wind_for_init} ]]; then

echo "INFO: vmax_vit of ${vmax_vit} <= ${vi_min_wind_for_init} m/s"
echo "INFO: skip vortex initialization for weak storms."

mkdir -p ${RESTARTout}
if [ -d ${RESTARTinit} ]; then
  RESTARTdst=${RESTARTinit}
elif [ -d ${RESTARTmrg} ]; then
  RESTARTdst=${RESTARTmrg}
else
  RESTARTdst=${RESTARTinp}
fi
rm -f cmdfile
for file in $(/bin/ls -1 ${RESTARTdst}/${CDATE:0:8}.${CDATE:8:2}0000* \
                         ${RESTARTdst}/atmos_static*.nc \
                         ${RESTARTdst}/grid_*spec*.nc \
                         ${RESTARTdst}/oro_data*.nc) ; do
  fname=$(basename ${file})
  echo ${NCP} -rp $(readlink -f ${file}) ${RESTARTout}/${fname} >> cmdfile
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
# rm -f cmdfile

echo "INFO: copy over the restart files from ${RESTARTdst} to ${RESTARTout} directly."
echo "INFO: exiting after skipping vortex initialization ..."
exit

fi

#===============================================================================
# Stage 0: Run hafs_datool's hafsvi_preproc to prepare VI input data

cd $DATA

# Force to cold start storm vortex if desired
if [[ ${vi_force_cold_start,,} != "yes" ]]; then

# Stage 0.1: Process prior cycle's vortex if exists and if storm intensity is
# stronger than vi_warm_start_vmax_threshold (e.g., 20 m/s)
if [[ ${vmax_vit} -ge ${vi_warm_start_vmax_threshold} ]]; then
  echo "INFO: vmax_vit of ${vmax_vit} >= ${vi_warm_start_vmax_threshold} m/s"
  echo "INFO: expecting warm-start from prior cycle's storm vortex if exists."
  if [ -d ${RESTARTinp} ]; then
    echo "INFO: ${RESTARTinp} exists, will warm-start from prior cycle's storm vortex."
  else
    echo "WARNING: ${RESTARTinp} does not exists, will cold-start storm vortex."
  fi
fi
if [[ ${vmax_vit} -ge ${vi_warm_start_vmax_threshold} ]] && [ -d ${RESTARTinp} ]; then
  for vortexradius in 30 45; do
    if [[ ${vortexradius} == 30 ]]; then
      res=0.02
    elif [[ ${vortexradius} == 45 ]]; then
      res=0.20
    fi
    # prep
    work_dir=${DATA}/prep_guess
    mkdir -p ${work_dir}
    cd ${work_dir}
    ${APRUNC} ${DATOOL} hafsvi_preproc \
        --in_dir=${RESTARTinp} \
        --debug_level=1 --interpolation_points=5 \
        --infile_date=${CDATE:0:8}.${CDATE:8:2}0000 \
        --tcvital=${tcvital} \
        --vortexradius=${vortexradius} --res=${res} \
        --nestdoms=$((${nest_grids:-1}-1)) \
        --vi_cloud=${vi_cloud} \
        --out_file=vi_inp_${vortexradius}deg${res/\./p}.bin 2>&1 | tee ./vi_inp_${vortexradius}deg${res/\./p}.log
    export err=$?; err_chk
    if [[ ${nest_grids} -gt 1 ]]; then
      ${NMV} vi_inp_${vortexradius}deg${res/\./p}.bin vi_inp_${vortexradius}deg${res/\./p}.bin_grid01
      ${NMV} vi_inp_${vortexradius}deg${res/\./p}.bin_nest$(printf "%02d" ${nest_grids}) vi_inp_${vortexradius}deg${res/\./p}.bin
    fi
  done
fi

fi # end if [[ ${vi_force_cold_start,,} != "yes" ]]; then

cd $DATA
# Stage 0.2: Process current cycle's vortex from the global/parent model
for vortexradius in 30 45; do
  if [[ ${vortexradius} == 30 ]]; then
    res=0.02
  elif [[ ${vortexradius} == 45 ]]; then
    res=0.20
  fi
  # prep
  work_dir=${DATA}/prep_init
  mkdir -p ${work_dir}
  cd ${work_dir}
  ${APRUNC} ${DATOOL} hafsvi_preproc \
      --in_dir=${RESTARTinit} \
      --debug_level=1 --interpolation_points=5 \
      --infile_date=${CDATE:0:8}.${CDATE:8:2}0000 \
      --tcvital=${tcvital} \
      --vortexradius=${vortexradius} --res=${res} \
      --nestdoms=$((${nest_grids:-1}-1)) \
      --vi_cloud=${vi_cloud} \
      --out_file=vi_inp_${vortexradius}deg${res/\./p}.bin 2>&1 | tee ./vi_inp_${vortexradius}deg${res/\./p}.log
  export err=$?; err_chk
  if [[ ${nest_grids} -gt 1 ]]; then
    ${NMV} vi_inp_${vortexradius}deg${res/\./p}.bin vi_inp_${vortexradius}deg${res/\./p}.bin_grid01
    ${NMV} vi_inp_${vortexradius}deg${res/\./p}.bin_nest$(printf "%02d" ${nest_grids}) vi_inp_${vortexradius}deg${res/\./p}.bin
  fi
done

#===============================================================================
# Stage 1: Process prior cycle's vortex if exists and if storm intensity is
# stronger than vi_warm_start_vmax_threshold (e.g., 20 m/s)

# Force to cold start storm vortex if desired
if [[ ${vi_force_cold_start,,} != "yes" ]]; then

if [[ ${vmax_vit} -ge ${vi_warm_start_vmax_threshold} ]] && [ -d ${RESTARTinp} ]; then

  # create_trak and split
  work_dir=${DATA}/split_guess
  mkdir -p ${work_dir}
  cd ${work_dir}
  # input
  ${NLN} ${tcvital} fort.11
  if [ -e ${COMOLD}/${old_out_prefix}.${RUN}.trak.atcfunix.all ]; then
    ${NCP} ${COMOLD}/${old_out_prefix}.${RUN}.trak.atcfunix.all ./trak.atcfunix.all
    # rename basin id for Southern Hemisphere or Northern Indian Ocean storms
	sed -i -e 's/^AA/IO/g' -e 's/^BB/IO/g' -e 's/^SP/SH/g' -e 's/^SI/SH/g' -e 's/^SQ/SL/g' ./trak.atcfunix.all
    # Convert 1800W to 1800E for date line TCs
	sed -i 's/1800W/1800E/g' ./trak.atcfunix.all
    if grep "^${pubbasin2^^}, ${old_out_prefix_nodate:0:2}," trak.atcfunix.all > trak.atcfunix.tmp ; then
      echo "trak.atcfunix.tmp generated."
    else
      touch trak.atcfunix.tmp
    fi
  else
    touch trak.atcfunix.tmp
  fi
  # get vmax in kt then convert into m/s
  vmax_guess=$(grep "^${pubbasin2^^}, ${STORMID:0:2}, ${CDATEprior}, .., ...., 00${gesfhr}," trak.atcfunix.tmp | \
               grep "34, NEQ," | cut -c48-51 | bc -l)
  vmax_guess=${vmax_guess:-0}
  vmax_guess=$(printf "%.0f" $(bc <<< "scale=6; ${vmax_guess}*0.514444"))
  # calculate the abs difference
  vdif_guess=$(( ${vmax_guess}-${vmax_vit} ))
  vdif_guess="${vdif_guess#-}"

  ${NLN} trak.atcfunix.tmp fort.12
  # output
  ${RLN} ./trak.fnl.all fort.30

  ${NCP} -p ${EXEChafs}/hafs_tools_vi_create_trak_guess.x ./
  ${SOURCE_PREP_STEP}
  ${APRUNS} ./hafs_tools_vi_create_trak_guess.x ${STORMID}
  export err=$?; err_chk

  # split
  # input
  ${NLN} ${tcvital} fort.11
  ${NLN} ./trak.fnl.all fort.30
  ${NLN} ../prep_guess/vi_inp_30deg0p02.bin fort.26
  ${NLN} ../prep_guess/vi_inp_45deg0p20.bin fort.46
  # output
  ${RLN} storm_env fort.56
  ${RLN} rel_inform fort.52
  ${RLN} vital_syn fort.55
  ${RLN} storm_pert fort.71
  ${RLN} storm_radius fort.85

  ${NCP} -p ${EXEChafs}/hafs_tools_vi_split.x ./
  gesfhr=${gesfhr:-6}
  ibgs=0
  iflag_cold=0
  crfactor=${crfactor:-1.0}
  ${SOURCE_PREP_STEP}
  echo ${gesfhr} $ibgs $vmax_vit $iflag_cold $crfactor ${vi_cloud} | ${APRUNO} ./hafs_tools_vi_split.x 2>&1 | tee ./vi_split.log
  export err=$?; err_chk

  # anl_pert
#----------------------------------------------------------------------
  if [ -e ${WORKhafs}/intercom/launch/oldvit ]; then
  ${NCP} ${WORKhafs}/intercom/launch/oldvit ${DATA}/oldtcvitals.vi
  oldtcvital=${DATA}/oldtcvitals.vi
  vmax_vit_old=$(cat ${oldtcvital} | cut -c68-69 | bc -l)
  vdif_tcvital=$(( ${vmax_vit}-${vmax_vit_old} ))
#  vdif_tcvital="${vdif_tcvital#-}"
   if [[ ${vdif_tcvital} -ge 5 ]]; then
    int_mode=1
   fi
  fi
#-----------------------------------------------------------------------

  work_dir=${DATA}/anl_pert_guess
  mkdir -p ${work_dir}
  cd ${work_dir}
  # input
  ${NLN} ${tcvital} fort.11
  ${NLN} ../split_guess/storm_env fort.26
  ${NLN} ../prep_guess/vi_inp_30deg0p02.bin fort.46
  ${NLN} ../split_guess/storm_pert fort.71
  ${NLN} ../split_guess/storm_radius fort.65
  # output
  ${RLN} storm_pert_new fort.58
  ${RLN} storm_size_p fort.14
  ${RLN} storm_sym fort.23

  ${NCP} -p ${EXEChafs}/hafs_tools_vi_anl_pert.x ./
  if [ ${vi_storm_modification} = auto ]; then
    # Conduct storm modification only if vdif >= 5 m/s or >= 15% of vmax_vit
    if [[ ${vdif_guess} -ge 5 ]] || [[ ${vdif_guess} -ge $(printf "%.0f" $(bc <<< "scale=6; ${vmax_vit}*0.15")) ]]; then
      initopt=0
    else
      initopt=1
    fi
  elif [ ${vi_storm_modification} = vmax_threshold ]; then
    # Conduct storm modification only if vmax >= 30 m/s or vmax_vit > 30 m/s
    if [[ ${vmax_guess} -ge 30 ]] || [[ ${vmax_vit} -ge 30 ]]; then
      initopt=0
    else
      initopt=1
    fi
  elif [ ${vi_storm_modification} = no ]; then
    initopt=1
  elif [ ${vi_storm_modification} = yes ]; then
    initopt=0
  else
    initopt=0
  fi
  initopt_guess=${initopt}
  ${SOURCE_PREP_STEP}
  echo 6 ${pubbasin2} ${initopt} ${vi_pert_smth} ${int_mode} | ${APRUNO} ./hafs_tools_vi_anl_pert.x 2>&1 | tee ./vi_anl_pert.log
  export err=$?; err_chk
fi

fi # end if [[ ${vi_force_cold_start,,} != "yes" ]]; then

#===============================================================================
# Stage 2: Process current cycle's vortex from the global/parent model

cd $DATA
# This step is always needed currently
if true; then

  # create_trak and split
  work_dir=${DATA}/split_init
  mkdir -p ${work_dir}
  cd ${work_dir}
  # input
  ${NLN} ${tcvital} fort.11
  if [ -e ${INTCOMinit}/${STORMID,,}.${CDATE}.${RUN}.trak.atcfunix.all ]; then
    ${NCP} ${INTCOMinit}/${STORMID,,}.${CDATE}.${RUN}.trak.atcfunix.all ./trak.atcfunix.all
    # rename basin id for Southern Hemisphere or Northern Indian Ocean storms
	sed -i -e 's/^AA/IO/g' -e 's/^BB/IO/g' -e 's/^SP/SH/g' -e 's/^SI/SH/g' -e 's/^SQ/SL/g' ./trak.atcfunix.all
    # Convert 1800W to 1800E for date line TCs
	sed -i 's/1800W/1800E/g' ./trak.atcfunix.all
    grep "^${pubbasin2^^}, ${STORMID:0:2}," trak.atcfunix.all \
      > trak.atcfunix.tmp
  else
    touch trak.atcfunix.tmp
  fi
  # get vmax in kt then convert into m/s
  vmax_init=$(grep "^${pubbasin2^^}, ${STORMID:0:2}, ${CDATE}, .., ...., 000," trak.atcfunix.tmp | \
              grep "34, NEQ," | cut -c48-51 | bc -l)
  vmax_init=${vmax_init:-0}
  vmax_init=$(printf "%.0f" $(bc <<< "scale=6; ${vmax_init}*0.514444"))
  # calculate the abs difference
  vdif_init=$(( ${vmax_init}-${vmax_vit} ))
  vdif_init="${vdif_init#-}"

  ${NLN} trak.atcfunix.tmp fort.12
  # output
  ${RLN} ./trak.fnl.all fort.30

  ${NCP} -p ${EXEChafs}/hafs_tools_vi_create_trak_init.x ./
  ${SOURCE_PREP_STEP}
  ${APRUNS} ./hafs_tools_vi_create_trak_init.x ${STORMID}
  export err=$?; err_chk

  # split
  # input
  ${NLN} ${tcvital} fort.11
  ${NLN} ./trak.fnl.all fort.30
  ${NLN} ../prep_init/vi_inp_30deg0p02.bin fort.26
  ${NLN} ../prep_init/vi_inp_45deg0p20.bin fort.46
  if [ -s ../split_guess/storm_radius ]; then
    ${NLN} ../split_guess/storm_radius fort.65
  fi
  # output
  ${RLN} storm_env fort.56
  ${RLN} rel_inform fort.52
  ${RLN} vital_syn fort.55
  ${RLN} storm_pert fort.71
  ${RLN} storm_radius fort.85

  ${NCP} -p ${EXEChafs}/hafs_tools_vi_split.x ./
  gesfhr=${gesfhr:-6}
  # Warm start or cold start
  if [ -s fort.65 ]; then
    ibgs=1
    iflag_cold=0
  else
    ibgs=2
    iflag_cold=1
  fi
  ${SOURCE_PREP_STEP}
  echo ${gesfhr} $ibgs $vmax_vit $iflag_cold 1.0 ${vi_cloud} | ${APRUNO} ./hafs_tools_vi_split.x 2>&1 | tee ./vi_split.log
  export err=$?; err_chk

  # anl_pert
  work_dir=${DATA}/anl_pert_init
  mkdir -p ${work_dir}
  cd ${work_dir}
  # input
  ${NLN} ${tcvital} fort.11
  ${NLN} ../split_init/storm_env fort.26
  ${NLN} ../prep_init/vi_inp_30deg0p02.bin fort.46
  ${NLN} ../split_init/storm_pert fort.71
  ${NLN} ../split_init/storm_radius fort.65
  # output
  ${RLN} storm_pert_new fort.58
  ${RLN} storm_size_p fort.14
  ${RLN} storm_sym fort.23

  ${NCP} -p ${EXEChafs}/hafs_tools_vi_anl_pert.x ./
  if [ ${vi_storm_modification} = auto ]; then
    # Conduct storm modification only if vdif >= 5 m/s or >= 15% of vmax_vit
    if [[ ${vdif_init} -ge 5 ]] || [[ ${vdif_init} -ge $(printf "%.0f" $(bc <<< "scale=6; ${vmax_vit}*0.15")) ]]; then
      initopt=0
    else
      initopt=1
    fi
  elif [ ${vi_storm_modification} = vmax_threshold ]; then
    # Conduct storm modification only if vmax >= 30 m/s or vmax_vit > 30 m/s
    if [[ ${vmax_init} -ge 30 ]] || [[ ${vmax_vit} -ge 30 ]]; then
      initopt=0
    else
      initopt=1
    fi
  elif [ ${vi_storm_modification} = no ]; then
    initopt=1
  elif [ ${vi_storm_modification} = yes ]; then
    initopt=0
  else
    initopt=0
  fi
  initopt_init=${initopt}
  ${SOURCE_PREP_STEP}
  echo 6 ${pubbasin2} ${initopt} ${vi_pert_smth} ${int_mode} | ${APRUNO} ./hafs_tools_vi_anl_pert.x 2>&1 | tee ./vi_anl_pert.log
  export err=$?; err_chk

fi

#===============================================================================
# Stage 3:

# anl_storm
work_dir=${DATA}/anl_storm
mkdir -p ${work_dir}
cd ${work_dir}

# Bogus a storm if prior cycle does not exist and tcvital intensity >= vi_bogus_vmax_threshold (e.g., 33 m/s)
if [[ ${vmax_vit} -ge ${vi_bogus_vmax_threshold} ]] && [ ! -s ../anl_pert_guess/storm_pert_new ]; then

  echo "WARNING: Bogus storm vortex since prior cycle does not exist and vmax_vit of ${vmax_vit} >= ${vi_bogus_vmax_threshold}"

  pert=init
  senv=$pert
  # anl_bogus
  # input
  ${NLN} ${tcvital} fort.11
  ${NLN} ../split_${senv}/storm_env fort.26
  ${NLN} ../prep_${pert}/vi_inp_30deg0p02.bin fort.36
  ${NLN} ../prep_${pert}/vi_inp_30deg0p02.bin fort.46 #roughness
  ${NLN} ../split_${pert}/storm_pert fort.61
  ${NLN} ../split_${pert}/storm_radius fort.85

  ${NLN} ${FIXhafs}/fix_vi/hafs_storm_axisy_47 fort.71
  ${NLN} ${FIXhafs}/fix_vi/hafs_storm_axisy_47 fort.72
  ${NLN} ${FIXhafs}/fix_vi/hafs_storm_axisy_47 fort.73
  ${NLN} ${FIXhafs}/fix_vi/hafs_storm_axisy_47 fort.74
  if [[ $pubbasin2 = AL ]] || [[ $pubbasin2 = EP ]] || [[ $pubbasin2 = CP ]]; then
   ${NLN} ${FIXhafs}/fix_vi/hafs_storm_deep  fort.75
  else
   ${NLN} ${FIXhafs}/fix_vi/hafs_storm_deep_jtwc fort.75
  fi
  ${NLN} ${FIXhafs}/fix_vi/hafs_storm_shallow fort.76
  ${NLN} ${FIXhafs}/fix_vi/hafs_storm_shallow fort.77
  ${NLN} ${FIXhafs}/fix_vi/hafs_storm_axisy_47 fort.78

  # output
  ${RLN} storm_anl_bogus                       fort.56

  ${NCP} -p ${EXEChafs}/hafs_tools_vi_anl_bogus.x ./
  ${SOURCE_PREP_STEP}
  echo 6 ${pubbasin2} ${vi_cloud} | ${APRUNO} ./hafs_tools_vi_anl_bogus.x 2>&1 | tee ./vi_anl_bogus.log
  export err=$?; err_chk
  ${NCP} -p storm_anl_bogus storm_anl

else # warm-start from prior cycle or cold start from global/parent model

  # anl_combine
  if [[ ${vmax_vit} -ge ${vi_warm_start_vmax_threshold} ]] && [ -s ../anl_pert_guess/storm_pert_new ]; then
    pert=guess
    initopt=${initopt_guess}
  else
    pert=init
    initopt=${initopt_init}
  fi
  if [ $vi_storm_env = init ]; then
    senv=init
  else
    senv=$pert
  fi
  if [ $pert = init ]; then
    gfs_flag=0
  else
    gfs_flag=6
  fi
  if [ $ENSDA = YES ]; then
    gfs_flag=1
  fi

  rm -f flag_file
  # input
  ${NLN} ${tcvital} fort.11
  ${NLN} ../split_${pert}/trak.atcfunix.tmp fort.12
  ${NLN} ../split_${pert}/trak.fnl.all fort.30
  ${NLN} ../anl_pert_${pert}/storm_size_p fort.14
  ${NLN} ../anl_pert_${pert}/storm_sym fort.23
  ${NLN} ../anl_pert_${pert}/storm_pert_new fort.71
  ${NLN} ../split_${senv}/storm_env fort.26
  ${NLN} ../prep_${pert}/vi_inp_30deg0p02.bin fort.46 #roughness
  ${NLN} ../anl_pert_${pert}/iteration ./

  # output
  ${RLN} storm_env_new fort.36
  ${RLN} storm_anl_combine fort.56
  ${RLN} storm_txt_combine fort.91

  gesfhr=${gesfhr:-6}
  gfs_flag=${gfs_flag:-6}

  ${NCP} -p ${EXEChafs}/hafs_tools_vi_anl_combine.x ./
  ${SOURCE_PREP_STEP}
  echo ${gesfhr} ${pubbasin2} ${gfs_flag} ${initopt} ${vi_cloud} | ${APRUNO} ./hafs_tools_vi_anl_combine.x 2>&1 | tee ./vi_anl_combine.log
  export err=$?; err_chk
  if [ -s storm_anl_combine ]; then
    ${NCP} -p storm_anl_combine storm_anl
    ${NCP} -p storm_txt_combine storm_txt
  fi

  # If the combined storm is weaker than the tcvital intensity, add a small
  # fraction of the composite storm to enhance the storm intensity so that it
  # matches the tcvital intensity
  if [ -s flag_file ] && [ -s storm_env_new ]; then
    # anl_enhance
    # input
   #${NLN} ${tcvital} fort.11
   #${NLN} ./flag_file flag_file
    ${NLN} ../anl_pert_${pert}/storm_sym fort.23
    ${NLN} storm_env_new fort.26
    ${NLN} ../prep_${pert}/vi_inp_30deg0p02.bin fort.46 #roughness
    ${NLN} ../split_${pert}/storm_radius fort.85

    ${NLN} ${FIXhafs}/fix_vi/hafs_storm_axisy_47 fort.71
    ${NLN} ${FIXhafs}/fix_vi/hafs_storm_axisy_47 fort.72
    ${NLN} ${FIXhafs}/fix_vi/hafs_storm_axisy_47 fort.73
    ${NLN} ${FIXhafs}/fix_vi/hafs_storm_axisy_47 fort.74
    if [[ $pubbasin2 = AL ]] || [[ $pubbasin2 = EP ]] || [[ $pubbasin2 = CP ]]; then
     ${NLN} ${FIXhafs}/fix_vi/hafs_storm_deep  fort.75
    else
     ${NLN} ${FIXhafs}/fix_vi/hafs_storm_deep_jtwc fort.75
    fi
    ${NLN} ${FIXhafs}/fix_vi/hafs_storm_shallow fort.76
    ${NLN} ${FIXhafs}/fix_vi/hafs_storm_shallow fort.77
    ${NLN} ${FIXhafs}/fix_vi/hafs_storm_axisy_47 fort.78

    # output
    ${RLN} storm_anl_enhance                     fort.56
    ${RLN} storm_txt_enhance                     fort.92

    iflag_cold=${iflag_cold:-0}
    ${NCP} -p ${EXEChafs}/hafs_tools_vi_anl_enhance.x ./
    ${SOURCE_PREP_STEP}
    echo 6 ${pubbasin2} ${iflag_cold} ${vi_cloud} ${vi_slp_adjust} | ${APRUNO} ./hafs_tools_vi_anl_enhance.x 2>&1 | tee ./vi_anl_enhance.log
    export err=$?; err_chk
    ${NCP} -p storm_anl_enhance storm_anl
    ${NCP} -p storm_txt_enhance storm_txt
  fi

fi

if [ ! -s storm_anl ]; then
  echo "FATAL ERROR: Stage3 did not produce storm_anl"
  exit 1
fi

#===============================================================================
# Stage 4: Run hafs_datool's hafsvi_postproc to interpolate VI analysis back to
# HAFS restart files

cd $DATA
mkdir -p ${RESTARTout}
if [ $senv = init ]; then
  RESTARTdst=${RESTARTinit}
elif [ -d ${RESTARTmrg} ]; then
  RESTARTdst=${RESTARTmrg}
else
  RESTARTdst=${RESTARTinp}
fi
rm -f cmdfile
for file in $(/bin/ls -1 ${RESTARTdst}/${CDATE:0:8}.${CDATE:8:2}0000* \
                         ${RESTARTdst}/atmos_static*.nc \
                         ${RESTARTdst}/grid_*spec*.nc \
                         ${RESTARTdst}/oro_data*.nc) ; do
  fname=$(basename ${file})
  echo ${NCP} -rp $(readlink -f ${file}) ${RESTARTout}/${fname} >> cmdfile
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
# rm -f cmdfile

if [ -s ${DATA}/anl_storm/storm_txt ]; then
 ${NCP} -rp ${DATA}/anl_storm/storm_txt ${RESTARTout}/
fi

for nd in $(seq 1 ${nest_grids}); do
  ${APRUNS} ${DATOOL} hafsvi_postproc \
      --in_file=${DATA}/anl_storm/storm_anl \
      --debug_level=1 --interpolation_points=5 \
      --relaxzone=30 \
      --infile_date=${CDATE:0:8}.${CDATE:8:2}0000 \
      --nestdoms=$((${nd}-1)) \
      --vi_cloud=${vi_cloud} \
      --out_dir=${RESTARTout} 2>&1 | tee ./vi_postproc_grid${nd}.log
  export err=$?; err_chk
done

#===============================================================================

date
