#!/bin/sh
################################################################################
# Script Name: exhafs_atm_enkf.sh
# Authors: NECP/EMC Hurricane Project Team and UFS Hurricane Application Team
# Abstract:
#   This script conducts the HAFS atmospheric enkf update for ensemble members
#   through JEDI, and generate analysis diagnoses (if desired).
#   ENKF_DIAG=YES writes the obs diag files (hofx/diag_*) and stores them in
#   the EnKFana radstat/cnvstat tarballs; ENKF_DIAG_POSTERIOR=YES adds the
#   posterior observer (oman); radiance diags need ENKF_DIAG_RADIANCE=YES (slow);
#   ENKF_DIAG_MULTIFILE=YES (default) writes one diag file per io-pool task.
################################################################################
set -x -o pipefail

export USE_CFP=${USE_CFP:-NO}

CDATE=${CDATE:-${YMDH}}
yr=$(echo $CDATE | cut -c1-4)
mn=$(echo $CDATE | cut -c5-6)
dy=$(echo $CDATE | cut -c7-8)
hh=$(echo $CDATE | cut -c9-10)
CDATEprior=$(${NDATE} -6 $CDATE)
ymdprior=$(echo ${CDATEprior} | cut -c1-8)
hhprior=$(echo ${CDATEprior} | cut -c9-10)
CDATEtm03=$(${NDATE} -3 $CDATE)
ymdtm03=$(echo ${CDATEtm03} | cut -c1-8)
yrtm03=$(echo ${CDATEtm03} | cut -c1-4)
mntm03=$(echo ${CDATEtm03} | cut -c5-6)
dytm03=$(echo ${CDATEtm03} | cut -c7-8)
hhtm03=$(echo ${CDATEtm03} | cut -c9-10)
CDATEtp03=$(${NDATE} +3 $CDATE)
ymdtp03=$(echo ${CDATEtp03} | cut -c1-8)
yrtp03=$(echo ${CDATEtp03} | cut -c1-4)
mntp03=$(echo ${CDATEtp03} | cut -c5-6)
dytp03=$(echo ${CDATEtp03} | cut -c7-8)
hhtp03=$(echo ${CDATEtp03} | cut -c9-10)
nest_grids=${nest_grids_ens:-1}
npx_nest=$( echo ${npx} | cut -d , -f 2 )
npy_nest=$( echo ${npy} | cut -d , -f 2 )
if [ ${nest_grids} -eq 2 ]; then
  cenlat=$(echo "$output_grid_cen_lat" | cut -d',' -f2)
  cenlon=$(echo "$output_grid_cen_lon" | cut -d',' -f2)
else
  cenlat=$(echo "$output_grid_cen_lat" | cut -d',' -f1)
  cenlon=$(echo "$output_grid_cen_lon" | cut -d',' -f1)
fi
MIN_LON=$(echo "$cenlon - ${dlon_cutoff:-180}" | bc) #Domain cut for DA efficiency, need to consider domain flexibility later
MAX_LON=$(echo "$cenlon + ${dlon_cutoff:-180}" | bc)
MIN_LAT=$(echo "$cenlat - ${dlat_cutoff:-90}" | bc)
MAX_LAT=$(echo "$cenlat + ${dlat_cutoff:-90}" | bc)
TOTAL_TASKS_tmp=60 #${TOTAL_TASKS}

export PARMjedi=${PARMjedi:-${PARMhafs}/analysis/jedi}
export FIXcrtm=${FIXcrtm:-${CRTM_FIX:?}}
export COMINgfs=${COMINgfs:?}
export COMINgdas=${COMINgdas:?}
export COMINobs=${COMINobs:?}
export COMINhafs=${COMINhafs:-${COMINgfs}}
export DONST=${DONST:-"NO"}
export LEVS=${LEVS:-65}
export use_bufr_nr=${use_bufr_nr:-no}
export grid_ratio_fv3_regional=${grid_ratio_fv3_regional:-1}
export s_ens_h=${s_ens_h:-150}
export s_ens_v=${s_ens_v:--0.5}
export out_prefix=${out_prefix:-$(echo "${STORMID,,}.${CDATE}")}
export nsclgrp=${nsclgrp:-1}
export naensloc=${naensloc:-1}

export ANALYSIS_MODEL=${ANALYSIS_MODEL:-JEDI}
export ENS_SIZE=${ENS_SIZE:-40}
export RUN_FGAT=${RUN_FGAT:-NO}
export FGAT=${FGAT:-NO}
export RUN_ENVAR=${RUN_ENVAR:-NO}
export RUN_ENSDA=${RUN_ENSDA:-NO}
export ENSDA=${ENSDA:-NO}
export GRID_RATIO_ENS=${GRID_RATIO_ENS:-1}
export online_satbias=${online_satbias:-no}
export l_both_fv3sar_gfs_ens=${l_both_fv3sar_gfs_ens:-.false.}
export n_ens_gfs=${n_ens_gfs:-80}
export n_ens_fv3sar=${n_ens_fv3sar:-${ENS_SIZE:-40}}
export l4densvar=${l4densvar:-.false.}
export nhr_obsbin=${nhr_obsbin:--1}

export ANALYSIS_D01=${ANALYSIS_D01:-NO}
export ANALYSIS_D02=${ANALYSIS_D02:-NO}
export gridstr=${gridstr:-$(echo ${out_gridnames} | cut -d, -f 1)}
export neststr=${neststr:-""} # ".nest02" for domain 02
export tilestr=${tilestr:-".tile1"} # ".tile2" for domain 02
export nesttilestr=${nesttilestr:-""} # ".nest02.tile2" for domain 02

export ANALYSISEXEC=${ANALYSISEXEC:-${EXEChafs}/hafs_jedi_enkf.x}
export CATEXEC=${CATEXEC:-ncdiag_cat_serial.x}

FV3_CORE_ENS_FILE=${PDY}.${cyc}0000.fv_core.res.tile1.nc
FV3_TRCR_ENS_FILE=${PDY}.${cyc}0000.fv_tracer.res.tile1.nc
FV3_SFCD_ENS_FILE=${PDY}.${cyc}0000.sfc_data.nc
FV3_SFCW_ENS_FILE=${PDY}.${cyc}0000.fv_srf_wnd.res.tile1.nc
FV3_CPLR_ENS_FILE=${PDY}.${cyc}0000.coupler.res
FV3_AKBK_ENS_FILE=${PDY}.${cyc}0000.fv_core.res.nc

if [ ${nest_grids} -ge 2 ]; then
  INPUT_HAFS_NML=input_hafs_bkg.nml
  if [ ${RUN_ENSDA} = "YES" ]; then
    INPUT_HAFS_ENS_NML=input_hafs_ens.nml
  else
    INPUT_HAFS_ENS_NML=input_hafs_bkg.nml #If No HAFS Ens, GDAS Ens is interpolated to bkg.
  fi
else
  INPUT_HAFS_NML=input_hafs_bkg.nml
  INPUT_HAFS_ENS_NML=input_hafs_ens.nml
fi

if [ ! ${RUN_ENKF} = "YES" ]; then
  echo "RUN_ENKF: ${RUN_ENKF} is not YES"
  echo "Do nothing. Exiting"
  exit
fi

export RESTARTinp=${COMOLD}/${old_out_prefix}.RESTART_ens/mem001
export RESTARTens_anl=${WORKhafs}/intercom/RESTART_analysis_ens
export OBSIODA_DIR=${OBSIODA_DIR:-${WORKhafs}/intercom/obs_prep}
export DIAGanl=${DIAGanl:-${COMhafs}}
if [ ! -d ${COMOLD}/${old_out_prefix}.RESTART_ens ]; then
  echo "WARNING: First guess for DA/Analysis missing"
  echo "WARNING: Do nothing, Exiting"
  exit
fi
mkdir ${DATA}/bkg
mkdir -p ${RESTARTanl}
mkdir -p ${DIAGanl}

# We should already be in $DATA, but extra cd to be sure.
cd $DATA
# Link DataFix files
${NCP} ${PARMjedi}/fmsmpp.nml .
${NCP} ${PARMjedi}/satinfo .
sed -e "s|_NPX_|${npx_ens}|g" \
    -e "s|_NPY_|${npy_ens}|g" \
    -e "s|_NPZ_|${npz}|g" \
    -e "s|_FV3_GRID_FILE_|${CASE}_mosaic_ens.nc|g" \
    -e "s|_LAYOUTX_|${layoutx_enkf}|g" \
    -e "s|_LAYOUTY_|${layouty_enkf}|g" \
    -e "s|_DLON_|${target_lon}|g" \
    -e "s|_DLAT_|${target_lat}|g" \
    ${PARMjedi}/input_hafs.nml > input_hafs_ens.nml

cd ${DATA}/bkg
${NLN} ${RESTARTinp}/${FV3_CORE_ENS_FILE} .
${NLN} ${RESTARTinp}/${FV3_TRCR_ENS_FILE} .
${NLN} ${RESTARTinp}/${FV3_SFCD_ENS_FILE} .
${NLN} ${RESTARTinp}/${FV3_SFCW_ENS_FILE} .
${NLN} ${RESTARTinp}/${FV3_CPLR_ENS_FILE} .
${NLN} ${RESTARTinp}/${FV3_AKBK_ENS_FILE} .
if [ -s ${COMOLD}/${old_out_prefix}.RESTART_ens/mem001/${PDY}.${cyc}0000.fv_core.res${neststr}.nc ]; then
  ${NCP} ${COMOLD}/${old_out_prefix}.RESTART_ens/mem001/${PDY}.${cyc}0000.fv_core.res${neststr}.nc ${PDY}.${cyc}0000.fv_core_ens.res.nc
  FV3_AKBK_ENS_FILE_BUMP=${PDY}.${cyc}0000.fv_core_ens.res.nc
elif [ -s ${COMOLD}/${old_out_prefix}.RESTART_ens/mem001/${PDY}.${cyc}0000.fv_core.res.nc ]; then
  ${NCP} ${COMOLD}/${old_out_prefix}.RESTART_ens/mem001/${PDY}.${cyc}0000.fv_core.res.nc ${PDY}.${cyc}0000.fv_core_ens.res.nc
  FV3_AKBK_ENS_FILE_BUMP=${PDY}.${cyc}0000.fv_core_ens.res.nc
fi

${NLN} ${RESTARTinp}/oro_data${nesttilestr}.nc .
${NLN} ${RESTARTinp}/atmos_static${nesttilestr}.nc .
${NLN} ${RESTARTinp}/grid_spec${nesttilestr}.nc .

if [ ${RUN_ENVAR} = "YES" ]; then
  mkdir ${DATA}/ensemble_data
  mkdir ${DATA}/increment
  for mem in $(seq -f '%03g' 1 ${n_ens_fv3sar}); do
    mkdir ${DATA}/ensemble_data/mem${mem}
    mkdir ${DATA}/increment/mem${mem}
    if [ ${RUN_ENSDA} = "YES" ]; then
      RESTARTens=${COMOLD}/${old_out_prefix}.RESTART_ens/mem${mem}
      for file in `ls ${RESTARTens}/*`; do
        ${NLN} ${file} ${DATA}/ensemble_data/mem${mem}/
      done
      mkdir -p ${DATA}/output/mem${mem}
    else
     echo 'WARNING: RUN_ENSDA must be YES for EnKF component'
     exit
    fi
  done
fi

# Stat files
RADSTAT=${RADSTAT:-${DIAGanl}/${out_prefix}.${RUN}.${gridstr}.EnKFana.radstat}
CNVSTAT=${CNVSTAT:-${DIAGanl}/${out_prefix}.${RUN}.${gridstr}.EnKFana.cnvstat}
DASOUT=${DASOUT:-${DIAGanl}/${out_prefix}.${RUN}.${gridstr}.EnKFana.dasout}
# Obs diag
export netcdf_diag=${netcdf_diag:-".true."}
export binary_diag=${binary_diag:-".false."}
RUN_SELECT=${RUN_SELECT:-"NO"}
USE_SELECT=${USE_SELECT:-"NO"}
USE_RADSTAT=${USE_RADSTAT:-"NO"}
SELECT_OBS=${SELECT_OBS:-${COMhafs}/${out_prefix}.${RUN}.${gridstr}.obsinput.tar}
GENDIAG=${GENDIAG:-"YES"}
DIAG_SUFFIX=${DIAG_SUFFIX:-""}
if [ $netcdf_diag = ".true." ]; then
   DIAG_SUFFIX="${DIAG_SUFFIX}.nc4"
fi
DIAG_COMPRESS=${DIAG_COMPRESS:-"YES"}
DIAG_TARBALL=${DIAG_TARBALL:-"YES"}
USE_MPISERIAL=${USE_MPISERIAL:-"YES"}
USE_CFP=${USE_CFP:-"NO"}
CFP_MP=${CFP_MP:-"NO"}
nm=""
if [ $CFP_MP = "YES" ]; then
  nm=0
fi

export DIAG_DIR=${DIAG_DIR:-./hofx}
REMOVE_DIAG_DIR=${REMOVE_DIAG_DIR:-"NO"}

# Set script / GSI control parameters
lrun_subdirs=${lrun_subdirs:-".true."}

#----------------------------------------------
# Link all the necessary fix files
#----------------------------------------------
# Link CRTM coefficient files based on entries in satinfo file
mkdir ${DATA}/crtm
cd ${DATA}/crtm

CRTM_TEMP="${PARMhafs}/../sorc/hafs_jedi.fd/bundle/test-data-release/crtm/2.4.1_skylab_4.0"
for file in $(awk '{if($1!~"!"){print $1}}' ${DATA}/satinfo | sort | uniq); do
  ${NLN} ${CRTM_TEMP}/SpcCoeff/Little_Endian/${file}.SpcCoeff.bin ./
  ${NLN} ${CRTM_TEMP}/TauCoeff/ODPS/Little_Endian/${file}.TauCoeff.bin ./
done
${NLN} ${CRTM_TEMP}/EmisCoeff/MW_Water/Little_Endian/FASTEM6.MWwater.EmisCoeff.bin ./FASTEM6.MWwater.EmisCoeff.bin
for file in `ls ${CRTM_TEMP}/EmisCoeff/*/*/*/NPO*.bin`; do
  ${NLN} ${file} ./
done
for file in `ls ${CRTM_TEMP}/EmisCoeff/*/*/Nall*.bin`; do
  ${NLN} ${file} ./
done
for file in `ls ${CRTM_TEMP}/EmisCoeff/*/*/*/Nall*.bin`; do
  ${NLN} ${file} ./
done
${NLN} ${CRTM_TEMP}/AerosolCoeff/Little_Endian/AerosolCoeff.bin ./AerosolCoeff.bin
${NLN} ${CRTM_TEMP}/CloudCoeff/Little_Endian/CloudCoeff.bin ./CloudCoeff.bin


# Link GFS/GDAS input and observation files
radtypes="radiance_atms_npp radiance_amsua_n19 radiance_atms_n20 radiance_atms_n21 radiance_iasi_metop-b radiance_amsua_metop-b radiance_amsua_n18 radiance_abi_g16 radiance_abi_g18 radiance_cris-fsr_n20 radiance_cris-fsr_n21 radiance_cris-fsr_npp radiance_mhs_n18 radiance_mhs_n19 radiance_mhs_metop-b radiance_iasi_metop-c radiance_amsua_metop-c radiance_mhs_metop-c" #radiance_ssmis_f17
convtypes="conventional_air_aircar_133q conventional_air_aircar_133t conventional_air_aircar_233 conventional_air_drpsnd_137q conventional_air_drpsnd_137t conventional_air_drpsnd_237 conventional_air_amdar_130t conventional_air_amdar_131t conventional_air_amdar_230 conventional_air_amdar_231 conventional_air_amdar_234 conventional_air_amdar_235 conventional_air_hdob_136q conventional_air_hdob_136t conventional_air_hdob_236 conventional_air_hdob_138q conventional_air_hdob_138t conventional_air_hdob_238 conventional_air_raob_120q conventional_air_raob_220 conventional_air_raob_120t conventional_land_synop_181ps conventional_land_synop_187ps conventional_land_synop_181q conventional_land_synop_181t conventional_land_synop_281 conventional_land_synop_287 conventional_radar_tdr_992 conventional_radar_tdr_993 conventional_radar_nexrad_999 conventional_sea_ship_180ps conventional_sea_ship_180q conventional_sea_ship_180t conventional_sea_ship_280 retrieval_amv_seviri_m8 retrieval_amv_seviri_m9 retrieval_amv_seviri_m10 retrieval_amv_seviri_m11 retrieval_amv_abi_goes-16 retrieval_amv_abi_goes-18 retrieval_amv_abi_goes-19 retrieval_hiamv_abi_goes-16 retrieval_hiamv_abi_goes-18 retrieval_hiamv_abi_goes-19 conventional_osw_ascat_290 conventional_air_raob_120ps conventional_gnssro_cosmic2 conventional_gnssro_geooptics conventional_gnssro_grace conventional_gnssro_kompsat5 conventional_gnssro_metop conventional_gnssro_paz conventional_gnssro_planetiq conventional_gnssro_sentinel6 conventional_gnssro_spire conventional_gnssro_tandemx conventional_gnssro_terrasarx conventional_tcp_112 conventional_radar_vadwnd conventional_air_saldrn_302ps conventional_air_saldrn_302q conventional_air_saldrn_302t conventional_air_saldrn_402"
convfiles="conventional_air_aircar conventional_air_drpsnd conventional_air_amdar conventional_air_hdob conventional_air_raob conventional_land_synop conventional_radar_tdr conventional_radar_nexrad conventional_sea_ship retrieval_amv_seviri_m8 retrieval_amv_seviri_m9 retrieval_amv_seviri_m10 retrieval_amv_seviri_m11 retrieval_amv_abi_goes-16 retrieval_amv_abi_goes-18 retrieval_amv_abi_goes-19 retrieval_hiamv_abi_goes-16 retrieval_hiamv_abi_goes-18 retrieval_hiamv_abi_goes-19 conventional_osw_ascat conventional_gnssro_cosmic2 conventional_gnssro_geooptics conventional_gnssro_grace conventional_gnssro_kompsat5 conventional_gnssro_metop conventional_gnssro_paz conventional_gnssro_planetiq conventional_gnssro_sentinel6 conventional_gnssro_spire conventional_gnssro_tandemx conventional_gnssro_terrasarx conventional_tcp conventional_radar_vadwnd conventional_air_saldrn"

# Current workaround for parent domain DA
if [ ${ANALYSIS_D01} = "YES" ]; then
  convtypes=$( echo ${convtypes} | sed -E 's/[^ ]*_gnssro_[^ ]*//g; s/ +/ /g; s/^ | $//g' )
  convfiles=$( echo ${convfiles} | sed -E 's/[^ ]*_gnssro_[^ ]*//g; s/ +/ /g; s/^ | $//g' )
fi

mkdir -p "${DATA}/obs"
cd "${DATA}/obs" || exit 1
IFS=' ' read -ra convtypes_array <<< "$convtypes"
IFS=' ' read -ra convfiles_array <<< "$convfiles"
valid_convfiles=()
valid_convtypes=()
checked_convfiles=()
for type in "${convtypes_array[@]}"; do
  matched_file=""
  # Find the matching parent convfile for this convtype
  # Use longest prefix match
  for file in "${convfiles_array[@]}"; do
    if [[ "$type" == "$file"* ]]; then
      if [[ -z "$matched_file" || ${#file} -gt ${#matched_file} ]]; then
        matched_file="$file"
      fi
    fi
  done
  if [[ -z "$matched_file" ]]; then
    echo "WARNING: No matching convfile found for convtype $type, skipping"
    continue
  fi
  src_ncfile="${OBSIODA_DIR}/hafs.t${cyc}z.${matched_file}.nc"
  local_ncfile="${DATA}/obs/hafs.t${cyc}z.${matched_file}.nc"
  tgt_ncfile="${DATA}/obs/hafs.t${cyc}z.${type}.nc"
  if [[ ! -f "$src_ncfile" ]]; then
    echo "WARNING: Missing source file $src_ncfile for convtype $type, skipping"
    continue
  fi
  # Check each source file only once
  need_check=1
  for f in "${checked_convfiles[@]}"; do
    if [[ "$f" == "$matched_file" ]]; then
      need_check=0
      break
    fi
  done
  if [[ $need_check -eq 1 ]]; then
    nloc=$(ncdump -h "$src_ncfile" \
      | sed -n '/dimensions:/,/variables:/p' \
      | grep -E "Location|nobs" \
      | head -1 \
      | grep -oE '[0-9]+' \
      | tail -1)
    if [[ -z "$nloc" || "$nloc" -eq 0 ]]; then
      echo "Skipping empty or invalid file: $src_ncfile"
      checked_convfiles+=("$matched_file")
      continue
    fi
    # Copy source file into ${DATA}/obs once
    if [[ ! -f "$local_ncfile" ]]; then
       ${NCP} "$src_ncfile" "$local_ncfile"
#      python ${USHhafs:-${HOMEhafs}/ush}/offline_domain_check.py -g ${DATA}/bkg/grid_spec${nesttilestr}.nc -o $src_ncfile -s 0.1 -clon=${target_lon} -clat=${target_lat} -n ${TOTAL_TASKS} -out $local_ncfile
    fi
    checked_convfiles+=("$matched_file")
    valid_convfiles+=("$matched_file")
  else
    # If already checked before, make sure it was valid
    already_valid=0
    for f in "${valid_convfiles[@]}"; do
      if [[ "$f" == "$matched_file" ]]; then
        already_valid=1
        break
      fi
    done
    if [[ $already_valid -eq 0 ]]; then
      echo "Skipping convtype $type because parent file $matched_file was invalid"
      continue
    fi
    # If valid and local copy somehow missing, restore it
    if [[ ! -f "$local_ncfile" ]]; then
      ${NCP} "$src_ncfile" "$local_ncfile"
#      python ${USHhafs:-${HOMEhafs}/ush}/offline_domain_check.py -g ${DATA}/bkg/grid_spec${nesttilestr}.nc -o $src_ncfile -s 0.1 -clon=${target_lon} -clat=${target_lat} -n ${TOTAL_TASKS} -out $local_ncfile
    fi
  fi
  # Create link named after convtype, pointing to the local copied file
  ${NLN} "$local_ncfile" "$tgt_ncfile"
  valid_convtypes+=("$type")
done
# Update convtypes to only valid ones
convtypes="${valid_convtypes[*]}"
convfiles="${valid_convfiles[*]}"
# === Now handle radtypes ===
IFS=' ' read -ra radtypes_array <<< "$radtypes"
valid_radtypes=()
for file in ${radtypes_array[@]}; do
  ncfile="${OBSIODA_DIR}/hafs.t${cyc}z.${file}.nc"
  local_ncfile="${DATA}/obs/hafs.t${cyc}z.${file}.nc"
  if [[ -f "$ncfile" ]]; then
    nloc=$(ncdump -h "$ncfile" | sed -n '/dimensions:/,/variables:/p' | grep -E "Location|nobs" | head -1 | grep -oE '[0-9]+' | tail -1)
    if [[ -z "$nloc" || "$nloc" -eq 0 ]]; then
        echo "Skipping empty or invalid file: $ncfile"
        continue
    fi
    ${NLN} "$ncfile" .
#    python ${USHhafs:-${HOMEhafs}/ush}/offline_domain_check.py -g ${DATA}/bkg/grid_spec${nesttilestr}.nc -o ${ncfile} -s 0.1 -clon=${target_lon} -clat=${target_lat} -n ${TOTAL_TASKS} -out $local_ncfile
    tlapse_file="${OBSIODA_DIR}/${file}.tlapse.txt"
    [[ -f "$tlapse_file" ]] && ${NLN} "$tlapse_file" .
    valid_radtypes+=("$file")
  else
    echo "WARNING: Missing file $ncfile, skipping $file"
  fi
done
radtypes="${valid_radtypes[*]}"
# Final combined types
obstypes="$convtypes $radtypes"
bctypes="${radtypes}"

for file in ${bctypes}; do
  ${NLN} ${OBSIODA_DIR}/satbias_${file}_t${cyc}z.nc .
  ${NLN} ${OBSIODA_DIR}/satbias_${file}_t${cyc}z_cov.nc .
done
mkdir ${DATA}/bc #Create bc for output

# Create mosaic files
mkdir ${DATA}/INPUT
cd ${DATA}/INPUT
if [ ${nest_grids} -ge 2 ]; then
  ${NCP} ${WORKhafs}/intercom/atm_prep/grid/${CASE}/${CASE}_grid.tile8.halo3.nc .
  ${NCP} ${EXEChafs}/hafs_utils_make_solo_mosaic.x .
  ${EXEChafs}/hafs_utils_make_solo_mosaic.x --num_tiles 1 --dir ${WORKhafs}/intercom/atm_prep/grid/${CASE} --mosaic ${CASE}_mosaic_bkg --tile_file ${CASE}_grid.tile8.halo3.nc
else
  ${NCP} ${WORKhafs}/intercom/atm_prep/grid/${CASE}/${CASE}_grid.tile7.halo3.nc .
  ${NCP} ${EXEChafs}/hafs_utils_make_solo_mosaic.x .
  ${EXEChafs}/hafs_utils_make_solo_mosaic.x --num_tiles 1 --dir ${WORKhafs}/intercom/atm_prep/grid/${CASE} --mosaic ${CASE}_mosaic_bkg --tile_file ${CASE}_grid.tile7.halo3.nc
fi
if [ -d ${WORKhafs}/intercom/atm_prep_ens/grid_ens ]; then
  ${NCP} ${WORKhafs}/intercom/atm_prep_ens/grid_ens/${CASE}/${CASE}_grid.tile7.halo3.nc ${CASE}_grid_ens.tile7.halo3.nc
  ${NCP} ${WORKhafs}/intercom/atm_prep_ens/grid_ens/${CASE}/${CASE}_grid.tile7.halo3.nc ${WORKhafs}/intercom/atm_prep_ens/grid_ens/${CASE}/${CASE}_grid_ens.tile7.halo3.nc
  ${EXEChafs}/hafs_utils_make_solo_mosaic.x --num_tiles 1 --dir ${WORKhafs}/intercom/atm_prep_ens/grid_ens/${CASE} --mosaic ${CASE}_mosaic_ens --tile_file ${CASE}_grid_ens.tile7.halo3.nc
else
  ${NCP} ${CASE}_mosaic_bkg.nc ${CASE}_mosaic_ens.nc
fi
#----------------------------------------------
# Prepare yaml
#----------------------------------------------
export jcb_yaml_dir=${PARMjedi}/jcb-hdas/test/client_integration
cd ${DATA}
mkdir ${DATA}/hofx #Create hofx for diagfile output
sed -e "s|_TARGET_YAML_|jedi.yaml|g" ${jcb_yaml_dir}/run.py > run_jedi.py
export ALGORITHM="enkf3d"
export ALGORITHM_COV=${ALGORITHM}
sed -e "s|_ALGORITHM_|${ALGORITHM}|g" \
    -e "s|_ALGORITHMCOV_|${ALGORITHM_COV}|g" \
    ${jcb_yaml_dir}/hdas-atmosphere-templates.yaml > hdas-atmosphere-templates.yaml.tmp
sed -e "s|_INITIALDATE_|${yrtm03}-${mntm03}-${dytm03}T${hhtm03}:00:00Z|g" \
    -e "s|_ANALYSISDATE_|${yr}-${mn}-${dy}T${hh}:00:00Z|g" \
    -e "s|_ENDDATE_|${yrtp03}-${mntp03}-${dytp03}T${hhtp03}:00:00Z|g" \
    -e "s|_HH_|${cyc}|g" \
    -e "s|_ENS_SIZE_|${ENS_SIZE}|g" \
    -e "s|_LAYOUTX_|${layoutx_enkf}|g" \
    -e "s|_LAYOUTY_|${layouty_enkf}|g" \
    -e "s|_LOC_H_|${loc_h}|g" \
    -e "s|_LOC_V_|${loc_v}|g" \
    -e "s|_POOL_SIZE_|${TOTAL_TASKS_tmp}|g" \
    -e "s|_MIN_LAT_|${MIN_LAT}|g" \
    -e "s|_MAX_LAT_|${MAX_LAT}|g" \
    -e "s|_MIN_LON_|${MIN_LON}|g" \
    -e "s|_MAX_LON_|${MAX_LON}|g" \
    -e "s|_NPX_|${npx_ens}|g" \
    -e "s|_NPY_|${npy_ens}|g" \
    -e "s|_NPZ_|${npz}|g" \
    -e "s|_FV3_AKBK_FILE_|${FV3_AKBK_FILE}|g" \
    -e "s|_FV3_AKBK_ENS_FILE_|${FV3_AKBK_ENS_FILE_BUMP}|g" \
    -e "s|_YYMODD6_|${yr}${mn}${dy}|g" \
    -e "s|_HH6_|${hh}|g" \
    -e "s|_YYMODD3_|${yrtm03}${mntm03}${dytm03}|g" \
    -e "s|_HH3_|${hhtm03}|g" \
    -e "s|_YYMODD9_|${yrtp03}${mntp03}${dytp03}|g" \
    -e "s|_HH9_|${hhtp03}|g" \
    -e "s|_NESTTILESTRNC_|${neststr}${tilestr}.nc|g" \
    -e "s|_NESTTILESTRSFC_|${nesttilestr}.nc|g" \
    -e "s|_INPUT_HAFS_ENS_NML_|${INPUT_HAFS_ENS_NML}|g" \
    -e "s|_INPUT_HAFS_NML_|${INPUT_HAFS_NML}|g" \
    -e "s|_DISTRIBUTION_|Halo|g" \
    ./hdas-atmosphere-templates.yaml.tmp > hdas-atmosphere-templates.yaml
# Special treatment if using GFDL MP (instead of Thompson MP)
if [ ${imp_physics:-11} = 11 ]; then
  sed -i -e "s/,cloud_ice_number_concentration,rain_number_concentration,/,/g" \
         -e "s/thompson/none/g" hdas-atmosphere-templates.yaml
fi
for obstype in ${obstypes}; do
  echo "- ${obstype}" >> hdas-atmosphere-templates.yaml
done
for obstype in ${obstypes}; do
  echo "iuse_${obstype}: accept" >> hdas-atmosphere-templates.yaml
done
python run_jedi.py
export err=$?; err_chk

# EnKF obs diag files hofx/diag_<obstype>_t<HH>z.nc (off by default: speed)
ENKF_DIAG=${ENKF_DIAG:-NO}                      # YES: write the prior diag files
ENKF_DIAG_POSTERIOR=${ENKF_DIAG_POSTERIOR:-NO}  # YES: also the posterior H(x) (oman)
ENKF_DIAG_RADIANCE=${ENKF_DIAG_RADIANCE:-NO}    # YES: radiance diags too (very slow)
ENKF_DIAG_MULTIFILE=${ENKF_DIAG_MULTIFILE:-YES} # YES: one diag file per io-pool task
if [ "${ENKF_DIAG}" != YES ]; then
  sed -i '/obsdataout:/{N;N;N;N;N;d}' jedi.yaml #Removing the obsdataout for speedup
else
  # Each diag file holds ~620 H(x) groups (40 members plus the 13x40 GETKF modulated
  # members hofxm0_*); radiance files take >1 h each to write, so skip them by default.
  if [ "${ENKF_DIAG_RADIANCE}" != YES ]; then
    sed -i '/obsdataout:/{N;N;N;N;N;/obsfile: hofx\/diag_radiance_/d}' jedi.yaml
  fi
  # One file per io-pool task (diag_<obstype>_t<HH>z_NNNN.nc) instead of a parallel-HDF5
  # write of one shared file, which is very slow with ~620 groups per file
  if [ "${ENKF_DIAG_MULTIFILE}" = YES ]; then
    sed -i 's/write multiple files: false/write multiple files: true/' jedi.yaml
  fi
  if [ "${ENKF_DIAG_POSTERIOR}" = YES ]; then
    sed -i 's/do posterior observer: false/do posterior observer: true/' jedi.yaml
  fi
fi

#-------------------------------------------------------------------
# Link the executable and run the analysis
#-------------------------------------------------------------------
${NCP} -p ${ANALYSISEXEC} ./hafs_jedi_enkf.x
${SOURCE_PREP_STEP}
${APRUNC} ./hafs_jedi_enkf.x jedi.yaml jedi.out
export err=$?; err_chk
rm jedi.out.*
cat ./jedi.out > ${DASOUT}

# Postprocess each member independently. The serial ua_update_u action
# must be called directly under CFP/mpiserial (no nested MPI launcher).
# Select the HAFS datool implementation.
source "${USHhafs:-${HOMEhafs}/ush}/hafs_datool_backend.sh.inc" || exit $?
if [ "${datool_backend}" = python ]; then
  export PYTHONPATH=${DATOOL_PY_DIR}${PYTHONPATH:+:${PYTHONPATH}}
fi
export -f hafs_datool_ua_update_u
export NCKS=${NCKS:-ncks}
export OMP_NUM_THREADS=1
export MKL_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export FV3_AKBK_ENS_FILE USHhafs
process_member() {
  memout="$1"
  echo "[${memout}] Processing"
  mkdir -p ${RESTARTens_anl}/${memout} || return 1
  ${NCP} $DATA/output/${memout}/${PDY}.${cyc}0000.coupler.res ${RESTARTens_anl}/${memout}/${FV3_CPLR_ENS_FILE} || return 1

  # Regenerate FV3 D-grid winds from the JEDI A-grid analysis.
  local core_in="${DATA}/output/${memout}/${PDY}.${cyc}0000.fv_core.res.nc"
  local core_out="${RESTARTens_anl}/${memout}/${FV3_CORE_ENS_FILE}"
  local core_tmp="${core_out}.tmp"
  local grid="${COMOLD}/${old_out_prefix}.RESTART_ens/${memout}/grid_spec.nc"
  local log="${DATA}/log_datool_${memout}"
  local header

  rm -f "${core_tmp}" || return 1

  hafs_datool_ua_update_u "${grid}" "${core_in}" "${core_tmp}" \
     > "${log}" 2>&1 || return 1

  # Verify that all required wind variables exist.
  header=$(ncdump -h "${core_tmp}") || return 1
  for wind in u v ua va; do
    grep -Eq "^[[:space:]]*(float|double)[[:space:]]+${wind}[[:space:]]*\(" <<< "${header}" || return 1
  done

  # Synchronize analyzed PS and DELP when PS is
  # used as the EnKF increment variable.
  python "${USHhafs}/offline_update_delp.py" \
    --sfc_inc "${DATA}/increment/${memout}/Inc6.sfc_data.nc" \
    --core_inc "${DATA}/increment/${memout}/Inc6.fv_core.res.nc" \
    --akbk "${COMOLD}/${old_out_prefix}.RESTART_ens/${memout}/${FV3_AKBK_ENS_FILE}" \
    --rst_file "${core_tmp}" \
    >> "${log}" 2>&1 || return 1

  mv -f "${core_tmp}" "${core_out}" || return 1

  ${NCP} $DATA/output/${memout}/${PDY}.${cyc}0000.fv_tracer.res.nc ${RESTARTens_anl}/${memout}/${FV3_TRCR_ENS_FILE} || return 1

  # Restore background SGS TKE, as in exhafs_atm_analysis.sh.
  "${NCKS}" -A -C -v sgs_tke \
    "${COMOLD}/${old_out_prefix}.RESTART_ens/${memout}/${FV3_TRCR_ENS_FILE}" \
    "${RESTARTens_anl}/${memout}/${FV3_TRCR_ENS_FILE}" || return 1

  ${NCP} $DATA/output/${memout}/${PDY}.${cyc}0000.fv_srf_wnd.res.nc ${RESTARTens_anl}/${memout}/${FV3_SFCW_ENS_FILE} || return 1
  ${NCP} $DATA/output/${memout}/${PDY}.${cyc}0000.sfc_data.nc ${RESTARTens_anl}/${memout}/analysis.${FV3_SFCD_ENS_FILE} || return 1
  ${NCP} ${COMOLD}/${old_out_prefix}.RESTART_ens/${memout}/${FV3_SFCD_ENS_FILE} ${RESTARTens_anl}/${memout}/${FV3_SFCD_ENS_FILE} || return 1

  touch "${DATA}/.enkf_member_${memout}.done" || return 1
  echo "[${memout}] Done"
}

${NCP} ${COMOLD}/${old_out_prefix}.RESTART_ens/mem001/atmos_static.nc .
${NCP} ${COMOLD}/${old_out_prefix}.RESTART_ens/mem001/grid_spec.nc .
${NCP} ${COMOLD}/${old_out_prefix}.RESTART_ens/mem001/oro_data.nc .
export -f process_member
export NCP DATA PDY cyc COMOLD old_out_prefix RESTARTens_anl
export FV3_CPLR_ENS_FILE FV3_CORE_ENS_FILE FV3_TRCR_ENS_FILE FV3_SFCW_ENS_FILE FV3_SFCD_ENS_FILE
# Use the Slurm allocation when available. Otherwise estimate nodes from
# the HAFS task layout, counting a partially filled last node.
post_nodes=${SLURM_JOB_NUM_NODES:-${SLURM_NNODES:-}}
if [ -z "$post_nodes" ]; then
  [[ ${TOTAL_TASKS:-} =~ ^[1-9][0-9]*$ && ${NCTSK:-} =~ ^[1-9][0-9]*$ ]] || {
    echo "FATAL ERROR: invalid TOTAL_TASKS or NCTSK for EnKF restart preparation" >&2
    exit 1
  }
  post_nodes=$(( (TOTAL_TASKS + NCTSK - 1) / NCTSK ))
fi

# ENKF_POST_NPROC can lower the concurrency limit for a busy filesystem.
workers=${ENKF_POST_NPROC:-$post_nodes}
for count in "$post_nodes" "$workers" "$n_ens_fv3sar"; do
  [[ $count =~ ^[1-9][0-9]*$ ]] && [ "$count" -gt 0 ] || {
    echo "FATAL ERROR: invalid EnKF postprocessing count '$count'" >&2
    exit 1
  }
done
workers=$((workers < post_nodes ? workers : post_nodes))
workers=$((workers < n_ens_fv3sar ? workers : n_ens_fv3sar))
echo "EnKF restart preparation: $n_ens_fv3sar members, $post_nodes nodes, $workers workers"

# Queue one command per member. Limit concurrent work at launch.
rm -f cmdfile || exit 1
for mem in $(seq 1 "$n_ens_fv3sar"); do
  memout=$(printf "mem%03d" "$mem")
  rm -f "${DATA}/.enkf_member_${memout}.done" || exit 1
  echo "bash -c 'process_member ${memout}'" || exit 1
done > cmdfile || exit 1
chmod +x cmdfile || exit 1

launcher=${APRUNC%% *}
if [ "$USE_CFP" = YES ]; then
  $APRUNCFP -n "$workers" cfp ./cmdfile
elif [ "${launcher##*/}" = srun ]; then
  # Request one rank per selected node for this step only.
  "$launcher" -l -N "$workers" -n "$workers" --ntasks-per-node=1 \
    --cpus-per-task=1 --cpu-bind=verbose,cores --distribution=block:block \
    ${MPISERIAL} -m cmdfile
else
  ${APRUNC} -np "$workers" ${MPISERIAL} -m cmdfile
fi

export err=$?; err_chk
# Do not allow recenter to start with incomplete member postprocessing.
for mem in $(seq 1 ${n_ens_fv3sar}); do
  memout=$(printf "mem%03d" "$mem")
  if [ ! -f "${DATA}/.enkf_member_${memout}.done" ]; then
    echo "FATAL ERROR: EnKF restart preparation failed for ${memout}"
    exit 1
  fi
done

# Store the obs diag files (after the members, so they never hold up the analysis):
# radiance in RADSTAT, the others in CNVSTAT. The diag files are sparse (GBs apparent,
# MBs of data), and tar --sparse writes corrupt archives for them on Lustre (tar 1.34).
# So each file is first rewritten dense with nccopy (lossless, ~2 s per file, run in
# parallel), and the dense copies are tarred without --sparse, keeping the hofx/ names.
if [ "${ENKF_DIAG}" = YES ]; then
  rm -rf diag_dense; mkdir -p diag_dense/hofx
  ls hofx/diag_*_t${cyc}z*.nc 2>/dev/null | \
    xargs -r -P ${ENKF_DIAG_NPROC:-48} -I{} sh -c \
    'nccopy -k nc4 {} diag_dense/{} 2>/dev/null || { echo "WARNING: nccopy failed for {}, copying it"; cp {} diag_dense/{}; }'
  for stat in rad cnv; do
    if [ ${stat} = rad ]; then
      types=${radtypes}; tarfile=${RADSTAT}
    else
      types=${convtypes}; tarfile=${CNVSTAT}
    fi
    files=""
    for file in ${types}; do
      for file0 in diag_dense/hofx/diag_${file}_t${cyc}z*.nc; do
        [ -e "${file0}" ] && files="${files} ${file0#diag_dense/}"
      done
    done
    if [ -n "${files}" ]; then
      rm -f "${tarfile}"
      tar -cvf "${tarfile}" -C diag_dense ${files}
    fi
  done
fi
