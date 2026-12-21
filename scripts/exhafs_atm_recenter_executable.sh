#!/bin/sh
# Executable backend for ensemble mean/recenter on the current HAFS restart
# workflow. The previous-cycle forecast is used for the mean and as a
# complete restart template; recentering reads the current EnKF analyses.
set -xe -o pipefail
export nens=${ENS_SIZE:-40}
export ldo_enscalc_option=${ldo_enscalc_option:-1}
CDATE=${CDATE:-${YMDH}}
stamp="${CDATE:0:8}.${CDATE:8:2}0000"
export RESTARTens_inp=${COMOLD}/${old_out_prefix}.RESTART_ens
export RESTARTens_anl=${WORKhafs}/intercom/RESTART_analysis_ens
export ANALYSIS_MODEL=${ANALYSIS_MODEL:-JEDI}

# Keep the forecast/template directory distinct from the actual input.
# Option 1 reads the background; option 2 MUST read the current EnKF analysis.
export RESTARTens_src=${RESTARTens_inp}
case "${ldo_enscalc_option}" in
  1) ;;
  2)
    export RESTARTens_src=${RESTARTens_anl}
    if [[ "${ANALYSIS_MODEL^^}" == JEDI ]]; then
      export RESTARTens_src=${RESTARTens_jedi_src:-${RESTARTens_anl}}
    fi
    ;;
  *)
    echo "FATAL ERROR: unsupported ldo_enscalc_option=${ldo_enscalc_option}" >&2
    exit 1
    ;;
esac
echo "Ensemble calculation option: ${ldo_enscalc_option}"
echo "Ensemble background/template: ${RESTARTens_inp}"
echo "Ensemble input source: ${RESTARTens_src}"
export GRID_RATIO_ENS=${GRID_RATIO_ENS:-1}
DATOOL=${DATOOL:-${EXEChafs}/hafs_tools_datool.x}
RECENTEREXEC=${RECENTEREXEC:-${EXEChafs}/hafs_tools_enmean_recenter.x}
# Optional MPI-launch override for this executable alone (must fit allocation).
RECENTER_APRUN=${RECENTER_APRUN:-${APRUNC}}
export NCKS=${NCKS:-ncks}
export OMP_NUM_THREADS=1 MKL_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1

if [ ! -x "${RECENTEREXEC}" ]; then
  echo "FATAL ERROR: missing ${RECENTEREXEC}"
  exit 1
fi
if [ ! -d "${RESTARTens_inp}" ]; then
  if [ "${ldo_enscalc_option}" -eq 1 ]; then
    echo "WARNING: no previous-cycle ensemble; skipping"
    exit 0
  fi
  echo "FATAL ERROR: missing ensemble background/template directory: ${RESTARTens_inp}" >&2
  exit 1
fi
if [ "${ldo_enscalc_option}" -eq 2 ]; then
  if [ ! -d "${RESTARTens_src}" ]; then
    echo "FATAL ERROR: missing current EnKF analysis directory: ${RESTARTens_src}" >&2
    exit 1
  fi
  if [[ "${RESTARTens_src}" -ef "${RESTARTens_inp}" ]]; then
    echo "FATAL ERROR: recenter input resolves to the background ensemble: ${RESTARTens_src}" >&2
    exit 1
  fi
fi
DATA=${DATA:-${WORKhafs}/enkf_mean}
mkdir -p "${DATA}" "${RESTARTens_anl}"
cd "${DATA}"
# Isolate the legacy file-name convention and guard against stale rerun files.
stage=$(mktemp -d "${DATA}/fortran_recenter.XXXXXX")
cd "${stage}"

core="${stamp}.fv_core.res.tile1.nc"
tracer="${stamp}.fv_tracer.res.tile1.nc"
sfc="${stamp}.sfc_data.nc"
static_files="${stamp}.coupler.res ${stamp}.fv_core.res.nc
              ${stamp}.fv_srf_wnd.res.tile1.nc grid_spec.nc oro_data.nc atmos_static.nc"

nc_vars="ice_nc rain_nc"
if [ "${imp_physics:-11}" = 11 ]; then nc_vars=""; fi
dyn_vars="W DZ T delp ua va"
trc_vars="sphum liq_wat ice_wat rainwat snowwat graupel ${nc_vars} o3mr"
sfc_vars="t2m q2m f10m tsfc tsfcl emis_ice emis_lnd"

# Fortran performs independent parallel NetCDF writes into these templates.
# Remove compression from mutable files; leave the original restarts intact.
decompress() { "${NCKS}" -4 -L 0 -O "$1" "$2"; }

# Read the current EnKF analysis, never forecast perturbations for analyzed
# fields. Complete analysis files can be staged directly. For partial JEDI
# restarts, use the background only to supply fields omitted by the analysis.
# Missing mandatory analyzed fields are fatal, not an implicit substitution.
stage_input() {
  local bg="$1" anl="$2" dst="$3" vars="$4" required="$5"
  local hdr bg_hdr var csv="" missing=""
  if [ ! -s "${bg}" ] || [ ! -s "${anl}" ]; then
    echo "FATAL ERROR: missing or empty member input: ${anl} or ${bg}" >&2
    return 1
  fi
  if [[ "${anl}" -ef "${bg}" ]]; then
    echo "FATAL ERROR: EnKF analysis resolves to background: ${anl}" >&2
    return 1
  fi
  hdr=$(ncdump -h "${anl}") || return 1
  for var in ${vars}; do
    if grep -Eq "^[[:space:]]*(float|double)[[:space:]]+${var}[[:space:]]*\(" <<< "${hdr}"; then
      csv="${csv:+${csv},}${var}"
    else
      if [[ " ${required} " == *" ${var} "* ]]; then
        echo "FATAL ERROR: required analyzed variable ${var} missing from ${anl}" >&2
        return 1
      fi
      missing="${missing:+${missing} }${var}"
    fi
  done
  if [ -z "${missing}" ]; then
    echo "RECENTER INPUT: ${anl} -> ${dst} (current analysis)"
    decompress "${anl}" "${dst}" || return 1
  else
    bg_hdr=$(ncdump -h "${bg}") || return 1
    for var in ${missing}; do
      if ! grep -Eq "^[[:space:]]*(float|double)[[:space:]]+${var}[[:space:]]*\(" <<< "${bg_hdr}"; then
        echo "FATAL ERROR: ${var} missing from both ${anl} and ${bg}" >&2
        return 1
      fi
    done
    echo "RECENTER INPUT: ${anl} -> ${dst} (analysis fields: ${csv})"
    echo "RECENTER BACKGROUND fallback: ${bg} (omitted fields: ${missing})"
    decompress "${bg}" "${dst}" || return 1
    if [ -n "${csv}" ]; then
      "${NCKS}" -A -C -v "${csv}" "${anl}" "${dst}" || return 1
    fi
  fi
}

# Generate the exact legacy namelist, with a variable list that depends
# on the operation and microphysics. No changes to the shared template.
write_nml() {
  local mean="$1" recenter="$2" dv="$3" tv="$4" sv="$5"
  local nd nt ns
  nd=$(wc -w <<< "${dv}")
  nt=$(wc -w <<< "${tv}")
  ns=$(wc -w <<< "${sv}")
  cat > hafs_mean_recenter.nml <<EOF
&setup
  fv3_io_layout_y=1,
  ens_size=${nens},
  filebase='fv3sar_tile1',
  filetail(1)='dynvar',
  filetail(2)='tracer',
  filetail(3)='sfcvar',
  numvar(1)=${nd},
  numvar(2)=${nt},
  numvar(3)=${ns},
  varlist(1)='${dv}',
  varlist(2)='${tv}',
  varlist(3)='${sv}',
  l_write_mean=${mean},
  l_recenter=${recenter},
/
EOF
}

run_mean_recenter() {
  local log="$1"
  ${RECENTER_APRUN} "${RECENTEREXEC}" 2>&1 | tee "${DATA}/${log}"
  # Some legacy Fortran error paths STOP without a nonzero shell status.
  grep -q 'RRFS ENS MEAN and RECENTER SUCCESS' "${DATA}/${log}"
}

# Preserve the branch's CFP/mpiserial execution style. Worker functions
# are independent serial NetCDF jobs, never nested MPI launches.
run_cmdfile() {
  local cmdfile="$1" ncmd ncmd_max
  chmod +x "${cmdfile}"
  ncmd=$(wc -l < "${cmdfile}")
  [ "${ncmd}" -gt 0 ] || return 0
  ncmd_max=$((ncmd < TOTAL_TASKS ? ncmd : TOTAL_TASKS))
  if [ "${USE_CFP:-NO}" = YES ]; then
    ${APRUNCFP} -n "${ncmd_max}" cfp "${cmdfile}"
  else
    ${APRUNC} "${MPISERIAL:-${EXEChafs}/hafs_tools_mpiserial.x}" -m "${cmdfile}"
  fi
}

copy_static() {
  local src="$1" dst="$2" f
  mkdir -p "${dst}"
  for f in ${static_files}; do
    ${NCP} "${src}/${f}" "${dst}/"
  done
}

if [ "${ldo_enscalc_option}" -eq 1 ]; then
  # The ensemble forecast mean (including D-grid winds and surface variables).
  # Only the mean output templates need to be writable/uncompressed.
  decompress "${RESTARTens_src}/mem001/${core}" fv3sar_tile1_dynvar
  decompress "${RESTARTens_src}/mem001/${tracer}" fv3sar_tile1_tracer
  decompress "${RESTARTens_src}/mem001/${sfc}" fv3sar_tile1_sfcvar
  for mem in $(seq -f 'mem%03g' 1 "${nens}"); do
    ln -s "${RESTARTens_src}/${mem}/${core}" "fv3sar_tile1_${mem}_dynvar"
    ln -s "${RESTARTens_src}/${mem}/${tracer}" "fv3sar_tile1_${mem}_tracer"
    ln -s "${RESTARTens_src}/${mem}/${sfc}" "fv3sar_tile1_${mem}_sfcvar"
    test -s "fv3sar_tile1_${mem}_dynvar"
    test -s "fv3sar_tile1_${mem}_tracer"
    test -s "fv3sar_tile1_${mem}_sfcvar"
  done
  write_nml .true. .false. "u v ${dyn_vars} phis" "${trc_vars} sgs_tke" "${sfc_vars}"
  run_mean_recenter enmean_recenter.log
  mean_dir="${RESTARTens_anl}/ensmean"
  copy_static "${RESTARTens_src}/mem001" "${mean_dir}"
  ${NCP} fv3sar_tile1_dynvar "${mean_dir}/${core}"
  ${NCP} fv3sar_tile1_tracer "${mean_dir}/${tracer}"
  ${NCP} fv3sar_tile1_sfcvar "${mean_dir}/${sfc}"

elif [ "${ldo_enscalc_option}" -eq 2 ]; then
  # Recenter the *current* ensemble analysis anomalies, not forecast anomalies.
  # GSI's native restart winds are included; JEDI D-grid winds are regenerated
  # from the recentered A-grid winds afterward.
  required_dyn_vars="T delp ua va"
  required_trc_vars="sphum"
  if [ "${ANALYSIS_MODEL^^}" != JEDI ]; then
    dyn_vars="u v ${dyn_vars}"
    required_dyn_vars="T delp u v ua va"
  fi
  anl_dir="${WORKhafs}/intercom/RESTART_analysis"
  for kind in dynvar tracer; do
    if [ "${kind}" = dynvar ]; then fname="${core}"; else fname="${tracer}"; fi
    test -s "${anl_dir}/${fname}"
    test -s "${RESTARTens_inp}/mem001/${fname}"
    if [ "${GRID_RATIO_ENS}" -eq 1 ]; then
      decompress "${anl_dir}/${fname}" "control_${kind}"
    else
      decompress "${RESTARTens_inp}/mem001/${fname}" "control_${kind}"
      ${APRUNS} "${DATOOL}" remap --in_grid="${anl_dir}/grid_spec.nc" \
        --out_grid="${RESTARTens_inp}/mem001/grid_spec.nc" \
        --in_file="${anl_dir}/${fname}" --out_file="control_${kind}"
    fi
  done

  export core tracer dyn_vars trc_vars required_dyn_vars required_trc_vars
  export -f decompress stage_input
  prepare_member() {
    local mem="$1"
    local bg="${RESTARTens_inp}/${mem}" anl="${RESTARTens_src}/${mem}"
    echo "RECENTER MEMBER ${mem}: ${anl}"
    stage_input "${bg}/${core}" "${anl}/${core}" "fv3sar_tile1_${mem}_dynvar" "${dyn_vars}" "${required_dyn_vars}" || return 1
    stage_input "${bg}/${tracer}" "${anl}/${tracer}" "fv3sar_tile1_${mem}_tracer" "${trc_vars}" "${required_trc_vars}" || return 1
    # Outputs start from the full background; overwrite selected fields only.
    decompress "${bg}/${core}" "rec_fv3sar_tile1_${mem}_dynvar" || return 1
    decompress "${bg}/${tracer}" "rec_fv3sar_tile1_${mem}_tracer" || return 1
    touch ".prepared_${mem}"
  }
  export -f prepare_member
  : > cmdfile_prepare
  for mem in $(seq -f 'mem%03g' 1 "${nens}"); do
    echo "bash -c 'prepare_member ${mem}'" >> cmdfile_prepare
  done
  run_cmdfile cmdfile_prepare
  for mem in $(seq -f 'mem%03g' 1 "${nens}"); do test -f ".prepared_${mem}"; done

  write_nml .false. .true. "${dyn_vars}" "${trc_vars}" ""
  run_mean_recenter enmean_recenter.log

  # Compute a true mean of the recentered (and clipped) members.  The old
  # executable computes its mean *before* recentering, so use another pass.
  if [ "${ANALYSIS_MODEL^^}" = JEDI ]; then
    export DATOOL
    regenerate_wind() {
      local mem="$1"
      "${DATOOL}" ua_update_u --in_grid="${RESTARTens_inp}/${mem}/grid_spec.nc" \
        --in_file="rec_fv3sar_tile1_${mem}_dynvar" || return 1
      touch ".wind_${mem}"
    }
    export -f regenerate_wind
    : > cmdfile_wind
    for mem in $(seq -f 'mem%03g' 1 "${nens}"); do
      echo "bash -c 'regenerate_wind ${mem}' > log_ua_update_u_${mem} 2>&1" >> cmdfile_wind
    done
    run_cmdfile cmdfile_wind
    for mem in $(seq -f 'mem%03g' 1 "${nens}"); do
      test -f ".wind_${mem}"
      grep -Fq '=== finished ua_update_u' "log_ua_update_u_${mem}"
    done
    dyn_vars="u v ${dyn_vars}"
  fi

  decompress rec_fv3sar_tile1_mem001_dynvar fv3sar_tile1_dynvar
  decompress rec_fv3sar_tile1_mem001_tracer fv3sar_tile1_tracer
  for mem in $(seq -f 'mem%03g' 1 "${nens}"); do
    rm -f "fv3sar_tile1_${mem}_dynvar" "fv3sar_tile1_${mem}_tracer"
    ln -s "rec_fv3sar_tile1_${mem}_dynvar" "fv3sar_tile1_${mem}_dynvar"
    ln -s "rec_fv3sar_tile1_${mem}_tracer" "fv3sar_tile1_${mem}_tracer"
  done
  write_nml .true. .false. "${dyn_vars}" "${trc_vars}" ""
  run_mean_recenter recentered_mean.log

  # Deliver only after both MPI passes and all wind updates succeeded.
  # Existing analysis members keep other files; restore required statics.
  mean_src="${RESTARTens_inp}/mem001"
  if [ "${ANALYSIS_MODEL^^}" != JEDI ]; then mean_src="${RESTARTens_anl}/ensmean"; fi
  mean_dir="${RESTARTens_anl}/anlmean"
  copy_static "${mean_src}" "${mean_dir}"
  ${NCP} fv3sar_tile1_dynvar "${mean_dir}/${core}"
  ${NCP} fv3sar_tile1_tracer "${mean_dir}/${tracer}"
  # Surface variables were not recentered. Preserve forecast mean if available.
  if [ -s "${RESTARTens_anl}/ensmean/${sfc}" ]; then
    ${NCP} "${RESTARTens_anl}/ensmean/${sfc}" "${mean_dir}/${sfc}"
  else
    ${NCP} "${RESTARTens_inp}/mem001/${sfc}" "${mean_dir}/${sfc}"
  fi
  for mem in $(seq -f 'mem%03g' 1 "${nens}"); do
    dst="${RESTARTens_anl}/${mem}"
    copy_static "${RESTARTens_inp}/${mem}" "${dst}"
    ${NCP} "rec_fv3sar_tile1_${mem}_dynvar" "${dst}/${core}"
    ${NCP} "rec_fv3sar_tile1_${mem}_tracer" "${dst}/${tracer}"
    # Current GSI EnKF may not deliver sfc_data. Match background in that case.
    if [ ! -s "${dst}/${sfc}" ]; then
      ${NCP} "${RESTARTens_inp}/${mem}/${sfc}" "${dst}/${sfc}"
    fi
  done
else
  echo "FATAL ERROR: unsupported ldo_enscalc_option=${ldo_enscalc_option}"
  exit 1
fi

echo "Executable mean/recenter completed; staging files retained in ${stage}"
