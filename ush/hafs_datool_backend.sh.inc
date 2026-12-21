# Shared datool backend selection. Load MPI/Python environments separately
# in tasks that need them; do not alter the JEDI or GSI module environment.
export datool_backend=${datool_backend:-python}
case "${datool_backend}" in
  python)
    export DATOOL_PY_DIR=${DATOOL_PY_DIR:-${HOMEhafs}/sorc/hafs_tools.fd/sorc}
    export DATOOL_PY=${DATOOL_PY:-"python -u -m hafs_datool_py"}
    ;;
  executable)
    export DATOOL=${DATOOL:-${EXEChafs}/hafs_tools_datool.x}
    if [ ! -x "${DATOOL}" ]; then
      echo "FATAL ERROR: missing executable ${DATOOL}" >&2
      exit 1
    fi
    ;;
  *)
    echo "FATAL ERROR: unsupported datool_backend=${datool_backend}; expected python or executable" >&2
    exit 1
    ;;
esac
echo "HAFS datool_backend=${datool_backend}"

# Both implementations update their input in place when D-grid winds exist;
# otherwise they create --out_file. Preserve the input in either backend.
# Optional fourth argument: serial launcher (deterministic analysis only).
# Under CFP/mpiserial, omit it: these actions are serial, with no nested MPI.
hafs_datool_ua_update_u() {
  local grid="$1" input="$2" output="$3" launcher="${4:-}"
  local hdr wind infile="$2" log
  local has_u=0 has_v=0

  if [ "${input}" = "${output}" ] || [ "${input}" -ef "${output}" ]; then
    echo "FATAL ERROR: wind converter requires distinct input and output files" >&2
    return 1
  fi
  hdr=$(ncdump -h "${input}") || return 1
  for wind in ua va; do
    grep -Eq "^[[:space:]]*(float|double)[[:space:]]+${wind}[[:space:]]*\(" <<< "${hdr}" || return 1
  done
  if grep -Eq '^[[:space:]]*(float|double)[[:space:]]+u[[:space:]]*\(' <<< "${hdr}"; then has_u=1; fi
  if grep -Eq '^[[:space:]]*(float|double)[[:space:]]+v[[:space:]]*\(' <<< "${hdr}"; then has_v=1; fi
  if [ "${has_u}" -ne "${has_v}" ]; then
    echo "FATAL ERROR: incomplete D-grid wind pair in ${input}" >&2
    return 1
  fi

  # Never accept an output left by an earlier run.
  rm -f "${output}" || return 1
  if [ "${has_u}" -eq 1 ]; then
    ${NCP:-cp} "${input}" "${output}" || return 1
    infile="${output}"
  fi

  # Launcher and DATOOL_PY are HAFS command strings (possibly multiple words).
  if [ "${datool_backend}" = python ]; then
    ${launcher} ${DATOOL_PY} ua_update_u --in_grid "${grid}" \
      --in_file "${infile}" --out_file "${output}" || return 1
  else
    # The native tool has some STOP paths that can return status zero.
    # Its normal completion banner and output header must both be present.
    if ! log=$(${launcher} "${DATOOL}" ua_update_u --in_grid="${grid}" \
      --in_file="${infile}" --out_file="${output}" 2>&1); then
      printf '%s\n' "${log}"
      return 1
    fi
    printf '%s\n' "${log}"
    grep -Fq '=== finished ua_update_u' <<< "${log}" || return 1
  fi

  hdr=$(ncdump -h "${output}") || return 1
  for wind in u v ua va; do
    grep -Eq "^[[:space:]]*(float|double)[[:space:]]+${wind}[[:space:]]*\(" <<< "${hdr}" || return 1
  done
}
