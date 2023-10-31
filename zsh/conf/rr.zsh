# See https://github.com/rr-debugger/rr/wiki/Usage#environment-variables

_RR_TRACE_DIR="${HOME}/.cache/rr"
if [[ ! -d "${_RR_TRACE_DIR}" ]]; then
    mkdir -p "${_RR_TRACE_DIR}"
fi
