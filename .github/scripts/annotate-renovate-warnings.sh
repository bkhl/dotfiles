#!/bin/bash

# Reports the warnings and errors that Renovate wrote to LOG_FILE as annotations.

set -euo pipefail

if [[ ! -s "${LOG_FILE}" ]]; then
  echo "Renovate logged no warnings or errors."
  exit 0
fi

jq --slurp --raw-output '
  map({
    # Level 40 is WARN, 50 is ERROR and 60 is FATAL.
    level: (if .level >= 50 then "error" else "warning" end),
    message: .msg,
    # The fields not in del() are the details.
    details: (
      del(.name, .hostname, .pid, .level, .logContext, .msg, .time, .v, .repository, .branch)
      | if . == {} then null else tojson end
    )
  })
  | unique
  | .[]
  | "::\(.level) title=Renovate::"
    + ([.message, .details // empty] | join(" ") | gsub("%"; "%25") | gsub("\r"; "%0D") | gsub("\n"; "%0A"))
' "${LOG_FILE}"
