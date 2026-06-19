#!/usr/bin/env bash
set -euo pipefail

cable_name="${1:-USB Debugger A}"
programmer_cli_bin="${PROGRAMMER_CLI:-programmer_cli}"

"$programmer_cli_bin" --scan-cables 2>/dev/null | awk -v cable_name="$cable_name" '
    $0 ~ cable_name {
        for (i = 1; i <= NF; i++) {
            if ($i ~ /location:[0-9]+/) {
                sub(/^.*location:/, "", $i)
                sub(/[^0-9].*$/, "", $i)
                if ($i != "") print $i
                exit
            }
        }
    }
' || true
