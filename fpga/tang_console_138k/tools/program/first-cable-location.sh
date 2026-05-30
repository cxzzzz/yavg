#!/usr/bin/env bash
set -euo pipefail

cable_name="${1:-USB Debugger A}"

programmer_cli --scan-cables | awk -v cable_name="$cable_name" '
    $0 ~ cable_name {
        for (i = 1; i <= NF; i++) {
            if ($i ~ /^[0-9]+$/) {
                print $i
                exit
            }
        }
    }
'
