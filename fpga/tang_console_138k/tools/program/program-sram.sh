#!/usr/bin/env bash
set -euo pipefail

if [ "$#" -lt 1 ]; then
    printf 'usage: %s <bitstream.fs> [device] [frequency] [cable_index]\n' "$0" >&2
    exit 2
fi

fs_file="$1"
device="${2:-GW5AST-138B}"
frequency="${3:-2.5MHz}"
cable_index="${4:-4}"
cable_name="${CABLE_NAME:-USB Debugger A}"
location="${LOCATION:-}"
programmer_cli_bin="${PROGRAMMER_CLI:-programmer_cli}"

if [ ! -f "$fs_file" ]; then
    printf 'Bitstream not found: %s\n' "$fs_file" >&2
    exit 1
fi

if [ -z "$location" ]; then
    script_dir="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"
    location="$(PROGRAMMER_CLI="$programmer_cli_bin" "$script_dir/first-cable-location.sh" "$cable_name")"
fi


if [ -z "$location" ]; then
    printf 'No cable location found for %s\n' "$cable_name" >&2
    exit 1
fi


printf 'Using %s at USB location %s\n' "$cable_name" "$location"
"$programmer_cli_bin" \
    --device "$device" \
    --run 2 \
    --fsFile "$fs_file" \
    --freq "$frequency" \
    --cable-index "$cable_index" \
    --location "$location"
