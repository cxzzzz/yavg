#!/usr/bin/env bash
set -euo pipefail

RULE_DIR=/etc/udev/rules.d
RULE_GLOB="${RULE_DIR}/*programmer_usb.rules"

usage() {
    cat <<'EOF'
usage: ftdi-mode.sh <program|uart|status>

program  Enable Gowin udev rules and unload ftdi_sio for programmer_cli.
uart     Disable Gowin udev rules and load ftdi_sio for /dev/ttyUSB*.
status   Show rule/module/tty state.

Run program/uart with sudo. In WSL, re-attach the USB device after switching
if the mode does not take effect immediately.
EOF
}

need_root() {
    if [ "${EUID:-$(id -u)}" -ne 0 ]; then
        echo "error: this mode requires root; rerun with sudo" >&2
        exit 1
    fi
}

reload_udev() {
    udevadm control --reload-rules
    udevadm trigger || true
}

disable_rules() {
    shopt -s nullglob
    local rules=( $RULE_GLOB )
    shopt -u nullglob

    if [ "${#rules[@]}" -eq 0 ]; then
        echo "No enabled Gowin programmer udev rules found."
        return
    fi

    local rule
    for rule in "${rules[@]}"; do
        mv "$rule" "$rule.disabled"
        echo "Disabled: $rule"
    done
}

enable_rules() {
    shopt -s nullglob
    local disabled=( ${RULE_GLOB}.disabled )
    shopt -u nullglob

    if [ "${#disabled[@]}" -eq 0 ]; then
        echo "No disabled Gowin programmer udev rules found."
        return
    fi

    local file
    for file in "${disabled[@]}"; do
        mv "$file" "${file%.disabled}"
        echo "Enabled: ${file%.disabled}"
    done
}

show_status() {
    echo "Gowin programmer udev rules:"
    shopt -s nullglob
    local files=( ${RULE_GLOB} ${RULE_GLOB}.disabled )
    shopt -u nullglob
    if [ "${#files[@]}" -eq 0 ]; then
        echo "  none found"
    else
        local file
        for file in "${files[@]}"; do
            echo "  $file"
        done
    fi

    echo
    echo "Loaded FTDI modules:"
    if lsmod | grep -E '^(ftdi_sio|usbserial)\b'; then
        true
    else
        echo "  none"
    fi

    echo
    echo "TTY devices:"
    shopt -s nullglob
    local ttys=( /dev/ttyUSB* /dev/ttyACM* )
    shopt -u nullglob
    if [ "${#ttys[@]}" -eq 0 ]; then
        echo "  none"
    else
        local tty
        for tty in "${ttys[@]}"; do
            echo "  $tty"
        done
    fi
}

mode="${1:-}"

case "$mode" in
    program)
        need_root
        enable_rules
        reload_udev
        modprobe -r ftdi_sio 2>/dev/null || true
        modprobe -r usbserial 2>/dev/null || true
        echo "Switched to program mode."
        ;;
    uart)
        need_root
        disable_rules
        reload_udev
        modprobe ftdi_sio
        echo "Switched to UART mode."
        ;;
    status)
        show_status
        ;;
    -h|--help|help)
        usage
        ;;
    *)
        usage >&2
        exit 2
        ;;
esac
