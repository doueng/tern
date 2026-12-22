#!/usr/bin/env bash
# Pointer selection in varv's Inbox on a headless segel (inbox_select_e2e.clj).
# SEGEL, KAJ_BIN and TERN_BIN pick the binaries (segel and kaj on PATH, rel/tern).
set -uo pipefail
here=$(cd "$(dirname "$(readlink -f "$0")")" && pwd)
scratch=$(mktemp -d -t tern-inbox-select.XXXXXX)
trap 'rm -rf "$scratch"' EXIT
unset WAYLAND_DISPLAY SEGEL_SOCKET SGTG2_SOCKET KAJ_SOCKET KAJ_PANE KAJ_NATIVE_FD OSC7577_TOKEN TERN_VT
export DBUS_SESSION_BUS_ADDRESS="unix:path=$scratch/no-bus"
export KAJ_BIN="${KAJ_BIN:-$(command -v kaj)}" TERN_BIN="${TERN_BIN:-$here/../../rel/tern}"
KAJ_BIN=$(readlink -f "$KAJ_BIN") TERN_BIN=$(readlink -f "$TERN_BIN")
out=$(cd "$scratch" && XDG_RUNTIME_DIR="$scratch" timeout 170 "${SEGEL:-segel}" --headless-eval "(load-file \"$here/inbox_select_e2e.clj\")" 2>&1 | tail -40)
echo "$out"
echo "$out" | grep -q '^INBOX-SELECT-E2E OK'
