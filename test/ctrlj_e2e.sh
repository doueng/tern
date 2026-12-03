#!/usr/bin/env bash
# Ctrl+j and Ctrl+k move focus down and up in Tern, end to end, through the
# terminals that carry them: a real Ghostty with keys typed by wtype, and a
# Rex server's send-key, what a multiplexer or keyleader forwards. Both send
# Ctrl+j as LF (0x0a), the byte Tern used to read as Enter. A Cmd-key
# remapper such as keyway or kanata passes Ctrl+j through as it is.
#
# The Ghostty part types into whatever Wayland display it runs on, so run it
# on a throwaway headless compositor, never your desktop:
#   WAYLAND_DISPLAY=<headless sway's socket> test/ctrlj_e2e.sh rel/tern
# Without WAYLAND_DISPLAY, or without ghostty or wtype, that part is
# skipped; without rex, the Rex part is. Exits 1 on a failure.
set -euo pipefail
tern=$(realpath "${1:-rel/tern}")
d=$(mktemp -d /tmp/tern-ctrlj-e2e.XXXXXX)
mkdir -p "$d/home" "$d/cfg" "$d/run"
cat > "$d/run.sh" <<EOF
#!/bin/sh
cd "$d"
exec env HOME="$d/home" XDG_CONFIG_HOME="$d/cfg" XDG_RUNTIME_DIR="$d/run" TERN_LEADER=/dev/null TERM=xterm-256color "$tern" a.txt
EOF
chmod +x "$d/run.sh"
pids=()
cleanup() { for p in "${pids[@]}"; do kill "$p" 2>/dev/null || true; done; rm -rf "$d"; }
trap cleanup EXIT

fails=0
ran=0
check() { if [ "$2" = "$3" ]; then echo "ok   $1"; else echo "FAIL $1"; printf '  want %q\n  got  %q\n' "$2" "$3"; fails=$((fails + 1)); fi; }
files() { cat "$d/a.txt" "$d/b.txt"; echo .; }
fresh() { printf 'a1\na2\n' > "$d/a.txt"; printf 'b1\nb2\n' > "$d/b.txt"; }

# The same moves for each terminal: TEXT types text (\r is Enter, \e is
# Escape), CTRL presses Ctrl and a letter. b.txt shows on top, a.txt below.
moves() {
  local name=$1
  text $':split\r'; text $':e b.txt\r'
  ctrl j; text $'ix\e:w\r'
  check "$name: Ctrl+j in normal moves down (x into a.txt)" $'xa1\na2\nb1\nb2\n.' "$(files)"
  ctrl k; text $'iy\e:w\r'
  check "$name: Ctrl+k in normal moves up (y into b.txt)" $'xa1\na2\nyb1\nb2\n.' "$(files)"
  text i; ctrl j; text $'\e'; text $'iz\e:w\r'
  check "$name: Ctrl+j in insert moves down, typing no newline" $'zxa1\na2\nyb1\nb2\n.' "$(files)"
  text i; ctrl k; text $'\e'; text $'iw\e:w\r'
  check "$name: Ctrl+k in insert moves up" $'zxa1\na2\nwyb1\nb2\n.' "$(files)"
  text $'iq\r\e:w\r'
  check "$name: Enter still breaks the line" $'zxa1\na2\nq\nwyb1\nb2\n.' "$(files)"
  ran=$((ran + 1))
}

# Ghostty with wtype. Each wtype call uploads its own keymap, and GTK drops
# a key that comes before it has taken it: -s 300 first waits for that.
if [ -n "${WAYLAND_DISPLAY:-}" ] && command -v ghostty >/dev/null && command -v wtype >/dev/null; then
  cat > "$d/ghostty" <<'EOF'
keybind = clear
confirm-close-surface = false
gtk-single-instance = false
window-decoration = false
EOF
  text() { local s=${1//$'\e'/$'\x1b'}; wtype -s 300 -d 30 "$s"; sleep 0.4; }
  ctrl() { wtype -s 300 -M ctrl -k "$1" -m ctrl; sleep 0.4; }
  fresh
  ghostty --config-default-files=false --config-file="$d/ghostty" -e "$d/run.sh" >"$d/ghostty.log" 2>&1 &
  pids+=($!)
  sleep 3
  moves Ghostty
  kill "${pids[-1]}" 2>/dev/null || true
else
  echo 'skip Ghostty: needs WAYLAND_DISPLAY (a headless compositor), ghostty and wtype'
fi

# A throwaway Rex server with its own socket and state, never your Rex.
if command -v rex >/dev/null; then
  addr="unix://$d/run/rex.sock"
  rexenv=(env HOME="$d/home" XDG_RUNTIME_DIR="$d/run" XDG_CONFIG_HOME="$d/cfg" XDG_STATE_HOME="$d/state" REX_SERVER="$addr")
  mkdir -p "$d/cfg/rex"; : > "$d/cfg/rex/init.lua"
  "${rexenv[@]}" rex server run --listen "$addr" --state-dir "$d/state/srv" --restore=false --config "$d/cfg/rex/init.lua" > "$d/rex.log" 2>&1 &
  pids+=($!)
  r() { "${rexenv[@]}" rex --autostart=false -S "$addr" "$@"; }
  for _ in $(seq 50); do r server status >/dev/null 2>&1 && break; sleep 0.1; done
  fresh
  r new e2e --shell none -- "$d/run.sh" >/dev/null
  sleep 2
  text() { local s=$1 part; while [ -n "$s" ]; do
      case "$s" in
        $'\r'*) r send-key -s e2e enter; s=${s:1} ;;
        $'\e'*) r send-key -s e2e escape; s=${s:1} ;;
        *) part=${s%%[$'\r\e']*}; r send -s e2e "$part"; s=${s:${#part}} ;;
      esac; sleep 0.15; done; sleep 0.3; }
  ctrl() { r send-key -s e2e "ctrl+$1"; sleep 0.4; }
  moves Rex
else
  echo 'skip Rex: no rex'
fi

[ $ran -gt 0 ] || { echo 'ctrlj e2e: nothing ran'; exit 2; }
[ $fails -eq 0 ] || exit 1
echo "ctrlj e2e: all checks pass ($ran terminals)"
