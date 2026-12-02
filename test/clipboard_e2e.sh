#!/usr/bin/env bash
# Cmd+V and p paste the same thing, end to end: a real Ghostty, the real
# Wayland clipboard (wl-copy, wl-paste) and keys typed with wtype. Cmd+V is
# Shift+Insert here, what a Cmd-key remapper such as keyway or kanata sends
# for it; Ghostty's paste_from_clipboard turns it into a bracketed paste.
#
# It types into and copies on whatever Wayland display it runs on, so run it
# on a throwaway headless compositor, never your desktop:
#   WAYLAND_DISPLAY=<headless sway's socket> test/clipboard_e2e.sh rel/tern
# Needs ghostty, wtype and wl-clipboard. Exits 1 on a failure.
set -euo pipefail
tern=$(realpath "${1:-rel/tern}")
[ -n "${WAYLAND_DISPLAY:-}" ] || { echo 'clipboard_e2e: no WAYLAND_DISPLAY (run it on a headless compositor)'; exit 2; }
for c in ghostty wtype wl-copy wl-paste; do command -v $c >/dev/null || { echo "clipboard_e2e: no $c"; exit 2; }; done

d=$(mktemp -d /tmp/tern-clip-e2e.XXXXXX)
mkdir -p "$d/home" "$d/cfg"
cat > "$d/ghostty" <<'EOF'
keybind = clear
keybind = shift+insert=paste_from_clipboard
clipboard-paste-protection = false
confirm-close-surface = false
gtk-single-instance = false
window-decoration = false
EOF
cat > "$d/run.sh" <<EOF
#!/bin/sh
cd "$d"
exec env HOME="$d/home" XDG_CONFIG_HOME="$d/cfg" TERN_LEADER=/dev/null "$tern" a.txt
EOF
chmod +x "$d/run.sh"

fails=0
check() { if [ "$2" = "$3" ]; then echo "ok   $1"; else echo "FAIL $1"; printf '  want %q\n  got  %q\n' "$2" "$3"; fails=$((fails + 1)); fi; }
# Each wtype call uploads its own keymap, and GTK drops a key that comes
# before it has taken it: -s 300 first waits for that.
keys() { wtype -s 300 -d 30 "$1"; sleep 0.5; }
cmdv() { wtype -s 300 -d 30 "$1" -M shift -k Insert -m shift -s 300 -d 30 "${2:-}"; sleep 0.5; }
save() { keys $'\x1b:w\r'; cat "$d/a.txt"; echo .; }
# wl-copy stays to serve the clipboard: keep it off our stdout.
copy() { printf '%s' "$1" | wl-copy >/dev/null 2>&1; }
reset() { printf 'one two\nthree\n' > "$d/a.txt"; keys $'\x1b:e!\rgg0'; }

printf 'one two\nthree\n' > "$d/a.txt"
ghostty --config-default-files=false --config-file="$d/ghostty" -e "$d/run.sh" &
gpid=$!
trap 'kill $gpid 2>/dev/null; wl-copy --clear >/dev/null 2>&1; rm -rf "$d"' EXIT
sleep 3

# Tern's yank reaches the clipboard, and Cmd+V puts it as p would.
reset
keys yy
check 'yy copies the line to the Wayland clipboard, newline and all' $'one two\n.' "$(wl-paste -n; echo .)"
cmdv j
a=$(save)
reset
keys yyjp
b=$(save)
check 'Cmd+V after yy puts what p puts' "$b" "$a"
check 'which is the line, below' $'one two\nthree\none two\n.' "$a"

# Text another program copied: p and Cmd+V both put it.
reset
copy EXT
keys p
check 'p puts what another program copied' $'oEXTne two\nthree\n.' "$(save)"
reset
copy EXT
cmdv 0
check 'Cmd+V in normal mode puts the same' $'oEXTne two\nthree\n.' "$(save)"

# Insert mode: at the cursor.
reset
cmdv wi $'\x1b'
check 'Cmd+V in insert mode inserts at the cursor' $'one EXTtwo\nthree\n.' "$(save)"

# Lines copied elsewhere go in as lines, by p and by Cmd+V.
reset
copy $'L1\nL2\n'
cmdv 0
check 'Cmd+V of copied lines puts them below' $'one two\nL1\nL2\nthree\n.' "$(save)"

if [ $fails -gt 0 ]; then
  command -v grim >/dev/null && grim /tmp/tern-clip-e2e-fail.png && echo 'screen: /tmp/tern-clip-e2e-fail.png'
  exit 1
fi
echo 'clipboard e2e: all checks pass'
