#!/usr/bin/env bash
# Bombadil over Tern: random Vim keys in a 100x30 terminal, checking
# test/bombadil/tern.ts on every screen. Args: [SECONDS] [org|lsp|anchor]; with org,
# Org's keys over a copy of test/org/sample.org, checking org.ts;
# with lsp, LSP keys over a Rust file served by test/lsp/fake_server.clj,
# checking lsp.ts; with anchor, resizes, splits and the file tree around a
# view at its end, checking anchor.ts (T442). Bombadil picks
# its own keys; a failure leaves its trace for --reproduce.
# Tern runs on a scratch copy of a Clojure file with no user config.
set -euo pipefail
cd "$(dirname "$0")/../.."
repo=$PWD
# On a hidden test display when the machine has one (a test-display
# command), so nothing Tern or Bombadil opens reaches your own session.
if command -v test-display >/dev/null && [ -z "${TEST_DISPLAY:-}" ]; then
  exec test-display -- "$PWD/test/bombadil/run.sh" "$@"
fi
secs=${1:-60}
root=$(mktemp -d /tmp/tern-bombadil.XXXXXX)
spec=$PWD/test/bombadil/tern.ts
sample="$root/sample.clj"
if [ "${2:-}" = org ]; then
  spec=$PWD/test/bombadil/org.ts
  sample="$root/sample.org"
  cp test/org/sample.org "$sample"
elif [ "${2:-}" = anchor ]; then
  # T442: long and short lines between BEGIN and END-OF-VIEW, with soft wrap
  # on, as varv's views are (SPC t w turns it off and on again).
  spec=$PWD/test/bombadil/anchor.ts
  sample="$root/anchor.txt"
  { echo BEGIN
    for i in $(seq 40); do
      if [ $((i % 3)) = 0 ]; then printf 'line %d %s\n' "$i" "$(printf 'wrapped words %.0s' $(seq 25))"
      else printf 'line %d short\n' "$i"; fi
    done
    echo END-OF-VIEW; } > "$sample"
  mkdir -p "$root/home/.config/tern"
  printf '(ns user.config (:require [tern.api :as t]))\n(t/reload-on-save! false)\n(t/wrap! true)\n' > "$root/home/.config/tern/init.clj"
elif [ "${2:-}" = lsp ]; then
  spec=$PWD/test/bombadil/lsp.ts
  mkdir -p "$root/proj/.git"
  sample="$root/proj/main.rs"
  for i in $(seq 40); do
    printf 'fn add(a: i32, b: i32) -> i32 { a + b }\nfn main() {\n    let x = add(1, 2); // BAD %d\n}\n' "$i"
  done > "$sample"
  PATH="$repo/test/lsp/bin:$PATH"
else
  cp src/clj/tern/default.clj "$sample"
  # A long line of words, for soft wrap (SPC t w) to fold.
  printf ';; %s\n' "$(printf 'wrap me %.0s' $(seq 400))" >> "$sample"
fi
mkdir -p "$root/home"
# The XDG dirs too, or random keys (SPC o b r) reach your own varv Router
# through XDG_DATA_HOME, and Tern loads your init.clj. SEGEL_SOCKET points
# nowhere, or SPC n then c clears your own notifications.
# TERN_SYNC_OUTPUT=0: Bombadil 0.8.0 reads a screen at the first completed
# synchronized frame after a key, so a key Tern draws twice (a prefix, a
# jump prompt, a split read) leaves every later screen a key behind; without
# it Bombadil waits for 50 ms of quiet, as the rules here assume.
# From $root, so the project Tern sees (SPC e's tree, SPC /) is the scratch
# copy, never this checkout.
cd "$root"
HOME="$root/home" XDG_DATA_HOME="$root/home/.local/share" XDG_STATE_HOME="$root/home/.local/state" \
XDG_CONFIG_HOME="$root/home/.config" XDG_CACHE_HOME="$root/home/.cache" TERN_LEADER=/dev/null \
SEGEL_SOCKET="$root/no-segel.sock" \
TERN_SYNC_OUTPUT=0 bombadil terminal test \
  --specification "$spec" \
  --time-limit "${secs}s" --exit-on-violation \
  --columns 100 --rows 30 --quiescence-timeout-ms 50 \
  --output-path "$root/trace.bin" --output-path-overwrite \
  -- timeout $((secs + 30)) "$repo/rel/tern" "$sample" \
  > "$root/bombadil.log" 2>&1 \
  || { tail -60 "$root/bombadil.log"; echo "bombadil failed; log and trace in $root"; exit 1; }
# Which modes the run reached, how many states were inside an s or S
# jump, and (org.ts) how many showed a closed fold, from each state's
# snapshots.
# A report, not a gate: the verdict is bombadil test's above. Bombadil 0.8.0
# now and then leaves a truncated trace.bin after a passing run (T437).
{ bombadil trace --json "$root/trace.bin" || echo "WARNING: unreadable trace $root/trace.bin" >&2; } | snabb -e '(let [ss (keep #(some-> % (cheshire.core/parse-string true) :metadata :snapshots) (line-seq (clojure.java.io/reader *in*)))
      vs (keep #(-> % first :value) ss)
      ms (keep :mode vs)]
  (println "states" (count ms) "by mode" (into (sorted-map) (frequencies ms))
           "in a jump" (count (filter :jumping vs)) "jump prompts" (into (sorted-map) (frequencies (keep #(re-find #"^(?:char [12]|jump)" (:bottom % "")) vs)))
           "wrap toggles" (count (filter #(re-find #"^wrap here" (:bottom % "")) vs))
           "hover tips" (count (filter (fn [v] (some #(re-find #"doc for " %) (:lines v))) vs))
           "pickers" (count (filter :prompt vs))
           "with a fold" (count (filter (fn [s] (some #(-> % :value :folded) s)) ss))))'
rm -rf "$root"
