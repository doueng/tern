#!/usr/bin/env bash
# Bombadil over Tern: random Vim keys in a 100x30 terminal, checking
# test/bombadil/tern.ts on every screen. Args: [SECONDS] [org]; with org,
# Org's keys over a copy of test/org/sample.org, checking org.ts (T262). Bombadil picks
# its own keys; a failure leaves its trace for --reproduce.
# Tern runs on a scratch copy of a Clojure file with no user config.
set -euo pipefail
cd "$(dirname "$0")/../.."
# On the test display (T200, docs/test-display.html) when there is one,
# so nothing Tern or Bombadil opens can reach the person's session.
if command -v test-display >/dev/null && [ -z "${TEST_DISPLAY:-}" ]; then
  exec test-display -- "$PWD/test/bombadil/run.sh" "$@"
fi
secs=${1:-60}
root=$(mktemp -d /tmp/tern-bombadil.XXXXXX)
spec=test/bombadil/tern.ts
sample="$root/sample.clj"
if [ "${2:-}" = org ]; then
  spec=test/bombadil/org.ts
  sample="$root/sample.org"
  cp test/org/sample.org "$sample"
else
  cp src/clj/tern/default.clj "$sample"
  # A long line of words, for soft wrap (SPC t w) to fold.
  printf ';; %s\n' "$(printf 'wrap me %.0s' $(seq 400))" >> "$sample"
fi
mkdir -p "$root/home"
HOME="$root/home" TERN_LEADER=/dev/null bombadil terminal test \
  --specification "$spec" \
  --time-limit "${secs}s" --exit-on-violation \
  --columns 100 --rows 30 --quiescence-timeout-ms 50 \
  --output-path "$root/trace.bin" --output-path-overwrite \
  -- timeout $((secs + 30)) "$PWD/rel/tern" "$sample" \
  > "$root/bombadil.log" 2>&1 \
  || { tail -60 "$root/bombadil.log"; echo "bombadil failed; log and trace in $root"; exit 1; }
# Which modes the run reached, how many states were inside an s or S
# jump, and (org.ts) how many showed a closed fold, from each state's
# snapshots.
bombadil trace --json "$root/trace.bin" | bb -e '(let [ss (keep #(some-> % (cheshire.core/parse-string true) :metadata :snapshots) (line-seq (clojure.java.io/reader *in*)))
      vs (keep #(-> % first :value) ss)
      ms (keep :mode vs)]
  (println "states" (count ms) "by mode" (into (sorted-map) (frequencies ms))
           "in a jump" (count (filter :jumping vs)) "jump prompts" (into (sorted-map) (frequencies (keep #(re-find #"^(?:char [12]|jump)" (:bottom % "")) vs)))
           "wrap toggles" (count (filter #(re-find #"^wrap here" (:bottom % "")) vs))
           "with a fold" (count (filter (fn [s] (some #(-> % :value :folded) s)) ss))))'
rm -rf "$root"
