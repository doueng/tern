;; ESC then a key, read in one go, is the two keys (T725). A terminal sends
;; Alt+x as ESC x, and Tern counts a lone ESC as Escape only when nothing
;; follows it in the same read, so ESC : typed while Tern is busy (the kaj
;; Bombadil harness quitting the varv Inbox with ESC :qa!) arrived as M-:
;; and the quit never ran. Property (metamorphic): for random key scripts,
;; typing each ESC c as the one key M-c, where no keymap binds M-c, leaves
;; the same text, cursor and mode as typing ESC and c apart; and a bound
;; Alt key still runs its command.
;;   TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/esc_alt_prop.clj")' [seed]
(require '[clojure.string :as str] '[tern.api :as t] '[tern.main] '[tern.default])
(tern.default/init!)
(def fails (atom []))
(def seed (or (some-> (System/getenv "TERN_TEST_SEED") parse-long) (System/currentTimeMillis)))
(def rng (java.util.Random. seed))
(defn pick [xs] (nth xs (.nextInt rng (count xs))))
(defn key! [k] (tern.main/handle-key k))
(def esc (tern.core/parse-key "ESC"))

;; Keys that edit, move, change mode and open the command line; no RET (no
;; ex command runs), no Z (ZZ writes and quits), no SPC (leader commands).
(def alphabet ["i" "a" "o" "A" "I" "x" "d" "w" "b" "e" "h" "l" "j" "k" "u" "0" "$" "y" "p" "f" "v" ":" "ESC"])
;; Characters an ESC is followed by; M-<c> must be unbound for them.
(def after-esc [":" "i" "a" "o" "d" "w" "h" "l" "u" "0" "A"])

(doseq [c after-esc]
  (let [{:keys [exact prefix?]} (tern.main/lookup [(tern.core/parse-key (str "M-" c))])]
    (when (or exact prefix?) (swap! fails conj [:precondition (str "M-" c " is bound")]))))

(defn script
  "A swarm script: this case's own alphabet subset and ESC weight."
  []
  (let [sub (vec (filter (fn [_] (< (.nextDouble rng) 0.6)) alphabet))
        sub (if (seq sub) sub ["x"])
        esc-p (pick [0.05 0.2 0.45])
        n (+ 5 (.nextInt rng 40))]
    (vec (for [_ (range n)]
           (if (< (.nextDouble rng) esc-p) [:esc (pick after-esc)] (pick sub))))))

(def runs (atom 0))

(defn run-keys
  "Type SCRIPT in a new buffer holding TEXT, registers empty; merged? types
  each [:esc c] as M-c."
  [text sc merged?]
  (key! esc) (key! esc)
  (doseq [r (map str "\"0123456789-.")] (tern.core/set-register! r ""))
  (let [h (tern.core/scratch! (str "esc-alt-" (swap! runs inc)) text)]
    (doseq [s sc]
      (if (vector? s)
        (if merged?
          (key! (tern.core/parse-key (str "M-" (second s))))
          (do (key! esc) (key! (tern.core/parse-key (second s)))))
        (key! (tern.core/parse-key s))))
    (let [r {:text (tern.core/text 0 (tern.core/buf-len)) :cursor (tern.core/cursor) :mode (tern.core/mode)}]
      (key! esc) (key! esc)
      (tern.core/kill-buffer! h)
      r)))

(def cases (or (some-> (first *command-line-args*) parse-long) 200))
(def merged-seen (atom 0))
(dotimes [i cases]
  (let [text (str/join "\n" (for [_ (range (+ 1 (.nextInt rng 4)))] (pick ["abc def" "x" "" "hello world foo"])))
        sc (script)
        apart (run-keys text sc false)
        merged (run-keys text sc true)]
    (swap! merged-seen + (count (filter vector? sc)))
    (when (and (< (count @fails) 3) (not= apart merged))
      (swap! fails conj [:case i :script sc :apart apart :merged merged]))))

;; Reach: the property saw merged ESC keys at all.
(when (< @merged-seen cases) (swap! fails conj [:reach :merged-seen @merged-seen]))

;; A bound Alt key is not split: M-y runs its binding and yanks nothing.
(let [ran (atom 0)]
  (tern.core/scratch! "esc-alt-bound" "abc")
  (t/bind! :global "M-y" (fn [] (swap! ran inc)))
  (key! (tern.core/parse-key "M-y"))
  (when (not= [1 "abc"] [@ran (tern.core/text 0 (tern.core/buf-len))])
    (swap! fails conj [:bound-alt-split @ran (tern.core/text 0 (tern.core/buf-len))])))

(if (seq @fails)
  (do (println "FAIL esc_alt_prop seed" seed) (doseq [f @fails] (prn f)) (flush) (System/exit 1))
  (do (println "esc_alt_prop: ok," cases "cases," @merged-seen "merged ESC keys, seed" seed) (flush) (System/exit 0)))
