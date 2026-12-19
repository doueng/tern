(ns pair-owner-test
  "tern.pair.owner, as a model-based property (T607): two views share one
  Tern and its one pair pane, each syncing it every tick as tern.pair/sync!
  does, while the screen shows the varv Inbox, utkik's, or neither, at
  random. Promises: a view never closes or resizes a pane it did not open;
  once what shows stops changing, the pane is the shown view's (none when
  neither shows) within one tick of each view, and then nothing opens or
  closes any more (no flapping). A pane `:pair` opened by hand (:manual) is
  never touched.

  Run: snabb -cp src/clj test/pair_owner_test.clj [trials] (PROP_SEED replays)."
  (:require [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [tern.pair.owner :as owner]))

(def views [:varv :utkik])

(defn apply-step
  "The pane's holder after ACTION by WHO."
  [held who action]
  (case action :stop nil :start who held))

(defn tick
  "One sync by WHO while SHOWN shows: [held' action]."
  [held shown who rows]
  (let [rows (when (= who shown) rows)
        a (owner/step held who rows)]
    [(apply-step held who a) a]))

(def gen-run
  ;; A start holder, then phases: what shows, and a random order of syncs.
  (gen/let [start (gen/elements [nil :varv :utkik :manual])
            phases (gen/vector (gen/tuple (gen/elements [nil :varv :utkik])
                                          (gen/choose 3 40)
                                          (gen/vector (gen/elements views) 0 12))
                               1 8)]
    {:start start :phases phases}))

(defn run-ok?
  [{:keys [start phases]}]
  (reduce
   (fn [held [shown rows order]]
     (let [;; the random syncs, then one more of each view: settled after.
           syncs (concat order views views)
           [held' bad]
           (reduce (fn [[h bad] who]
                     (let [[h' a] (tick h shown who rows)]
                       [h' (or bad
                               (and (#{:stop :resize} a) (not= h who))
                               (and (= :manual h) (not= h h')))]))
                   [held false] syncs)
           ;; settled: more syncs change nothing
           [held'' changed] (reduce (fn [[h ch] who]
                                      (let [[h' a] (tick h shown who rows)]
                                        [h' (or ch (#{:stop :start} a))]))
                                    [held' false] views)
           want (cond (= :manual held') :manual (nil? shown) nil :else shown)]
       (if (or bad changed (not= held'' held') (not= want held'))
         (reduced ::fail)
         held')))
   start phases))

(def p (prop/for-all [r gen-run] (not= ::fail (run-ok? r))))

(let [n (or (some-> (first *command-line-args*) parse-long) 500)
      seed (or (some-> (System/getenv "PROP_SEED") parse-long) (System/currentTimeMillis))
      r (tc/quick-check n p {:seed seed})]
  (println (if (:pass? r) "ok  " "FAIL") "pair owner:" n "runs, seed" seed
           (if (:pass? r) "" (pr-str (get-in r [:shrunk :smallest]))))
  (System/exit (if (:pass? r) 0 1)))
