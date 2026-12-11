;; The Inbox's follow timer (every 150 ms, on the main loop, stopped by a
;; 200 ms deadline) stays well inside its budget with an Inbox as large as
;; a day's (thousands of lines of Workers' Markdown) while the window's width
;; changes and while varv is slow or stopped: the error 'timer
;; :tern.mod.varv/follow: deadline' never shows (T435). The wrap to a new width
;; runs on a fiber and still lands. A fake controller stands in for varv's.
;;   TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/varv/follow_deadline_test.clj")'
(require '[clojure.string :as str] '[tern.api :as t] '[tern.main] '[tern.default] '[tern.mod.org])
(load-file "src/clj/tern/varv/view.clj") ; this checkout's, not the build's
(load-file "src/clj/tern/mod/varv.clj")
(require '[tern.mod.varv :as varv])
(tern.default/init!)
(t/modules! :org)
(varv/bind-keys!)
(t/every! ::varv/follow 150 #(do (varv/follow-list!) (varv/tell-selection!) (varv/rewrap!))) ; as varv/init! does
(def fails (atom []))
(def passes (atom 0))
(defn check [what ok & [info]]
  (if ok (swap! passes inc) (swap! fails conj [what info])))

;; Every error the echo area shows.
(def errors (atom []))
(def real-error t/error-message)
(alter-var-root #'t/error-message (constantly (fn [& xs] (swap! errors conj (str/join " " xs)) (apply real-error xs))))
(defn deadline-errors [] (filter #(str/includes? % "deadline") @errors))

;; The fake controller: 500 threads (8,000 lines; the real Inbox had 5,900), each with W552's Markdown message.
(def w552 (str/split-lines (slurp "test/varv/w552.md")))
(def ids (vec (for [i (range 500)] (str "T" (+ 1000 i)))))
(def lines (vec (mapcat (fn [id] (into [(str "* WAITING " id " a thread") "  W1 working" "** Last message from W1"]
                                       (map #(str "   " %) w552)))
                        ids)))
(def sections {:sections [{:section :waiting :threads (vec (for [id ids] {:id id :title (str "thread " id)}))}]})
(def mode (atom :ok)) ; :ok, :slow (3 s a call), :stopped (refused)
(defn controller! []
  (case @mode
    :ok nil
    :slow (Thread/sleep 3000)
    :stopped (throw (ex-info "connection refused" {}))))
(alter-var-root #'varv/fetch (constantly (fn [] (controller!) {:sections sections :header "Inbox" :lines lines})))
(alter-var-root #'varv/fetch-progress (constantly (fn [_] (controller!) [])))
(alter-var-root #'varv/tell-selection! (constantly (fn [])))

(defn ms [f] (let [t0 (System/nanoTime)] (f) (/ (- (System/nanoTime) t0) 1e6)))
(defn tick!
  "The follow timer once, as tern.main's loop runs it: its time in ms."
  []
  (swap! t/timers assoc-in [::varv/follow :next] 0)
  (ms #(#'tern.main/run-timers!)))
(defn posted! []
  (let [q @t/inbox]
    (reset! t/inbox clojure.lang.PersistentQueue/EMPTY)
    (doseq [f q] (try (f) (catch Throwable e (t/error-message (ex-message e)))))))
(defn run-loop!
  "The main loop for MS: timer ticks and posted work, the fibers between."
  [ms-total]
  (let [end (+ (System/currentTimeMillis) ms-total)]
    (loop [worst 0]
      (if (< (System/currentTimeMillis) end)
        (let [t (tick!)] (posted!) (Thread/sleep 10) (recur (max worst t)))
        worst))))
(defn press [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))

(varv/layout-split!)
(varv/redraw!)
(varv/refresh!)
(run-loop! 3000)
(check "the Inbox loaded" (= lines (:raw-lines @varv/inbox)) (count (:raw-lines @varv/inbox)))
(check "it is wrapped to the window" (= (varv/text-cols) (:cols @varv/inbox)) [(varv/text-cols) (:cols @varv/inbox)])

;; The window's width changes (a pane split, a resize): the next ticks wrap again.
(doseq [cols [70 100 61]]
  (reset! errors [])
  (swap! varv/inbox assoc :cols cols) ; wrapped for another width than the window's
  (let [worst (run-loop! 2500)]
    (check (str "after a width change from " cols ", no tick reaches the deadline") (empty? (deadline-errors)) @errors)
    (check (str "after a width change from " cols ", each tick stays under 100 ms") (< worst 100) worst)
    (check (str "after a width change from " cols ", the text wraps to the window again")
           (and (= (varv/text-cols) (:cols @varv/inbox)) (not (:wrapping @varv/inbox))) (select-keys @varv/inbox [:cols :wrapping]))))

;; Moving in the list shows each thread: quick in the :after-command hook (50 ms) too.
(reset! errors [])
(varv/goto-line! varv/list-buf 1)
(doseq [_ (range 8)] (press "j") (run-loop! 200))
(check "j through the list hits no deadline" (empty? (deadline-errors)) @errors)
(check "the thread under the cursor shows" (= (:thread (varv/here)) (:selected @varv/inbox)) [(:thread (varv/here)) (:selected @varv/inbox)])

;; varv slow, then stopped: the ticks stay quick and a deadline never shows.
(doseq [m [:slow :stopped]]
  (reset! mode m)
  (reset! errors [])
  (swap! varv/inbox assoc :cols 77)
  (varv/refresh!)
  (doseq [_ (range 4)] (press "j"))
  (let [worst (run-loop! 4000)]
    (check (str "varv " (name m) ": no deadline") (empty? (deadline-errors)) @errors)
    (check (str "varv " (name m) ": each tick stays under 100 ms") (< worst 100) worst)
    (check (str "varv " (name m) ": the wrap still lands") (= (varv/text-cols) (:cols @varv/inbox)) (:cols @varv/inbox))))
(reset! mode :ok)

(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (do (println "varv follow deadline:" @passes "checks pass") (System/exit 0)))
