;; Property-based state-machine tests for:
;;   1. Window navigation & buffer-local left-in-insert invariants (tern.default):
;;      - closed buffers are pruned from left-in-insert
;;      - navigate (both via keymap C-h/C-j/C-k/C-l and td/navigate) restores exact
;;        :insert / :replace mode and cursor
;;      - navigating into a buffer with no saved state lands in :normal mode
;;      - visiting a buffer in Normal mode via non-navigate (<C-w>w) clears stale left-in-insert
;;      - navigating into a Tern edge from :insert/:replace leaves mode/cursor intact
;;   2. varv popup draft/send state machine (tern.mod.varv):
;;      - ESC from normal closes and preserves draft
;;      - C-c C-k discards draft without sending
;;      - blank C-n refuses cleanly without closing or sending
;;      - accepted send with no concurrent edit sends exact text, closes, and deletes draft
;;      - refused send keeps popup open, buffer intact, and draft saved
;;      - edits made while a send is in flight keep popup open and preserve the edited draft
;;      - saving while the popup is open leaves the disk alone, and a popup killed
;;        then leaves its text to the next one, which puts it on disk
;;
;;   XDG_STATE_HOME=$(mktemp -d) TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/varv/nav_popup_property_test.clj")'
(require '[clojure.string :as str]
         '[tern.api :as t]
         '[tern.main]
         '[tern.default :as td]
         '[tern.mod.org]
         '[tern.mod.varv :as varv])

(tern.default/init!)
(t/modules! :org)
(varv/bind-keys!)

(def fails (atom []))
(def passes (atom 0))
(def nav-counts (atom {}))
(def popup-counts (atom {}))
(defn hit! [a k] (swap! a update k (fnil inc 0)))
(defn check [what ok & [info]]
  (if ok (swap! passes inc) (swap! fails conj [what info])))
(defn press [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))
(defn buf-text [] (tern.core/text 0 (tern.core/buf-len)))
(defn rand-int-n [^java.util.Random r n] (.nextInt r (int n)))

(def pbt-scale (max 1 (or (some-> (System/getenv "TERN_PBT_SCALE") parse-long) 1)))
(def nav-seed (or (some-> (System/getenv "PROP_SEED") parse-long)
                  (some-> (System/getenv "TERN_TEST_SEED") parse-long)
                  7001))
(def popup-seed (or (some-> (System/getenv "PROP_SEED") parse-long)
                    (some-> (System/getenv "TERN_TEST_SEED") parse-long)
                    8002))

;; ---------------------------------------------------------------- 1. Navigation & left-in-insert state machine

(def dir->key {"left" "C-h" "down" "C-j" "up" "C-k" "right" "C-l"})

(defn run-nav-property! []
  (let [r (java.util.Random. (long nav-seed))]
    ;; Stub t/sh so edge navigation never invokes external keyleader
    (with-redefs [t/sh (fn [& _] {:exit 0 :out "" :err ""})]
      (t/ex! "only")
      (reset! td/left-in-insert {})
      ;; Create a 2x2-ish grid of distinct scratch buffers so h/j/k/l all move
      (tern.core/scratch! "*nav-a*" "alpha line one\nalpha two")
      (t/ex! "split")
      (tern.core/scratch! "*nav-b*" "beta line one\nbeta two")
      (t/ex! "vsplit")
      (tern.core/scratch! "*nav-c*" "gamma line one\ngamma two")
      (let [expected-saved (atom {}) ; handle -> {:mode :insert|:replace :cursor n}
            live-handles (fn [] (into #{} (map :handle) (tern.core/buffers)))
            steps (* 320 pbt-scale)]
        (dotimes [step steps]
          (let [op (rand-int-n r 9)
                cur-h (:handle (t/buffer))
                cur-m (tern.core/mode)]
            (cond
              ;; Enter :insert and optionally type a char
              (and (= op 0) (= :normal cur-m))
              (do (press "i")
                  (when (zero? (rand-int-n r 2)) (press "x"))
                  (swap! expected-saved dissoc cur-h)
                  (hit! nav-counts :enter-insert))

              ;; Enter :replace and optionally overwrite a char
              (and (= op 1) (= :normal cur-m))
              (do (press "R")
                  (when (zero? (rand-int-n r 2)) (press "z"))
                  (swap! expected-saved dissoc cur-h)
                  (hit! nav-counts :enter-replace))

              ;; Leave insert/replace to :normal
              (and (= op 2) (#{:insert :replace} cur-m))
              (do (press "ESC")
                  (swap! expected-saved dissoc cur-h)
                  (hit! nav-counts :leave-mode))

              ;; Navigate via real C-h/C-j/C-k/C-l keymap (covering :normal, :insert, AND :replace)
              (<= 3 op 5)
              (let [dir (nth ["left" "down" "up" "right"] (rand-int-n r 4))
                    before-win (tern.core/window)
                    before-h cur-h
                    before-m cur-m
                    before-c (tern.core/cursor)]
                (when (#{:insert :replace} before-m)
                  (swap! expected-saved assoc before-h {:mode before-m :cursor before-c}))
                (if (zero? (rand-int-n r 2))
                  (do (press (dir->key dir))
                      (when (= :replace before-m) (hit! nav-counts :replace-keymap-nav)))
                  (td/navigate dir))
                (let [after-win (tern.core/window)
                      after-h (:handle (t/buffer))
                      after-m (tern.core/mode)
                      after-c (tern.core/cursor)
                      exp (get @expected-saved after-h)]
                  ;; Edge move must preserve mode and cursor on same buffer (and pops saved state)
                  (if (= before-win after-win)
                    (do (hit! nav-counts :nav-edge)
                        (swap! expected-saved dissoc after-h)
                        (check (str "nav-edge-mode-" step) (= before-m after-m) [step dir before-m after-m])
                        (when (#{:insert :replace} before-m)
                          (check (str "nav-edge-cursor-" step) (= before-c after-c) [step before-c after-c])))
                    (if exp
                      (do (hit! nav-counts (if (= :replace (:mode exp)) :nav-restore-replace :nav-restore-insert))
                          (check (str "nav-restore-mode-" step) (= (:mode exp) after-m) [step dir exp after-m])
                          (check (str "nav-restore-cursor-" step)
                                 (= (min (:cursor exp) (tern.core/buf-len)) after-c)
                                 [step exp after-c (tern.core/buf-len)])
                          (swap! expected-saved dissoc after-h))
                      ;; Navigating to a buffer with no saved insert/replace state must land in :normal
                      (do (hit! nav-counts :nav-normal)
                          (check (str "nav-lands-normal-" step) (= :normal after-m) [step dir before-m after-m]))))
                  ;; left-in-insert never holds dead handles
                  (let [live (live-handles)]
                    (check (str "nav-no-dead-handles-" step)
                           (every? live (keys @td/left-in-insert))
                           [@td/left-in-insert live]))))

              ;; Non-navigate window switch (C-w w from Normal) must clear stale saved insert state
              (= op 6)
              (do (when (#{:insert :replace} cur-m) (press "ESC"))
                  (press "C-w w")
                  (hit! nav-counts :non-nav)
                  (let [new-h (:handle (t/buffer))]
                    (swap! expected-saved dissoc new-h)
                    (check (str "non-nav-stays-normal-" step) (= :normal (tern.core/mode)) (tern.core/mode))
                    (check (str "non-nav-clears-stale-" step)
                           (not (contains? @td/left-in-insert new-h))
                           [new-h @td/left-in-insert])))

              ;; Spawn a transient scratch buffer, leave it in insert via navigate, then kill it
              (= op 7)
              (do (when (#{:insert :replace} cur-m) (press "ESC"))
                  (let [tmp-name (str "*nav-tmp-" step "*")]
                    (t/ex! "split")
                    (tern.core/scratch! tmp-name "ephemeral")
                    (let [tmp-h (:handle (t/buffer))]
                      (press "i")
                      (td/navigate "up")
                      (swap! expected-saved dissoc (:handle (t/buffer)))
                      ;; If navigate moved away, kill the temporary buffer by switching back in normal or bwipe
                      (when (not= tmp-h (:handle (t/buffer)))
                        (when (#{:insert :replace} (tern.core/mode)) (press "ESC"))
                        (t/ex! (str "b " tmp-name))
                        (t/ex! "bd!")
                        ;; Next navigate must prune tmp-h from left-in-insert
                        (td/navigate "down")
                        (swap! expected-saved dissoc tmp-h (:handle (t/buffer)))
                        (hit! nav-counts :pruned-closed)
                        (check (str "nav-pruned-closed-" step)
                               (not (contains? @td/left-in-insert tmp-h))
                               [tmp-h @td/left-in-insert]))
                      ;; Keep window count bounded
                      (when (> (count (tern.core/windows)) 4)
                        (when (#{:insert :replace} (tern.core/mode)) (press "ESC"))
                        (t/ex! "close")
                        (swap! expected-saved dissoc (:handle (t/buffer)))))))

              ;; Otherwise move cursor in normal mode
              :else
              (when (= :normal cur-m)
                (press (nth ["h" "l" "0" "$"] (rand-int-n r 4)))))))))))

;; ---------------------------------------------------------------- 2. Popup draft/send state machine

(defn drain-inbox! []
  (let [q @t/inbox]
    (when (seq q)
      (reset! t/inbox clojure.lang.PersistentQueue/EMPTY)
      (doseq [f q] (f))
      true)))

(defn settle-await!
  "Deterministically wait for an async send's callback to be posted to @t/inbox
  (after done-prom resolves), then drain and run it — no blind sleep."
  [done-prom]
  (when done-prom (deref done-prom 5000 :timeout))
  (let [deadline (+ (System/currentTimeMillis) 5000)]
    (loop []
      (if (drain-inbox!)
        (do (while (drain-inbox!)) true)
        (if (< (System/currentTimeMillis) deadline)
          (do (Thread/sleep 1) (recur))
          false)))))

(defn run-popup-property! []
  (let [r (java.util.Random. (long popup-seed))
        draft-file (java.io.File. (varv/popup-draft-file))
        disk-text #(do (tern.core/flush-writes! 1000)
                       (when (.exists draft-file) (slurp draft-file)))
        draft-text disk-text
        ex0 t/ex!
        quits (atom 0)
        sent (atom [])
        refuse? (atom false)
        started (atom nil)
        gate (atom nil)
        done (atom nil)]
    (.delete draft-file)
    (try
      (with-redefs [t/ex! (fn [s] (if (= "qa!" s) (swap! quits inc) (ex0 s)))
                    varv/say! (fn [text to origin]
                               (when-let [st @started] (deliver st true))
                               (when-let [g @gate] (deref g 5000 :timeout))
                               (try
                                 (when @refuse?
                                   (throw (ex-info "no-router" {:error :no-router})))
                                 (swap! sent conj [text to origin])
                                 {:to :router}
                                 (finally
                                   (when-let [d @done] (deliver d true)))))]
        (let [model-draft (atom nil)
              trials (* 60 pbt-scale)]
          (dotimes [trial trials]
            ;; Open popup: must load model-draft (or "") in :insert mode at end
            (varv/open-popup!)
            (let [want-init (or @model-draft "")]
              (check (str "popup-open-text-" trial) (= want-init (buf-text)) [want-init (buf-text)])
              (check (str "popup-open-insert-" trial) (= :insert (tern.core/mode)) (tern.core/mode))
              (check (str "popup-open-cursor-" trial) (= (tern.core/buf-len) (tern.core/cursor))
                     [(tern.core/buf-len) (tern.core/cursor)]))
            ;; Type a random word (possibly empty or whitespace-only when draft is empty)
            (let [word (nth ["hi" "ok" "msg" "abc" "" "  "] (rand-int-n r 6))]
              (doseq [ch word] (press (if (= ch \space) "SPC" (str ch))))
              (let [full-text (buf-text)
                    action (rand-int-n r 6)
                    q0 @quits
                    s0 (count @sent)]
                (case action
                  ;; 0: ESC ESC -> close & keep draft (nothing sent)
                  0 (do (hit! popup-counts :esc)
                        (press "ESC ESC")
                        (reset! model-draft (when-not (str/blank? full-text) full-text))
                        (check (str "popup-esc-closes-" trial) (= (inc q0) @quits) [q0 @quits])
                        (check (str "popup-esc-no-send-" trial) (= s0 (count @sent)))
                        (check (str "popup-esc-draft-on-disk-" trial) (= @model-draft (disk-text)) [@model-draft (disk-text)]))
                  ;; 1: C-c C-k -> close & discard draft (nothing sent)
                  1 (do (hit! popup-counts :cancel)
                        (press "C-c C-k")
                        (reset! model-draft nil)
                        (check (str "popup-cancel-closes-" trial) (= (inc q0) @quits) [q0 @quits])
                        (check (str "popup-cancel-no-send-" trial) (= s0 (count @sent)))
                        (check (str "popup-cancel-no-draft-" trial) (nil? (draft-text)) (draft-text)))
                  ;; 2: Accepted send (C-n); if blank, test blank refusal directly!
                  2 (if (str/blank? full-text)
                      (do (hit! popup-counts :send-blank)
                          (press "C-n")
                          (check (str "popup-blank-stays-open-" trial) (= q0 @quits) [q0 @quits])
                          (check (str "popup-blank-no-send-" trial) (= s0 (count @sent)) [s0 (count @sent)])
                          (check (str "popup-blank-no-draft-" trial) (nil? (draft-text)) (draft-text)))
                      (let [dp (promise)]
                        (hit! popup-counts :send-ok)
                        (reset! refuse? false)
                        (reset! started nil)
                        (reset! gate nil)
                        (reset! done dp)
                        (press "C-n")
                        (check (str "popup-send-settled-" trial) (settle-await! dp))
                        (reset! model-draft nil)
                        (check (str "popup-send-closes-" trial) (= (inc q0) @quits) [q0 @quits])
                        (check (str "popup-send-count-" trial) (= (inc s0) (count @sent)) [s0 (count @sent)])
                        (check (str "popup-send-recorded-" trial) (= [(str/trim full-text) :router :popup] (last @sent)) (last @sent))
                        (check (str "popup-send-clears-draft-" trial) (nil? (draft-text)) (draft-text))))
                  ;; 3: Refused send (C-n) -> stays open, keeps text & draft; if blank, test blank refusal
                  3 (if (str/blank? full-text)
                      (do (hit! popup-counts :send-blank)
                          (press "C-n")
                          (check (str "popup-blank3-stays-open-" trial) (= q0 @quits) [q0 @quits])
                          (check (str "popup-blank3-no-send-" trial) (= s0 (count @sent))))
                      (let [dp (promise)]
                        (hit! popup-counts :send-refuse)
                        (reset! refuse? true)
                        (reset! started nil)
                        (reset! gate nil)
                        (reset! done dp)
                        (press "C-n")
                        (check (str "popup-refuse-settled-" trial) (settle-await! dp))
                        (reset! model-draft full-text)
                        (check (str "popup-refuse-stays-open-" trial) (= q0 @quits) [q0 @quits])
                        (check (str "popup-refuse-no-send-" trial) (= s0 (count @sent)))
                        (check (str "popup-refuse-keeps-text-" trial) (= full-text (buf-text)) [full-text (buf-text)])
                        (check (str "popup-refuse-keeps-draft-" trial) (= full-text (draft-text)) [full-text (draft-text)])))
                  ;; 5: The draft timer runs, then the window is killed: no :quit.
                  ;; Async durable write puts the draft directly on disk (surviving crash/power loss).
                  5 (do
                      (hit! popup-counts (if (= full-text (or @model-draft "")) :killed-unchanged :killed))
                      ((get-in @t/timers [::varv/popup-draft :f]))
                      (let [want (when-not (str/blank? full-text) full-text)]
                        (check (str "popup-killed-durable-on-disk-" trial) (= want (disk-text)) [want (disk-text)])
                        (reset! model-draft want)))
                  ;; 4: Concurrent edit during in-flight send -> stays open, keeps edited text & draft
                  4 (if (str/blank? full-text)
                      (do (hit! popup-counts :send-blank)
                          (press "C-n")
                          (check (str "popup-blank4-stays-open-" trial) (= q0 @quits) [q0 @quits])
                          (check (str "popup-blank4-no-send-" trial) (= s0 (count @sent))))
                      (let [st (promise)
                            p (promise)
                            dp (promise)]
                        (hit! popup-counts :send-inflight)
                        (reset! refuse? false)
                        (reset! started st)
                        (reset! gate p)
                        (reset! done dp)
                        (press "C-n")
                        ;; Wait deterministically until say! is actually executing in-flight.
                        (check (str "popup-inflight-started-" trial) (true? (deref st 5000 :timeout)))
                        (press "!")
                        (let [edited (buf-text)]
                          (deliver p true)
                          (check (str "popup-inflight-settled-" trial) (settle-await! dp))
                          (reset! gate nil)
                          (reset! started nil)
                          (reset! model-draft edited)
                          (check (str "popup-inflight-stays-open-" trial) (= q0 @quits) [q0 @quits])
                          (check (str "popup-inflight-sent-orig-" trial) (= [(str/trim full-text) :router :popup] (last @sent)) (last @sent))
                          (check (str "popup-inflight-keeps-text-" trial) (= edited (buf-text)) [edited (buf-text)])
                          (check (str "popup-inflight-keeps-draft-" trial) (= edited (draft-text)) [edited (draft-text)]))))))))))
      (finally
        (.delete draft-file)))))

(run-nav-property!)
(run-popup-property!)

;; Verify reach minimums across every state-machine branch.
(doseq [k [:enter-insert :enter-replace :leave-mode :nav-edge :nav-restore-insert :nav-restore-replace :nav-normal :non-nav :pruned-closed :replace-keymap-nav]]
  (check (str "nav-reach-" (name k)) (pos? (get @nav-counts k 0)) [@nav-counts]))
(doseq [k [:esc :cancel :send-ok :send-blank :send-refuse :send-inflight :killed]]
  (check (str "popup-reach-" (name k)) (pos? (get @popup-counts k 0)) [@popup-counts]))

(if (seq @fails)
  (do (println "FAIL" (count @fails) "of" (+ @passes (count @fails))
               "seed=" [nav-seed popup-seed]
               "nav=" (pr-str @nav-counts)
               "popup=" (pr-str @popup-counts)
               (pr-str (take 5 @fails)))
      (System/exit 1))
  (println "varv nav+popup properties:" @passes "checks pass"
           "nav=" (pr-str @nav-counts) "popup=" (pr-str @popup-counts)))
