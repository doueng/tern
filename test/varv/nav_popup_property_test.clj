;; Property-based state-machine tests for:
;;   1. Window navigation & buffer-local left-in-insert invariants (tern.default):
;;      - closed buffers are pruned from left-in-insert
;;      - navigate restores exact :insert / :replace mode and cursor
;;      - visiting a buffer in Normal mode via non-navigate (<C-w>w) clears stale left-in-insert
;;      - navigating into a Tern edge from :insert/:replace leaves mode/cursor intact
;;   2. varv popup draft/send state machine (tern.mod.varv):
;;      - ESC from normal closes and preserves draft
;;      - C-c C-k discards draft without sending
;;      - accepted send with no concurrent edit closes and deletes draft
;;      - refused send keeps popup open, buffer intact, and draft saved
;;      - edits made while a send is in flight keep popup open and preserve the edited draft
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
(defn check [what ok & [info]]
  (if ok (swap! passes inc) (swap! fails conj [what info])))
(defn press [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))
(defn buf-text [] (tern.core/text 0 (tern.core/buf-len)))
(defn rand-int-n [^java.util.Random r n] (.nextInt r (int n)))

;; ---------------------------------------------------------------- 1. Navigation & left-in-insert state machine

(defn run-nav-property! []
  (let [r (java.util.Random. 7001)]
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
            live-handles (fn [] (into #{} (map :handle) (tern.core/buffers)))]
        (dotimes [step 140]
          (let [op (rand-int-n r 9)
                cur-h (:handle (t/buffer))
                cur-m (tern.core/mode)]
            (cond
              ;; Enter :insert and optionally type a char
              (and (= op 0) (= :normal cur-m))
              (do (press "i")
                  (when (zero? (rand-int-n r 2)) (press "x"))
                  (swap! expected-saved dissoc cur-h))

              ;; Enter :replace and optionally overwrite a char
              (and (= op 1) (= :normal cur-m))
              (do (press "R")
                  (when (zero? (rand-int-n r 2)) (press "z"))
                  (swap! expected-saved dissoc cur-h))

              ;; Leave insert/replace to :normal
              (and (= op 2) (#{:insert :replace} cur-m))
              (do (press "ESC")
                  (swap! expected-saved dissoc cur-h))

              ;; Navigate via C-h/C-j/C-k/C-l (tests exact mode/cursor save & restore + edge preservation)
              (<= 3 op 5)
              (let [dir (nth ["left" "down" "up" "right"] (rand-int-n r 4))
                    before-win (tern.core/window)
                    before-h cur-h
                    before-m cur-m
                    before-c (tern.core/cursor)]
                (when (#{:insert :replace} before-m)
                  (swap! expected-saved assoc before-h {:mode before-m :cursor before-c}))
                (td/navigate dir)
                (let [after-win (tern.core/window)
                      after-h (:handle (t/buffer))
                      after-m (tern.core/mode)
                      after-c (tern.core/cursor)
                      exp (get @expected-saved after-h)]
                  ;; Edge move must preserve mode and cursor on same buffer
                  (when (= before-win after-win)
                    (check (str "nav-edge-mode-" step) (= before-m after-m) [step dir before-m after-m])
                    (when (#{:insert :replace} before-m)
                      (check (str "nav-edge-cursor-" step) (= before-c after-c) [step before-c after-c])))
                  ;; Moving into a buffer that had saved insert/replace state restores it
                  (when exp
                    (check (str "nav-restore-mode-" step) (= (:mode exp) after-m) [step dir exp after-m])
                    (check (str "nav-restore-cursor-" step)
                           (= (min (:cursor exp) (tern.core/buf-len)) after-c)
                           [step exp after-c (tern.core/buf-len)])
                    (swap! expected-saved dissoc after-h))
                  ;; left-in-insert never holds dead handles
                  (let [live (live-handles)]
                    (check (str "nav-no-dead-handles-" step)
                           (every? live (keys @td/left-in-insert))
                           [@td/left-in-insert live]))))

              ;; Non-navigate window switch (C-w w from Normal) must clear stale saved insert state
              (= op 6)
              (do (when (#{:insert :replace} cur-m) (press "ESC"))
                  (press "C-w w")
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

(defn settle! []
  (Thread/sleep 60)
  (let [q @t/inbox]
    (reset! t/inbox clojure.lang.PersistentQueue/EMPTY)
    (doseq [f q] (f))))

(defn run-popup-property! []
  (let [r (java.util.Random. 8002)
        draft-file (java.io.File. (varv/popup-draft-file))
        draft-text #(when (.exists draft-file) (slurp draft-file))
        ex0 t/ex!
        quits (atom 0)
        sent (atom [])
        refuse? (atom false)
        gate (atom nil)]
    (.delete draft-file)
    (try
      (with-redefs [t/ex! (fn [s] (if (= "qa!" s) (swap! quits inc) (ex0 s)))
                    varv/say! (fn [text to origin]
                               (when-let [g @gate] @g)
                               (when @refuse?
                                 (throw (ex-info "no-router" {:error :no-router})))
                               (swap! sent conj [text to origin])
                               {:to :router})]
        (let [model-draft (atom nil)]
          (dotimes [trial 25]
            ;; Open popup: must load model-draft (or "") in :insert mode at end
            (varv/open-popup!)
            (let [want-init (or @model-draft "")]
              (check (str "popup-open-text-" trial) (= want-init (buf-text)) [want-init (buf-text)])
              (check (str "popup-open-insert-" trial) (= :insert (tern.core/mode)) (tern.core/mode))
              (check (str "popup-open-cursor-" trial) (= (tern.core/buf-len) (tern.core/cursor))
                     [(tern.core/buf-len) (tern.core/cursor)]))
            ;; Type a random word (possibly empty)
            (let [word (nth ["hi" "ok" "msg" "abc" ""] (rand-int-n r 5))]
              (doseq [ch word] (press (str ch)))
              (let [full-text (buf-text)
                    action (rand-int-n r 5)
                    q0 @quits
                    s0 (count @sent)]
                (case action
                  ;; 0: ESC ESC -> close & keep draft (nothing sent)
                  0 (do (press "ESC ESC")
                        (reset! model-draft (when-not (str/blank? full-text) full-text))
                        (check (str "popup-esc-closes-" trial) (= (inc q0) @quits) [q0 @quits])
                        (check (str "popup-esc-no-send-" trial) (= s0 (count @sent)))
                        (check (str "popup-esc-draft-" trial) (= @model-draft (draft-text)) [@model-draft (draft-text)]))
                  ;; 1: C-c C-k -> close & discard draft (nothing sent)
                  1 (do (press "C-c C-k")
                        (reset! model-draft nil)
                        (check (str "popup-cancel-closes-" trial) (= (inc q0) @quits) [q0 @quits])
                        (check (str "popup-cancel-no-send-" trial) (= s0 (count @sent)))
                        (check (str "popup-cancel-no-draft-" trial) (nil? (draft-text)) (draft-text)))
                  ;; 2: Accepted send (C-n) with non-blank text -> sends, closes, deletes draft
                  2 (if (str/blank? full-text)
                      (do (press "C-c C-k") (reset! model-draft nil))
                      (do (reset! refuse? false)
                          (reset! gate nil)
                          (press "C-n")
                          (settle!)
                          (reset! model-draft nil)
                          (check (str "popup-send-closes-" trial) (= (inc q0) @quits) [q0 @quits])
                          (check (str "popup-send-recorded-" trial) (= [full-text :router :popup] (last @sent)) (last @sent))
                          (check (str "popup-send-clears-draft-" trial) (nil? (draft-text)) (draft-text))))
                  ;; 3: Refused send (C-n) -> stays open, keeps text & draft
                  3 (if (str/blank? full-text)
                      (do (press "C-c C-k") (reset! model-draft nil))
                      (do (reset! refuse? true)
                          (reset! gate nil)
                          (press "C-n")
                          (settle!)
                          (reset! model-draft full-text)
                          (check (str "popup-refuse-stays-open-" trial) (= q0 @quits) [q0 @quits])
                          (check (str "popup-refuse-keeps-text-" trial) (= full-text (buf-text)) [full-text (buf-text)])
                          (check (str "popup-refuse-keeps-draft-" trial) (= full-text (draft-text)) [full-text (draft-text)])))
                  ;; 4: Concurrent edit during in-flight send -> stays open, keeps edited text & draft
                  4 (if (str/blank? full-text)
                      (do (press "C-c C-k") (reset! model-draft nil))
                      (let [p (promise)]
                        (reset! refuse? false)
                        (reset! gate p)
                        (press "C-n")
                        (press "!")
                        (let [edited (buf-text)]
                          (deliver p true)
                          (settle!)
                          (reset! gate nil)
                          (reset! model-draft edited)
                          (check (str "popup-inflight-stays-open-" trial) (= q0 @quits) [q0 @quits])
                          (check (str "popup-inflight-keeps-text-" trial) (= edited (buf-text)) [edited (buf-text)])
                          (check (str "popup-inflight-keeps-draft-" trial) (= edited (draft-text)) [edited (draft-text)]))))))))))
      (finally
        (.delete draft-file)))))

(run-nav-property!)
(run-popup-property!)

(if (seq @fails)
  (do (println "FAIL" (count @fails) "of" (+ @passes (count @fails)) (pr-str (take 5 @fails)))
      (System/exit 1))
  (println "varv nav+popup properties:" @passes "checks pass"))
