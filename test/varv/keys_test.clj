
;; varv's views in Tern: M-j and M-k page the view down and up, as the Emacs
;; composer's eng/varv-output-page-down and -up did, in normal and
;; insert state. From the composer they page the view above it and leave the
;; cursor in the composer; in a view or the Inbox's panes, that window.
;; Cmd+V (a bracketed paste) in a transcript goes into its composer.
;; C-j and C-k move between a transcript and its input box, in
;; normal and insert; the box returns to insert as it was left.
;;   TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/varv/keys_test.clj")'
(require '[clojure.string :as str] '[tern.api :as t] '[tern.main] '[tern.default] '[tern.mod.org] '[tern.mod.varv :as varv])
(tern.default/init!)
(t/modules! :org)
(varv/bind-keys!)
(def fails (atom []))
(def passes (atom 0))
(defn check [what ok & [info]]
  (if ok (swap! passes inc) (swap! fails conj [what info])))
(defn press [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))
(defn win [name] (varv/window-of name))
(defn top [name] (:top (win name)))
(def body (str/join "\n" (for [i (range 400)] (str "line " i))))

;; A transcript with the composer under it, as varv-router shows one.
(varv/show! "*varv Router*" body "org")
(varv/display! "*varv Router*")
(swap! varv/transcripts assoc "*varv Router*" {:target :router})
(varv/transcript-keys! "*varv Router*")
(tern.core/set-cursor! (tern.core/pos 200 0))
(press "z z")
(varv/compose! {:kind :say :to :router})
(check "the composer is current" (varv/current? varv/compose-buf))
(check "in insert state" (= :insert (tern.core/mode)) (tern.core/mode))
(let [t0 (top "*varv Router*")]
  (press "M-j")
  (check "M-j in insert pages the view down" (> (top "*varv Router*") t0) [t0 (top "*varv Router*")])
  (check "M-j keeps the composer current" (varv/current? varv/compose-buf))
  (check "M-j stays in insert" (= :insert (tern.core/mode)) (tern.core/mode))
  (check "M-j types nothing" (= "" (tern.core/text 0 (tern.core/buf-len))) (tern.core/text 0 (tern.core/buf-len)))
  (let [t1 (top "*varv Router*")]
    (press "M-k")
    (check "M-k in insert pages the view up" (< (top "*varv Router*") t1) [t1 (top "*varv Router*")])))
(press "<escape>")
(check "normal state" (= :normal (tern.core/mode)) (tern.core/mode))
(let [t0 (top "*varv Router*")]
  (press "M-j")
  (check "M-j in normal pages the view down" (> (top "*varv Router*") t0) [t0 (top "*varv Router*")])
  (press "M-k")
  (check "M-k in normal pages it back" (= t0 (top "*varv Router*")) [t0 (top "*varv Router*")])
  (check "normal M-j/M-k keep the composer current" (varv/current? varv/compose-buf)))

;; In the transcript itself.
(tern.core/select-window! (:index (win "*varv Router*")))
(let [t0 (top "*varv Router*")]
  (press "M-j")
  (check "M-j in the view pages it down" (> (top "*varv Router*") t0) [t0 (top "*varv Router*")])
  (check "the cursor stays in view" (let [{:keys [top line h]} (win "*varv Router*")] (<= top line (+ top h))) (win "*varv Router*"))
  (press "M-k")
  (check "M-k in the view pages it up" (= t0 (top "*varv Router*")) [t0 (top "*varv Router*")])
  (check "the view is unchanged" (= body (tern.core/text 0 (tern.core/buf-len)))))

;; Cmd+V (a bracketed paste) in the transcript: into its composer, at the end.
(tern.core/select-window! (:index (win varv/compose-buf)))
(tern.core/scratch! varv/compose-buf "draft ")
(tern.core/select-window! (:index (win "*varv Router*")))
(tern.core/paste! "pasted text")
(press "<paste>")
(check "Cmd+V in a transcript goes to the composer" (varv/current? varv/compose-buf))
(check "after what it held, in insert" (and (= "draft pasted text" (tern.core/text 0 (tern.core/buf-len))) (= :insert (tern.core/mode)))
       [(tern.core/text 0 (tern.core/buf-len)) (tern.core/mode)])
(check "the transcript is unchanged" (= body (varv/in-window (win "*varv Router*") #(tern.core/text 0 (tern.core/buf-len)))))
(tern.core/paste! " more")
(press "<paste>")
(check "Cmd+V in the composer, in insert, types at the cursor" (= "draft pasted text more" (tern.core/text 0 (tern.core/buf-len))) (tern.core/text 0 (tern.core/buf-len)))
(press "<escape>")

;; C-j and C-k move between a transcript and its input box, in normal and
;; insert state, for the Router and for a Worker's steer box. A
;; terminal sends Ctrl+j as LF, which Tern reads as C-j, not RET
;; (test/screen.clj ctrlj and test/ctrlj_e2e.sh check that byte).
(defn transcript-with-box [name target]
  (t/ex! "only")
  (varv/show! name body "org")
  (varv/display! name)
  (swap! varv/transcripts assoc name {:target target})
  (varv/transcript-keys! name)
  (tern.core/set-cursor! (tern.core/pos 200 0))
  (varv/compose! {:kind :say :to target :text ""} {:focus false}))
(doseq [[name target] [["*varv Router*" :router] ["*varv W9 T9*" "T9"]]]
  (transcript-with-box name target)
  (check (str name ": the transcript is current, its box shows") (and (varv/current? name) (win varv/compose-buf)))
  (press "C-j")
  (check (str name ": C-j in normal moves down to the box") (varv/current? varv/compose-buf) (:name (t/buffer)))
  (check (str name ": C-j leaves the transcript as it was") (= body (varv/in-window (win name) #(tern.core/text 0 (tern.core/buf-len)))))
  (press "C-k")
  (check (str name ": C-k in normal moves up to the transcript") (varv/current? name) (:name (t/buffer)))
  (press "i")
  (check (str name ": i writes in the box, in insert") (and (varv/current? varv/compose-buf) (= :insert (tern.core/mode))) [(:name (t/buffer)) (tern.core/mode)])
  (press "h i")
  (press "C-k")
  (check (str name ": C-k in insert moves up to the transcript") (varv/current? name) (:name (t/buffer)))
  (check (str name ": in normal there, to read it") (= :normal (tern.core/mode)) (tern.core/mode))
  (press "C-j")
  (check (str name ": C-j moves back down to the box") (varv/current? varv/compose-buf) (:name (t/buffer)))
  (check (str name ": the draft stays, with no newline typed") (= "hi" (tern.core/text 0 (tern.core/buf-len))) (tern.core/text 0 (tern.core/buf-len)))
  (check (str name ": the box is in insert again, as it was left") (= :insert (tern.core/mode)) (tern.core/mode))
  (press "!")
  (check (str name ": typing goes on where it stopped") (= "hi!" (tern.core/text 0 (tern.core/buf-len))) (tern.core/text 0 (tern.core/buf-len)))
  ;; No C-j in the box: at the bottom edge it would run keyleader nav on this desktop.
  (when (= :insert (tern.core/mode)) (press "<escape>"))
  (tern.core/scratch! varv/compose-buf "")
  ;; The next part's "only" keeps the current window: the transcript's, not the 6-row box.
  (tern.core/select-window! (:index (win name))))

;; The Inbox's thread pane, as its other buffers.
(t/ex! "only")
(varv/show! varv/thread-buf body "org")
(varv/display! varv/thread-buf)
(tern.core/set-cursor! 0)
(let [t0 (top varv/thread-buf)]
  (press "M-j")
  (check "M-j in the Inbox's thread pane pages it down" (> (top varv/thread-buf) t0) [t0 (top varv/thread-buf)])
  (press "M-k")
  (check "M-k pages it up" (= t0 (top varv/thread-buf)) [t0 (top varv/thread-buf)]))
;; From the thread list over it, M-j pages the thread and leaves the list current.
(tern.core/split-above! 8)
(varv/show! varv/list-buf "T1\nT2\nT3" "org")
(check "the list is current" (varv/current? varv/list-buf))
(let [t0 (top varv/thread-buf)]
  (press "M-j")
  (check "M-j in the list pages the thread under it" (> (top varv/thread-buf) t0) [t0 (top varv/thread-buf)])
  (check "the list stays current, on its row" (and (varv/current? varv/list-buf) (zero? (tern.core/cursor))))
  (press "M-k")
  (check "M-k in the list pages the thread back" (= t0 (top varv/thread-buf)) [t0 (top varv/thread-buf)]))
;; Paged to the end, the last line is on the bottom row with the cursor on it.
(tern.core/select-window! (:index (win varv/thread-buf)))
(dotimes [_ 40] (press "M-j"))
(let [{:keys [top line last h]} (win varv/thread-buf)]
  (check "M-j stops with the last line on the bottom row, the cursor on it" (and (= line last) (= last (+ top h -2))) (win varv/thread-buf)))
(t/run-command "varv-inbox-help")
(check "g ? lists M-j" (re-find #"M-j +varv-page-down" (tern.core/text 0 (tern.core/buf-len))))

;; r marks the selected thread read, through varv's read! (the :thread-read
;; event), from the thread list and from the thread under it.
(def reads (atom []))
(def real-pane varv/pane)
(try
  (alter-var-root #'varv/pane (fn [f] (fn [s] (if (= 'read! s) (fn [ids read] (swap! reads conj [ids read])) (f s)))))
  (defn read-by [k buf]
    (reset! reads [])
    (when-not (win buf) (varv/display! buf))
    (tern.core/select-window! (:index (win buf)))
    (press k)
    (loop [i 0] (when (and (empty? @reads) (< i 50)) (Thread/sleep 20) (recur (inc i))))
    @reads)
  (when-not (win varv/list-buf) (varv/display! varv/list-buf))
  (tern.core/select-window! (:index (win varv/list-buf)))
  (tern.core/set-cursor! (tern.core/pos 1 0))
  (swap! varv/inbox assoc :list-ids {(first (tern.core/line-col)) "T2"} :selected "T2")
  (check "r in the thread list marks its thread read" (= [[["T2"] true]] (read-by "r" varv/list-buf)) @reads)
  (check "m still does too" (= [[["T2"] true]] (read-by "m" varv/list-buf)) @reads)
  (swap! varv/inbox assoc :thread-src {} :thread-lines [])
  (check "r in the thread pane marks the shown thread read" (= [[["T2"] true]] (read-by "r" varv/thread-buf)) @reads)
  (finally
    (alter-var-root #'varv/pane (constantly real-pane))))
(when-not (win varv/list-buf) (varv/display! varv/list-buf))
(tern.core/select-window! (:index (win varv/list-buf)))
(t/run-command "varv-inbox-help")
(check "g ? in the list shows r read" (re-find #"(?m)^r +varv-inbox-read +Mark the thread read" (tern.core/text 0 (tern.core/buf-len))))

;; Other buffers keep their M-j: Org's metadown in an Org file.
(spit "/tmp/tern-varv-keys.org" "* a\n* b\n")
(tern.core/open! "/tmp/tern-varv-keys.org")
(tern.core/set-cursor! 0)
(press "M-j")
(check "M-j in an Org file still moves the subtree down" (= "* b\n* a\n" (tern.core/text 0 (tern.core/buf-len))) (tern.core/text 0 (tern.core/buf-len)))

(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (println "varv keys:" @passes "checks pass"))
