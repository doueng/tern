
;; bbh's views in Tern: M-j and M-k page the view down and up, as the Emacs
;; composer's eng/bbh-output-page-down and -up did (T283), in normal and
;; insert state. From the composer they page the view above it and leave the
;; cursor in the composer; in a view or the Inbox's panes, that window.
;; Cmd+V (a bracketed paste) in a transcript goes into its composer.
;;   TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/bbh/keys_test.clj")'
(require '[clojure.string :as str] '[tern.api :as t] '[tern.main] '[tern.default] '[tern.mod.org] '[tern.mod.bbh :as bbh])
(tern.default/init!)
(t/modules! :org)
(bbh/bind-keys!)
(def fails (atom []))
(def passes (atom 0))
(defn check [what ok & [info]]
  (if ok (swap! passes inc) (swap! fails conj [what info])))
(defn press [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))
(defn win [name] (bbh/window-of name))
(defn top [name] (:top (win name)))
(def body (str/join "\n" (for [i (range 400)] (str "line " i))))

;; A transcript with the composer under it, as bbh-router shows one.
(bbh/show! "*bbh Router*" body "org")
(bbh/display! "*bbh Router*")
(swap! bbh/transcripts assoc "*bbh Router*" {:target :router})
(bbh/transcript-keys! "*bbh Router*")
(tern.core/set-cursor! (tern.core/pos 200 0))
(press "z z")
(bbh/compose! {:kind :say :to :router})
(check "the composer is current" (bbh/current? bbh/compose-buf))
(check "in insert state" (= :insert (tern.core/mode)) (tern.core/mode))
(let [t0 (top "*bbh Router*")]
  (press "M-j")
  (check "M-j in insert pages the view down" (> (top "*bbh Router*") t0) [t0 (top "*bbh Router*")])
  (check "M-j keeps the composer current" (bbh/current? bbh/compose-buf))
  (check "M-j stays in insert" (= :insert (tern.core/mode)) (tern.core/mode))
  (check "M-j types nothing" (= "" (tern.core/text 0 (tern.core/buf-len))) (tern.core/text 0 (tern.core/buf-len)))
  (let [t1 (top "*bbh Router*")]
    (press "M-k")
    (check "M-k in insert pages the view up" (< (top "*bbh Router*") t1) [t1 (top "*bbh Router*")])))
(press "<escape>")
(check "normal state" (= :normal (tern.core/mode)) (tern.core/mode))
(let [t0 (top "*bbh Router*")]
  (press "M-j")
  (check "M-j in normal pages the view down" (> (top "*bbh Router*") t0) [t0 (top "*bbh Router*")])
  (press "M-k")
  (check "M-k in normal pages it back" (= t0 (top "*bbh Router*")) [t0 (top "*bbh Router*")])
  (check "normal M-j/M-k keep the composer current" (bbh/current? bbh/compose-buf)))

;; In the transcript itself.
(tern.core/select-window! (:index (win "*bbh Router*")))
(let [t0 (top "*bbh Router*")]
  (press "M-j")
  (check "M-j in the view pages it down" (> (top "*bbh Router*") t0) [t0 (top "*bbh Router*")])
  (check "the cursor stays in view" (let [{:keys [top line h]} (win "*bbh Router*")] (<= top line (+ top h))) (win "*bbh Router*"))
  (press "M-k")
  (check "M-k in the view pages it up" (= t0 (top "*bbh Router*")) [t0 (top "*bbh Router*")])
  (check "the view is unchanged" (= body (tern.core/text 0 (tern.core/buf-len)))))

;; Cmd+V (a bracketed paste) in the transcript: into its composer, at the end.
(tern.core/select-window! (:index (win bbh/compose-buf)))
(tern.core/scratch! bbh/compose-buf "draft ")
(tern.core/select-window! (:index (win "*bbh Router*")))
(tern.core/paste! "pasted text")
(press "<paste>")
(check "Cmd+V in a transcript goes to the composer" (bbh/current? bbh/compose-buf))
(check "after what it held, in insert" (and (= "draft pasted text" (tern.core/text 0 (tern.core/buf-len))) (= :insert (tern.core/mode)))
       [(tern.core/text 0 (tern.core/buf-len)) (tern.core/mode)])
(check "the transcript is unchanged" (= body (bbh/in-window (win "*bbh Router*") #(tern.core/text 0 (tern.core/buf-len)))))
(tern.core/paste! " more")
(press "<paste>")
(check "Cmd+V in the composer, in insert, types at the cursor" (= "draft pasted text more" (tern.core/text 0 (tern.core/buf-len))) (tern.core/text 0 (tern.core/buf-len)))
(press "<escape>")

;; The Inbox's thread pane, as its other buffers.
(t/ex! "only")
(bbh/show! bbh/thread-buf body "org")
(bbh/display! bbh/thread-buf)
(tern.core/set-cursor! 0)
(let [t0 (top bbh/thread-buf)]
  (press "M-j")
  (check "M-j in the Inbox's thread pane pages it down" (> (top bbh/thread-buf) t0) [t0 (top bbh/thread-buf)])
  (press "M-k")
  (check "M-k pages it up" (= t0 (top bbh/thread-buf)) [t0 (top bbh/thread-buf)]))
;; From the thread list over it, M-j pages the thread and leaves the list current.
(tern.core/split-above! 8)
(bbh/show! bbh/list-buf "T1\nT2\nT3" "org")
(check "the list is current" (bbh/current? bbh/list-buf))
(let [t0 (top bbh/thread-buf)]
  (press "M-j")
  (check "M-j in the list pages the thread under it" (> (top bbh/thread-buf) t0) [t0 (top bbh/thread-buf)])
  (check "the list stays current, on its row" (and (bbh/current? bbh/list-buf) (zero? (tern.core/cursor))))
  (press "M-k")
  (check "M-k in the list pages the thread back" (= t0 (top bbh/thread-buf)) [t0 (top bbh/thread-buf)]))
;; Paged to the end, the last line is on the bottom row with the cursor on it.
(tern.core/select-window! (:index (win bbh/thread-buf)))
(dotimes [_ 40] (press "M-j"))
(let [{:keys [top line last h]} (win bbh/thread-buf)]
  (check "M-j stops with the last line on the bottom row, the cursor on it" (and (= line last) (= last (+ top h -2))) (win bbh/thread-buf)))
(t/run-command "bbh-inbox-help")
(check "g ? lists M-j" (re-find #"M-j +bbh-page-down" (tern.core/text 0 (tern.core/buf-len))))

;; r marks the selected thread read, through bbh's read! (the :thread-read
;; event), from the thread list and from the thread under it (T302).
(def reads (atom []))
(def real-pane bbh/pane)
(alter-var-root #'bbh/pane (fn [f] (fn [s] (if (= 'read! s) (fn [ids read] (swap! reads conj [ids read])) (f s)))))
(defn read-by [k buf]
  (reset! reads [])
  (when-not (win buf) (bbh/display! buf))
  (tern.core/select-window! (:index (win buf)))
  (press k)
  (loop [i 0] (when (and (empty? @reads) (< i 50)) (Thread/sleep 20) (recur (inc i))))
  @reads)
(when-not (win bbh/list-buf) (bbh/display! bbh/list-buf))
(tern.core/select-window! (:index (win bbh/list-buf)))
(tern.core/set-cursor! (tern.core/pos 1 0))
(swap! bbh/inbox assoc :list-ids {(first (tern.core/line-col)) "T2"} :selected "T2")
(check "r in the thread list marks its thread read" (= [[["T2"] true]] (read-by "r" bbh/list-buf)) @reads)
(check "m still does too" (= [[["T2"] true]] (read-by "m" bbh/list-buf)) @reads)
(swap! bbh/inbox assoc :thread-src {} :thread-lines [])
(check "r in the thread pane marks the shown thread read" (= [[["T2"] true]] (read-by "r" bbh/thread-buf)) @reads)
(alter-var-root #'bbh/pane (constantly real-pane))
(when-not (win bbh/list-buf) (bbh/display! bbh/list-buf))
(tern.core/select-window! (:index (win bbh/list-buf)))
(t/run-command "bbh-inbox-help")
(check "g ? in the list shows r read" (re-find #"(?m)^r +bbh-inbox-read +Mark the thread read" (tern.core/text 0 (tern.core/buf-len))))

;; Other buffers keep their M-j: Org's metadown in an Org file.
(spit "/tmp/tern-bbh-keys.org" "* a\n* b\n")
(tern.core/open! "/tmp/tern-bbh-keys.org")
(tern.core/set-cursor! 0)
(press "M-j")
(check "M-j in an Org file still moves the subtree down" (= "* b\n* a\n" (tern.core/text 0 (tern.core/buf-len))) (tern.core/text 0 (tern.core/buf-len)))

(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (println "bbh keys:" @passes "checks pass"))
