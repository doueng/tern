
;; Enter on a thread opens its current Worker's transcript, else its latest,
;; whatever order varv lists the Workers in, and [w and ]w in a transcript
;; walk the thread's Workers in the order they started, each replacing the
;; last. A fake controller stands in for varv's, with three Workers of one
;; generation (as replacements get) listed out of order.
;;   TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/varv/workers_test.clj")'
(require '[clojure.string :as str] '[tern.api :as t] '[tern.main] '[tern.default] '[tern.mod.org])
(load-file "src/clj/tern/varv/md.clj")     ; this checkout's module, not the build's
(load-file "src/clj/tern/varv/view.clj")
(load-file "src/clj/tern/mod/varv.clj")
(require '[tern.mod.varv :as varv])
(tern.default/init!)
(t/modules! :org)
(varv/bind-keys!)
(def fails (atom []))
(def passes (atom 0))
(defn check [what ok & [info]]
  (if ok (swap! passes inc) (swap! fails conj [what info])))
(defn press [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))

;; Each Worker's conversation says who it is.
(def dir (str (java.nio.file.Files/createTempDirectory "varv-workers" (make-array java.nio.file.attribute.FileAttribute 0))))
(doseq [w ["W3" "W9" "W12"]]
  (let [d (java.io.File. (str dir "/super-" w))]
    (.mkdirs d)
    (spit (java.io.File. d "messages.jsonl") (str "{\"role\":\"assistant\",\"content\":\"I am " w "\"}\n"))))
(alter-var-root #'varv/conversations-dir (constantly (fn [] dir)))

(def running (atom nil)) ; the thread's current Worker, or nil
(def queued (atom false)) ; whether W13, a replacement, waits for a slot
(defn worker [id state day] {:id id :thread "T7" :generation 1 :state state :conversation (str "super-" id)
                             :started-at (+ 1796860800000 (* day 86400000))})
(defn thread-record []
  {:id "T7" :title "glass" :worker @running :history (vec (remove #{@running} ["W3" "W9" "W12"]))
   ;; Out of start order, as a tie in :generation may leave them.
   :workers (cond-> [(worker "W9" :done 1) (worker "W12" (if @running :working :done) 2) (worker "W3" :done 0)
                     ;; Cancelled before it ran: listed, but with no transcript to walk to.
                     {:id "W5" :thread "T7" :generation 1 :state :cancelled :conversation nil}]
              @queued (conj {:id "W13" :thread "T7" :generation 1 :state :queued :conversation nil}))})
(alter-var-root #'varv/call! (constantly (fn [{:keys [command]}] (case command :thread (thread-record) nil))))
(alter-var-root #'varv/fetch (constantly (fn [] {:sections {:sections [{:section :working :threads [(assoc (dissoc (thread-record) :workers) :milestone-seq 1 :read-seq 1)]}]} :header "Inbox" :lines []})))
(alter-var-root #'varv/fetch-progress (constantly (fn [_] [])))
(alter-var-root #'varv/pane (let [real varv/pane] (constantly (fn [s] (if (= 'read! s) (fn [& _]) (real s))))))

(defn settle
  "Run what the fibers post to the main loop until the Inbox is quiet."
  []
  (loop [quiet 0 n 0]
    (when (and (< quiet 5) (< n 200))
      (Thread/sleep 10)
      (let [q @t/inbox]
        (if (seq q)
          (do (reset! t/inbox clojure.lang.PersistentQueue/EMPTY)
              (doseq [f q] (f))
              (recur 0 (inc n)))
          (recur (inc quiet) (inc n)))))))

(defn buf [] (:name (t/buffer)))
(defn clip [s n] (subs s 0 (min n (count s))))
(defn details [] (varv/in-window (varv/window-of varv/thread-buf) #(tern.core/text 0 (tern.core/buf-len))))
(defn text [] (tern.core/text 0 (tern.core/buf-len)))
(defn shows [w] (and (= (str "*varv T7 " w "*") (buf)) (str/includes? (text) (str "I am " w))))
(defn transcripts [] (set (filter #(str/starts-with? % "*varv T7 ") (map :name (tern.core/buffers)))))

(defn open-inbox! []
  (varv/layout-split!)
  (varv/redraw!)
  (varv/refresh!)
  (settle)
  (varv/goto-line! varv/list-buf 1)
  (varv/follow-list!)
  (settle))

;; No Worker running: the latest to start, W12.
(open-inbox!)
(check "the details name the latest Worker" (str/includes? (details) "W12's transcript") (details))
(press "RET")
(settle)
(check "Enter opens the latest Worker, W12" (shows "W12") [(buf) (clip (text) 300)])
(check "the header lists the Workers in order, W12 marked"
       (re-find #"Workers  W3 done \w+ \d+ · W5 cancelled · W9 done \w+ \d+ · \[W12\] done \w+ \d+   \[w \]w" (second (str/split-lines (text))))
       (second (str/split-lines (text))))

;; [w walks back to the first, ]w forward to the latest; each replaces the last.
(doseq [w ["W9" "W3"]]
  (press "[ w") (settle)
  (check (str "[w steps back to " w ", past W5 with no transcript") (shows w) [(buf) (clip (text) 200)])
  (check "one transcript of the thread open" (= 1 (count (transcripts))) (transcripts)))
(press "[ w") (settle)
(check "[w on the first stays there" (shows "W3") (buf))
(doseq [w ["W9" "W12"]]
  (press "] w") (settle)
  (check (str "]w steps on to " w) (shows w) [(buf) (clip (text) 200)]))
(press "] w") (settle)
(check "]w on the latest stays there" (shows "W12") (buf))
(check "the help lists [w and ]w"
       (do (t/run-command "varv-inbox-help")
           (let [h (text)] (and (str/includes? h "varv-transcript-previous-worker") (str/includes? h "varv-transcript-next-worker")))))

;; A newer Worker still queued has no transcript: Enter opens the last that has one.
(reset! queued true)
(open-inbox!)
(press "RET")
(settle)
(check "Enter passes over the queued W13 to W12" (shows "W12") (buf))

;; The running Worker wins.
(reset! running "W12")
(open-inbox!)
(check "the details name the running Worker" (str/includes? (details) "W12's transcript") (details))
(press "RET")
(settle)
(check "Enter opens the running Worker, W12, not the queued W13" (shows "W12") (buf))
(press "] w") (settle)
(check "]w to a queued Worker says so and stays" (shows "W12") (buf))
(reset! running nil)
(press "g r") (settle)
(check "gr fetches the Workers again: W12 now done" (and (shows "W12") (str/includes? (text) "[W12] done")) (clip (text) 300))

(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (do (println "varv workers:" @passes "checks pass") (System/exit 0)))
