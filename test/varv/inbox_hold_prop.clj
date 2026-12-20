
;; T633: the Inbox list stays put after r. Reading a new thread whose work
;; is done moves it, in the controller, from New to Quiet, so before T633
;; every row under it shifted, the cursor (T390) landed on the next thread
;; and the list scrolled. Now r, m, U and M hold the order the list shows
;; (the controller's varv.super.model/hold, as the web page does while j and
;; k step) until g r, the Inbox opened again, or a thread it has not shown.
;;
;; A stateful property: random Inboxes and random runs of r, m, U, M, j, k,
;; g r, pushes that change a thread and new threads, pressed into the real
;; Tern module. A small model of the list (the rows, the hold, the cursor's
;; thread) is the oracle, checked after every step. The fake controller
;; answers over the client's transport seam with sections built by a section
;; rule like varv's (waiting, new while unread, working, quiet), ordered by
;; varv.super.model/section-order and held by varv.super.model/hold itself.
;;   XDG_DATA_HOME=$(mktemp -d) TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/varv/inbox_hold_prop.clj")'
;; TERN_PROP_SEED replays a seed and TERN_PROP_TRIALS sets the count.
(require '[clojure.string :as str] '[tern.api :as t] '[tern.main] '[tern.default] '[tern.mod.org]
         '[clojure.test.check :as tc] '[clojure.test.check.generators :as gen] '[clojure.test.check.properties :as prop])
(load-file "src/clj/tern/mod/varv.clj") ; this checkout's module, not the build's
(require '[tern.mod.varv :as varv])
(tern.default/init!)
(t/modules! :org)
(varv/bind-keys!)
(varv/load-varv!)
(require '[varv.super.model :as model] '[varv.super.client])
(when-not (some-> (System/getenv "XDG_DATA_HOME") (str/starts-with? "/tmp"))
  (println "set XDG_DATA_HOME to a scratch directory, so the Inbox's client state stays out of yours")
  (System/exit 2))
(def inbox0 @varv/inbox)
;; No frame is drawn here, so the window's scroll is not observed directly:
;; a frame scrolls from the text and the cursor line, so the same rows and
;; the same cursor line after r give the same scroll.
(defn finish! [code & lines]
  (doseq [l lines] (println l))
  (System/exit code))

;;; The fake controller: {:threads {id {:exec :waiting|:working|:done :read bool}}}.

(def ctl (atom {:threads {}}))
(def fetched (atom 0)) ; the Inbox's fetches (:sections with :final) answered

(defn num-of [id] (parse-long (subs id 1)))
(defn section-of [{:keys [exec read]}]
  (cond (= :waiting exec) :waiting (not read) :new (= :working exec) :working :else :quiet))
(defn row [id {:keys [exec read] :as t}]
  {:id id :title (str "thread " id) :milestone-seq 1 :read-seq (if read 1 0)
   :status ({:waiting :on-you :working :working} exec :quiet) :asks [] :followups []})
(defn ctl-sections []
  (let [ts (:threads @ctl)
        by (group-by (comp section-of ts) (sort-by (comp - num-of) (keys ts)))]
    (vec (for [s model/section-order :when (seq (by s))] {:section s :title (name s) :threads (mapv #(row % (ts %)) (by s))}))))
(defn ctl-order [] (mapv :id (mapcat :threads (ctl-sections))))

(defn serve [{:keys [command args]}]
  (case command
    :sections (let [ss (ctl-sections)
                    held (when (:shown args) (model/hold (:shown args) ss))]
                (when (contains? args :final) (swap! fetched inc))
                {:ok {:sections (or (:sections held) ss) :badge 0 :needs-you [] :order (model/order ss) :fresh (or (:fresh held) 0)}})
    :read! (do (swap! ctl update :threads
                      (fn [ts] (reduce #(update %1 %2 assoc :read (:read args)) ts (:threads args))))
               {:ok true})
    :thread {:ok {:id (:id args) :events []}}
    :events {:ok []}
    {:ok nil}))
;; test-hygiene: ok, controller transport: the socket call to varv's controller, answered by the fake above.
(alter-var-root #'varv.super.client/call! (constantly (fn ([r] (serve r)) ([_ r] (serve r)))))

;;; Settling: run what the fibers post to the main loop, waiting on the posts
;;; themselves, until no fetch, detail load or selection write is in flight.

(defn posted
  "Wait for something on the main loop's queue, at most MS; whether it came."
  [ms]
  (let [p (promise)]
    (add-watch t/inbox ::settle (fn [_ _ _ q] (when (seq q) (deliver p true))))
    (try (when (seq @t/inbox) (deliver p true))
         (deref p ms false)
         (finally (remove-watch t/inbox ::settle)))))

(defn drain! []
  (let [q @t/inbox]
    (reset! t/inbox clojure.lang.PersistentQueue/EMPTY)
    (doseq [f q] (f))
    (seq q)))

(defn busy? []
  (or (seq @t/inbox) (not= :idle @@#'varv/refreshing)
      (:running @@#'varv/detail-loader) (:running @@#'varv/tell-state)))

(defn settle!
  "Until quiet, having seen at least FETCHES more Inbox fetches answered;
  "
  [fetches]
  (let [goal (+ @fetched fetches)]
    (loop [n 0]
      (drain!)
      (cond (and (>= @fetched goal) (not (busy?))) true
            (> n 400) (throw (ex-info "the Inbox did not settle" {:goal goal :fetched @fetched}))
            :else (do (posted 2000) (recur (inc n)))))))

(defn press [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))
(defn line [] (first (tern.core/line-col)))
(defn here-id [] (:thread (varv/here)))
(defn row-ids [] (filterv string? (:list-ids @varv/inbox)))

;;; The model: the rows the list shows, the order held (or nil) and the
;;; cursor's thread.

(defn shown [{:keys [held]}] (or held (ctl-order)))
(defn release [m] (assoc m :held nil))
(defn hold [m] (update m :held #(or % (ctl-order))))

(def reach (atom #{}))
(defn reached! [k] (swap! reach conj k))

(defn step!
  "Command C in Tern and in model M; the model after it."
  [m [kind arg]]
  (let [cur (:cur m)]
    (case kind
      (:r :U :M)
      (let [m' (hold m)]
        (case kind
          :r (swap! ctl assoc-in [:threads cur :read] true)
          :U (swap! ctl assoc-in [:threads cur :read] false)
          :M (swap! ctl update :threads update-vals #(assoc % :read true)))
        (when (not= (ctl-order) (:held m')) (reached! :read-moves-a-row))
        (when (:held m) (reached! :read-while-held))
        m')
      :j (assoc m :cur (let [ids (shown m) i (.indexOf ids cur)] (get ids (min (inc i) (dec (count ids))))))
      :k (assoc m :cur (let [ids (shown m) i (.indexOf ids cur)] (get ids (max (dec i) 0))))
      :gr (do (when (:held m) (reached! :g-r-releases)) (release m))
      :push (let [ids (sort-by num-of (keys (:threads @ctl)))
                  id (nth ids (mod (first arg) (count ids)))]
              (swap! ctl update-in [:threads id] merge (second arg))
              (when (and (:held m) (not= (ctl-order) (:held m))) (reached! :push-while-held-reorders))
              m)
      :new (let [id (str "T" (inc (apply max (map num-of (keys (:threads @ctl))))))]
             (swap! ctl assoc-in [:threads id] arg)
             (when (:held m) (reached! :new-thread-releases))
             (release m)))))

(defn press-for [[kind]] ({:r "r" :U "U" :M "M" :j "j" :k "k" :gr "g r"} kind))

(def failure (atom nil))

(defn check-step [m c before]
  (let [rows (row-ids)
        want (vec (filter (set (ctl-order)) (shown m)))
        probs (cond-> []
                (not= want rows) (conj [:rows want rows])
                (not= (:cur m) (here-id) (:selected @varv/inbox)) (conj [:cursor (:cur m) (here-id) (:selected @varv/inbox)])
                (and (#{:r :U :M} (first c)) (not= (:line before) (line))) (conj [:line-moved (:line before) (line)]))]
    (when (seq probs) (reset! failure {:after c :problems probs}))
    (empty? probs)))

(defn run-case [{:keys [threads rows start]} cmds]
  (reset! ctl {:threads (into {} (map-indexed (fn [i t] [(str "T" (inc i)) t]) threads))})
  (reset! varv/inbox inbox0)
  (varv/list-rows! rows)
  (varv/layout-split!)
  (varv/redraw!)
  (varv/refresh!)
  (settle! 1)
  (let [ids (ctl-order)
        cur (nth ids (mod start (count ids)))]
    (varv/goto-line! varv/list-buf (.indexOf (:list-ids @varv/inbox) cur))
    (varv/follow-list!)
    (settle! 0)
    (loop [m {:held nil :cur cur} [c & more] cmds]
      (if-not c
        true
        (let [before {:line (line)}
              m' (step! m c)]
          (if-let [k (press-for c)]
            (do (press k) (settle! (if (#{:j :k} (first c)) 0 1)))
            (do (varv/refresh!) (settle! 1)))
          (if (check-step m' c before) (recur m' more) false))))))

;;; Generators, swarm style: each case draws its commands and their weights.

(def gen-thread
  (gen/let [exec (gen/frequency [[1 (gen/return :waiting)] [2 (gen/return :working)] [4 (gen/return :done)]])
            read gen/boolean]
    {:exec exec :read read}))

(def cmd-gens
  {:r (gen/return [:r]) :U (gen/return [:U]) :M (gen/return [:M]) :j (gen/return [:j]) :k (gen/return [:k])
   :gr (gen/return [:gr])
   :push (gen/fmap (fn [x] [:push x])
                   (gen/tuple gen/nat (gen/one-of [(gen/fmap (fn [e] {:exec e}) (gen/elements [:waiting :working :done]))
                                                   (gen/return {:read false})])))
   :new (gen/fmap (fn [t] [:new t]) gen-thread)})

(def gen-case
  (gen/let [n (gen/frequency [[1 (gen/elements [1 2 3])] [3 (gen/choose 4 12)] [2 (gen/choose 13 30)]])
            threads (gen/vector gen-thread n)
            rows (gen/elements [3 4 8 10 30])
            start gen/nat
            active (gen/not-empty (gen/set (gen/elements (keys cmd-gens))))
            weights (gen/vector (gen/choose 1 10) (count active))
            len (gen/frequency [[3 (gen/choose 1 8)] [2 (gen/choose 9 30)] [1 (gen/choose 31 60)]])
            cmds (gen/vector (gen/frequency (mapv (fn [w a] [w (cmd-gens a)]) weights (vec active))) len)]
    {:init {:threads threads :rows rows :start start} :cmds cmds}))

(def seed (or (some-> (System/getenv "TERN_PROP_SEED") parse-long) (System/currentTimeMillis)))
(def trials (or (some-> (System/getenv "TERN_PROP_TRIALS") parse-long) 60))
(def claims #{:read-moves-a-row :read-while-held :g-r-releases :push-while-held-reorders :new-thread-releases})

(let [r (tc/quick-check trials (prop/for-all [c gen-case] (run-case (:init c) (:cmds c))) :seed seed :max-size 60)
      missed (remove @reach claims)]
  (cond (not (:pass? r))
        (finish! 1 (str "FAIL seed " seed " (TERN_PROP_SEED replays it)")
                 (str "shrunk: " (pr-str (get-in r [:shrunk :smallest])))
                 (str "last failure: " (pr-str @failure)))
        (seq missed)
        (finish! 1 (str "FAIL seed " seed ": never reached " (pr-str (vec missed)) " in " trials " cases; reached " (pr-str (sort @reach))))
        :else
        (finish! 0 (str "varv inbox hold: " trials " cases pass, seed " seed ", reached " (pr-str (sort @reach))))))
