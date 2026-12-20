
;; The Inbox's cursor stays on its row after an action that re-sorts the
;; list: r on an unread thread moves it out of the new section, and the
;; cursor lands on the thread that now holds the row, not on the moved one.
;; Pressing r again and again reads consecutive rows. A fake controller
;; stands in for varv's; it ignores :shown, so this checks the row anchor an
;; action falls back on when the list is not held (since T633 r, m, U and M
;; hold it: test/varv/inbox_hold_prop.clj).
;;   TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/varv/inbox_cursor_test.clj")'
(require '[clojure.string :as str] '[tern.api :as t] '[tern.main] '[tern.default] '[tern.mod.org])
(load-file "src/clj/tern/mod/varv.clj") ; this checkout's module, not the build's
(require '[tern.mod.varv :as varv])
(tern.default/init!)
(t/modules! :org)
(varv/bind-keys!)
(def fails (atom []))
(def passes (atom 0))
(defn check [what ok & [info]]
  (if ok (swap! passes inc) (swap! fails conj [what info])))
(defn press [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))

;; The fake controller: unread threads in :new on top, read ones under them.
(def ids ["T1" "T2" "T3" "T4" "T5" "T6"])
(def read (atom #{}))
(def approved (atom #{}))
(defn thread [id] {:id id :title (str "thread " id) :milestone-seq 1 :read-seq (if (@read id) 1 0)})
(defn sections []
  {:sections [{:section :new :threads (vec (for [id ids :when (not (@read id))] (thread id)))}
              {:section :done :threads (vec (for [id ids :when (@read id)] (thread id)))}]})
(def real-pane varv/pane)
(alter-var-root #'varv/fetch (constantly (fn [] {:sections (sections) :header "Inbox" :lines []})))
(alter-var-root #'varv/fetch-progress (constantly (fn [_] [])))
(alter-var-root #'varv/pane (constantly (fn [s] (case s
                                                    read! (fn [ts r] (swap! read (if r into #(apply disj %1 %2)) (if (= ["all"] ts) ids ts)))
                                                    (real-pane s)))))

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

(defn line [] (first (tern.core/line-col)))
(defn here-id [] (:thread (varv/here)))

(varv/layout-split!)
(varv/redraw!)
(varv/refresh!)
(settle)
(check "the list is current" (varv/current? varv/list-buf))
(varv/goto-line! varv/list-buf 0)
(varv/follow-list!)
(check "the cursor starts on T1, the first row" (and (= 0 (line)) (= "T1" (here-id))) [(line) (here-id)])
(doseq [[i id] (map-indexed vector ids)]
  (press "r")
  (settle)
  (check (str "r marks " id " read") (@read id) @read)
  (when (< i (dec (count ids)))
    (check (str "after r on " id ", the cursor stays on the first row") (= 0 (line)) (line))
    (check (str "and is on the next unread thread, " (get ids (inc i))) (= (get ids (inc i)) (here-id) (:selected @varv/inbox))
           [(here-id) (:selected @varv/inbox)])))
(check "after the last, the cursor stays on the first row too, on the first read thread" (and (= 0 (line)) (= "T1" (here-id))) [(line) (here-id)])

;; At the end of the list the row clamps to the last thread.
(reset! read #{})
(varv/refresh!)
(settle)
(varv/goto-line! varv/list-buf (dec (count ids)))
(varv/follow-list!)
(check "on the last row, T6" (= "T6" (here-id)) (here-id))
(reset! read #{"T1" "T2" "T3" "T4" "T5"})
(press "r")
(settle)
(check "r on the last row keeps the cursor there" (= (dec (count ids)) (line)) (line))

;; M (all read) keeps the row too.
(reset! read #{})
(varv/refresh!)
(settle)
(varv/goto-line! varv/list-buf 2)
(varv/follow-list!)
(press "M")
(settle)
(check "M marks every thread read" (= (set ids) @read) @read)
(check "M keeps the cursor on its row" (= 2 (line)) (line))
(check "the selection is the thread on that row" (= (here-id) (:selected @varv/inbox)) [(here-id) (:selected @varv/inbox)])

;; j and k still move the selection, and a refresh with no action keeps the thread.
(reset! read #{})
(varv/refresh!)
(settle)
(varv/goto-line! varv/list-buf 1)
(varv/follow-list!)
(swap! read conj "T1")
(varv/refresh!)
(settle)
(check "a refresh nobody asked for follows the selected thread" (= "T2" (here-id) (:selected @varv/inbox)) [(here-id) (line)])

(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (do (println "varv inbox cursor:" @passes "checks pass") (System/exit 0)))
