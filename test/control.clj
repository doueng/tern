; tern.control: a window chooser lists this Tern's windows,
; buffers and views over its loopback port and shows the one it picks; a
; wake! ends the loop's wait for a key at once, and a runaway hook is stopped.
;   sleep 30 | XDG_RUNTIME_DIR=$(mktemp -d) REX_BLOCK=block:test TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/control.clj")'
(require '[clojure.edn :as edn] '[tern.api :as t] '[tern.reload :as reload] '[tern.control :as control])
(def fails (atom []))
(def n-checks (atom 0))
(defn check [what want got]
  (swap! n-checks inc)
  (when-not (= want got) (swap! fails conj [what :want want :got got])))
(when-not (System/getenv "XDG_RUNTIME_DIR") (println "FAIL: run with XDG_RUNTIME_DIR a temporary directory") (System/exit 2))

;; The loop, as tern.main runs posted work.
(defn run-posted! []
  (let [q @t/inbox]
    (reset! t/inbox clojure.lang.PersistentQueue/EMPTY)
    (doseq [f q] (f))))
(future (loop [] (run-posted!) (Thread/sleep 5) (recur)))

(reload/start!)
(control/start!)
(def registered (edn/read-string (slurp (str (reload/run-dir) "/" (:pid @reload/me) ".edn"))))
(def port (:control registered))
(check "PID.edn names the control port" true (pos-int? port))
(check "PID.edn names the Rex pane" "block:test" (:rex-block registered))

(defn ask [req]
  (with-open [s (java.net.Socket. "127.0.0.1" (int port))]
    (let [out (java.io.OutputStreamWriter. (.getOutputStream s) "UTF-8")
          in (java.io.BufferedReader. (java.io.InputStreamReader. (.getInputStream s) "UTF-8"))]
      (.write out (str (if (string? req) req (pr-str req)) "\n"))
      (.flush out)
      (edn/read-string (.readLine in)))))

(def dir (str (System/getenv "XDG_RUNTIME_DIR") "/files"))
(.mkdirs (java.io.File. dir))
(spit (str dir "/a.txt") "alpha\n")
(spit (str dir "/b.txt") "beta\n")
(spit (str dir "/c.txt") "gamma\n")
(def a (tern.core/open! (str dir "/a.txt")))
(tern.core/split-below! 6)
(def b (tern.core/open! (str dir "/b.txt")))
(def c (tern.core/open! (str dir "/c.txt")))
(tern.core/show-buffer! b)

(defn file [n] (str dir "/" n))
(def opened (atom nil))
(control/view-source! :test (fn [] [{:id "x" :title "The X view"}]) #(reset! opened %))
(control/view-source! :broken (fn [] (throw (ex-info "no" {}))) identity)

(let [{:keys [windows buffers views pid]} (ask {:op :list})
      by-name (into {} (map (juxt :name identity)) buffers)]
  (check "list: this Tern's pid" (:pid @reload/me) pid)
  (check "list: two windows" 2 (count windows))
  (check "list: the current window shows b.txt" [(file "b.txt")] (map :name (filter :current windows)))
  (check "list: the other shows a.txt" [(file "a.txt")] (map :name (remove :current windows)))
  (check "list: c.txt is a buffer no window shows" [false (file "c.txt")] ((juxt :shown :path) (by-name (file "c.txt"))))
  (check "list: a.txt is shown" true (:shown (by-name (file "a.txt"))))
  (check "list: views, a failing source offers none" [{:id "x" :title "The X view" :module :test}] views))

(let [other (:index (first (remove :current (:windows (ask {:op :list})))))]
  (check "window: answers ok" {:ok true} (ask {:op :window :index other}))
  (check "window: it is current" other (tern.core/window))
  (check "window: it shows a.txt" (file "a.txt") (:name (t/buffer))))

(check "buffer: a shown one" {:ok true} (ask {:op :buffer :handle b}))
(check "buffer: its window becomes current" (file "b.txt") (:name (t/buffer)))
(check "buffer: two windows still" 2 (count (tern.core/windows)))
(check "buffer: a hidden one" {:ok true} (ask {:op :buffer :handle c}))
(check "buffer: this window shows it" (file "c.txt") (:name (t/buffer)))
(check "buffer: no such one" true (string? (:error (ask {:op :buffer :handle 9999}))))

(check "view: answers ok" {:ok true} (ask {:op :view :module :test :id "x"}))
(check "view: the module opened it" "x" @opened)
(check "view: no such module" true (string? (:error (ask {:op :view :module :nope :id "x"}))))
(check "no such op" true (string? (:error (ask {:op :frob}))))
(check "not a map" true (string? (:error (ask "hello"))))

(check "varv offers no views in a Tern that does not show varv" nil ((requiring-resolve 'tern.mod.varv/views)))

;; wake! ends a wait for a key at once.
(future (Thread/sleep 100) (tern.core/wake!))
(let [t0 (System/currentTimeMillis)
      k (tern.core/read-key 5000)
      ms (- (System/currentTimeMillis) t0)]
  (check "wake!: read-key returns no key" nil k)
  (check "wake!: well before its 5 s" true (< ms 2000)))

;; A runaway hook is stopped by its 50 ms deadline, not the editor (the time
;; it took is ./check.sh --perf's; here only that it stopped).
(t/add-hook! :control-test ::runaway (fn [] (loop [i 0] (recur (inc i)))))
(let [t0 (System/currentTimeMillis)
      _ (t/run-hook :control-test)
      ms (- (System/currentTimeMillis) t0)]
  (check "a runaway hook is stopped" true (< ms 5000)))
(t/remove-hook! :control-test ::runaway)

(control/stop!)
(check "stop!: the port refuses" true (try (ask {:op :list}) false (catch Throwable _ true)))

(if (seq @fails)
  (do (doseq [f @fails] (println "FAIL" (pr-str f))) (System/exit 1))
  (do (println "control:" @n-checks "checks pass") (System/exit 0)))
