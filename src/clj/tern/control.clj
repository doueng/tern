(ns tern.control
  "Other programs reach this Tern here (T273): Cmd+F's window chooser in
  ~/guix (desktop/bin/winhint) lists its windows, buffers and views and
  shows the one picked. A loopback port, named in this Tern's
  $XDG_RUNTIME_DIR/tern/PID.edn as :control beside :rex-block (the Rex pane
  it runs in), takes one EDN request per line and answers with one EDN line:

    {:op :list}                         {:windows [{:index :buffer :name :current}]
                                         :buffers [{:handle :name :path :dirty :shown}]
                                         :views [{:module :id :title}]}
    {:op :window :index 1}              that window becomes the current one
    {:op :buffer :handle 3}             the window showing it, else this one shows it
    {:op :view :module :bbh :id \"router\"}  what the module opens for it

  Anything else, or one that fails, answers {:error message}. Work that
  touches the editor runs on the main loop (t/post!), which wakes for it.
  Modules offer views with (view-source! key list-fn open-fn)."
  (:require [clojure.edn :as edn]
            [tern.api :as t]
            [tern.reload :as reload]))

(defonce sources
  ;; Module key -> {:list (fn [] [{:id :title}]) :open (fn [id])}.
  (atom {}))

(defn view-source!
  "Module KEY's views: (LIST) returns [{:id :title}] (an empty one when it
  has none now), (OPEN id) shows one. Called from a module's init!."
  [key list-fn open-fn]
  (swap! sources assoc key {:list list-fn :open open-fn}))

(def wait-ms 3000)

(defn on-loop
  "(F) on the main loop; its value, or throws what it threw, or that the
  loop did not get to it in time."
  [f]
  (let [p (promise)]
    (t/post! #(deliver p (try {:ok (f)} (catch Throwable e {:error (or (ex-message e) (str e))}))))
    (let [{:keys [ok error] :as r} (deref p wait-ms ::late)]
      (cond (= ::late r) (throw (ex-info "Tern is busy" {}))
            error (throw (ex-info error {}))
            :else ok))))

(defn snapshot
  "The windows and buffers, as :list answers them. On the main loop."
  []
  (let [bufs (tern.core/buffers)
        name-of (into {} (map (juxt :handle :name)) bufs)
        wins (tern.core/windows)
        cur (tern.core/window)
        shown (set (map :buffer wins))]
    {:windows (mapv (fn [{:keys [index buffer]}]
                      {:index index :buffer buffer :name (name-of buffer) :current (= index cur)})
                    wins)
     :buffers (mapv (fn [b] (-> (select-keys b [:handle :name :path :dirty])
                                (assoc :shown (contains? shown (:handle b)))))
                    bufs)}))

(defn views
  "Every module's views now; a module whose list fails offers none."
  []
  (vec (for [[k {:keys [list]}] (sort-by key @sources)
             v (try (list) (catch Throwable _ nil))]
         (assoc (select-keys v [:id :title]) :module k))))

(defn show-buffer!
  "Buffer H in front: the window showing it becomes current, else this
  window shows it."
  [h]
  (when-not (some #(= h (:handle %)) (tern.core/buffers))
    (throw (ex-info (str "no buffer " h) {})))
  (if-let [w (some #(when (= h (:buffer %)) %) (tern.core/windows))]
    (tern.core/select-window! (:index w))
    (tern.core/show-buffer! h)))

(defn answer
  "The reply to REQUEST, a map."
  [{:keys [op index handle module id]}]
  (try
    (case op
      :list (assoc (on-loop snapshot) :views (on-loop views) :pid (:pid @reload/me))
      :window (do (on-loop #(tern.core/select-window! index)) {:ok true})
      :buffer (do (on-loop #(show-buffer! handle)) {:ok true})
      :view (let [{:keys [open]} (get @sources module)]
              (when-not open (throw (ex-info (str "no views from " module) {})))
              (on-loop #(open id))
              {:ok true})
      {:error (str "no op " (pr-str op))})
    (catch Throwable e {:error (or (ex-message e) (str e))})))

(defonce server (atom nil))

(defn- serve! [c]
  (try (let [in (java.io.BufferedReader. (java.io.InputStreamReader. (.getInputStream c) "UTF-8"))
             out (java.io.OutputStreamWriter. (.getOutputStream c) "UTF-8")
             req (try (edn/read-string (.readLine in)) (catch Throwable _ nil))
             reply (if (map? req) (answer req) {:error "send one EDN map on a line"})]
         (.write out (str (pr-str reply) "\n"))
         (.flush out))
       (catch Throwable _ nil)
       (finally (try (.close c) (catch Throwable _ nil)))))

(defn stop! []
  (when-let [s @server]
    (reset! server nil)
    (try (.close s) (catch Throwable _ nil))))

(defn start!
  "Listen on a loopback port and name it, and the Rex pane this Tern runs
  in, in PID.edn (tern.reload/register!)."
  []
  (when-not @server
    (let [s (java.net.ServerSocket. 0 50 (java.net.InetAddress/getByName "127.0.0.1"))]
      (reset! server s)
      (swap! reload/me assoc :control (.getLocalPort s)
             :rex-block (System/getenv "REX_BLOCK") :rex-session (System/getenv "REX_SESSION"))
      (reload/register!)
      (t/add-hook! :quit ::control stop!)
      (future
        (loop []
          (when-let [c (try (.accept s) (catch Throwable _ nil))]
            (future (serve! c))
            (recur)))))))
