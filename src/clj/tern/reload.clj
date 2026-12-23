(ns tern.reload
  "init.clj loads at start, again when saved (t/reload-on-save!, on by
  default) and on SPC h r r. A load that fails puts the keys, commands,
  hooks, timers and modules back as they were and says where it failed.
  Each Tern registers in $XDG_RUNTIME_DIR/tern/PID.edn and watches
  request.edn beside it, so SPC h r r reaches every Tern and another program
  (a deploy script, say) can ask each to reload, or to restart on a new build in place
  (SPC q r), keeping its files."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [tern.api :as t]))

;; Config: ~/.config/tern/init.clj, and files it lists in (t/watch!).

(defn config-dir []
  (str (or (System/getenv "XDG_CONFIG_HOME") (str (System/getenv "HOME") "/.config")) "/tern"))

(defn init-file [] (str (config-dir) "/init.clj"))

(defn mtime [p] (let [f (java.io.File. (str p))] (when (.exists f) (.lastModified f))))

(defn short-path [p]
  (let [h (System/getenv "HOME")]
    (if (and h (str/starts-with? p (str h "/"))) (str "~" (subs p (count h))) p)))

(defn- skip-blank!
  "Reads past whitespace, commas and ; comments, so the reader's line is
  the line the next form starts on."
  [r]
  (loop []
    (let [c (.read r)]
      (cond (neg? c) nil
            (or (Character/isWhitespace (char c)) (= c (int \,))) (recur)
            (= c (int \;)) (do (loop [] (let [d (.read r)] (when-not (or (neg? d) (= d 10)) (recur)))) (recur))
            :else (.unread r c)))))

(defn load-forms!
  "Evaluates the file p form by form, as load-file does, knowing the line
  each form starts on: an error throws ex-info with {:file p :line n}."
  [p]
  (let [r (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. (slurp p)))]
    (binding [*ns* (create-ns 'user)
              *file* p]
      (loop []
        (skip-blank! r)
        (let [line (.getLineNumber r)
              at (fn [e] (ex-info (or (ex-message e) (str e)) {:file p :line line} e))
              form (try (read {:eof ::eof} r) (catch Throwable e (throw (at e))))]
          (when-not (= form ::eof)
            (try (eval form) (catch Throwable e (throw (at e))))
            (recur)))))))

(def ^:private state-atoms
  "What a config changes through tern.api: a failed load puts these back."
  [t/commands t/keymaps t/labels t/hooks t/timers t/module-table t/enabled t/settings])

(defonce status
  ;; The last load: {:at ms :ok? bool :error "file:line: msg" :ms took}.
  (atom nil))

(declare register! others)

(defn load-config!
  "Loads init.clj; how says why, for the message: :start, :saved, :key (SPC
  h r r here) or :request (another Tern, or a script's refresh). On an error the
  config before it stays, and the message names the file and line."
  ([] (load-config! :start true))
  ([how] (load-config! how true))
  ([how register?]
   (let [p (init-file)
         m (mtime p)]
     ;; Watched even while missing, so the first one loads once saved.
     (swap! t/watched assoc p m)
     (cond
       (nil? m)
       (when (= how :key) (t/message (str "no " (short-path p) ": SPC f p makes one")))

       :else
       (let [before (mapv deref state-atoms)
             t0 (System/nanoTime)
             took #(/ (- (System/nanoTime) t0) 1e6)]
         (try (reset! t/settings t/default-settings)
              (load-forms! p)
              (reset! status {:at (System/currentTimeMillis) :ok? true :ms (took) :mtime m})
              (t/message (if (= how :start)
                           (format "config loaded in %.1f ms" (took))
                           (str (format "config reloaded (%.1f ms)" (took))
                                (when (= how :key)
                                  (let [n (count (others))]
                                    (when (pos? n) (str "; " n " other Tern" (when (> n 1) "s") " too")))))))
              (catch Throwable e
                (doseq [[a v] (map vector state-atoms before)] (reset! a v))
                (let [{:keys [file line]} (ex-data e)
                      where (if line (str (short-path (or file p)) ":" line) (short-path p))
                      msg (str where ": " (or (ex-message e) (str e)))]
                  (reset! status {:at (System/currentTimeMillis) :ok? false :error msg :mtime m})
                  (t/error-message (str msg "; kept the old config")))))
         (when register? (register!))
         (:ok? @status))))))

(defn check-reload!
  "init.clj, when saved, loads again (unless t/reload-on-save! turned that
  off); a watched file runs the :file-changed hook."
  []
  (doseq [[p m] @t/watched]
    (let [now (mtime p)]
      (when (not= m now)
        (swap! t/watched assoc p now)
        (cond (not (or (= p (init-file)) (@t/config-files p))) (t/run-hook :file-changed p)
              (nil? now) nil
              (:reload-on-save @t/settings) (load-config! :saved)
              :else (t/message (str (short-path p) " changed: SPC h r r reloads the config")))))))

;; Every running Tern: PID.edn says what each runs and how its last load
;; and restart went; request.edn asks them all to reload or refresh.

(defn run-dir []
  (str (or (System/getenv "XDG_RUNTIME_DIR") (str "/tmp/tern-" (System/getProperty "user.name"))) "/tern"))

(defn- real [p]
  (try (str (.toRealPath (.toPath (java.io.File. (str p))) (make-array java.nio.file.LinkOption 0)))
       (catch Throwable _ nil)))

(defn- executable? [p] (let [f (java.io.File. (str p))] (and (.isFile f) (.canExecute f))))

(defn- on-path [name]
  (some #(let [f (str % "/" name)] (when (executable? f) f))
        (str/split (or (System/getenv "PATH") "") #":")))

(defn- launcher
  "The path this Tern was started by, links kept, so a restart runs what
  it names now: TERN_EXE, else argv[0] (by its path, or on PATH) when it
  leads to the running binary, else tern on PATH. Rex runs the Inbox's
  Tern with argv[0] varv, which on PATH is varv's CLI, not Tern."
  [argv0 cwd exe]
  (let [path-of (fn [a] (when a
                          (if (str/includes? a "/")
                            (.getPath (.getAbsoluteFile (if (str/starts-with? a "/") (java.io.File. a) (java.io.File. (str cwd) a))))
                            (on-path a))))]
    (or (System/getenv "TERN_EXE")
        (some #(when (and % (= exe (real %))) %) [(path-of argv0) (on-path "tern")])
        (on-path "tern")
        exe)))

(defonce me
  ;; {:pid :exe :exe-mtime :launcher :argv0 :started}, set by start!.
  (atom nil))

(defonce restart-status (atom nil))
(defonce handled (atom nil))

(defonce due
  ;; True when a refresh found this Tern busy: it restarts once it is idle.
  (atom false))

(defonce last-key (atom 0))

(def quiet-ms "How long without a key before a due restart." 2000)

(defn key-seen! [] (reset! last-key (System/currentTimeMillis)))

(defn- write-atomic! [path s]
  (let [tmp (java.io.File. (str path ".tmp"))]
    (spit tmp s)
    (.renameTo tmp (java.io.File. (str path)))))

(defn register!
  "Writes PID.edn: what this Tern runs and how its last load went."
  []
  (when-let [{:keys [pid] :as m} @me]
    (try (.mkdirs (java.io.File. (run-dir)))
         (write-atomic! (str (run-dir) "/" pid ".edn")
                        (pr-str (assoc m :config @status :restart @restart-status :handled @handled
                                       :varv (or (System/getenv "TERN_VARV") (System/getenv "TERN_BBH"))
                                       :utkik (System/getenv "TERN_UTKIK") :init (init-file))))
         (catch Throwable _ nil))))

(defn unregister! []
  (when-let [{:keys [pid]} @me]
    (.delete (java.io.File. (str (run-dir) "/" pid ".edn")))))

(defn- alive? [pid] (.exists (java.io.File. (str "/proc/" pid))))

(defn others
  "The other running Terns' PID.edn maps."
  []
  (let [mine (:pid @me)]
    (for [f (or (.listFiles (java.io.File. (run-dir))) [])
          :let [n (.getName f)
                pid (some-> (re-find #"^(\d+)\.edn$" n) second parse-long)]
          :when (and pid (not= pid mine) (alive? pid))]
      (or (try (edn/read-string (slurp f)) (catch Throwable _ nil)) {:pid pid}))))

(defn request-file [] (str (run-dir) "/request.edn"))

(defn read-request []
  (try (edn/read-string (slurp (request-file))) (catch Throwable _ nil)))

(defn request!
  "Asks every running Tern to :reload its config, or to :refresh (reload,
  and restart on a new build when idle). Returns the request's id."
  [op]
  (let [id (str (System/currentTimeMillis) "-" (or (:pid @me) 0))]
    (.mkdirs (java.io.File. (run-dir)))
    (write-atomic! (request-file) (pr-str {:id id :op op :from (:pid @me)}))
    (reset! handled id)
    (register!)
    id))

(defn new-build
  "The build a restart would run, when it is not the one running: the
  launcher resolves to another file, or the same file changed."
  []
  (let [{:keys [launcher exe exe-mtime]} @me
        now (real launcher)]
    (when (and now (or (not= now exe) (not= (mtime now) exe-mtime)))
      now)))

;; Restart in place: exec the launcher with --restore FILE, which reopens
;; the file buffers at their cursors. Text typed in a buffer without a file
;; would be lost, so that refuses.

(defn session
  "The file buffers, each with its cursor, and the current one."
  []
  (let [cur (t/buffer)
        files (vec (for [b (tern.core/buffers) :when (:path b)]
                     (do (tern.core/show-buffer! (:handle b))
                         {:path (:path b) :cursor (tern.core/cursor)})))]
    (tern.core/show-buffer! (:handle cur))
    {:files files :current (:path cur)}))

(defn restore!
  "Opens the session file f wrote, then deletes it."
  [f]
  (when-let [{:keys [files current]} (try (edn/read-string (slurp f)) (catch Throwable _ nil))]
    (.delete (java.io.File. (str f)))
    (doseq [{:keys [path cursor]} files]
      (when (.exists (java.io.File. (str path)))
        (tern.core/open! path)
        (try (tern.core/set-cursor! cursor) (catch Throwable _ nil))))
    (when (and current (.exists (java.io.File. (str current))))
      (when-let [b (some #(when (= current (:path %)) %) (tern.core/buffers))]
        (tern.core/show-buffer! (:handle b))))
    (t/message (str "restarted on the new build, " (count files) " file" (when (not= 1 (count files)) "s") " back"))))

(defn refusal
  "Why this Tern should not restart now, or nil. auto? (asked by make
  refresh, not by you) also waits for Normal mode with no keys pending."
  [auto? pending?]
  (let [unsaved (seq (filter :dirty (tern.core/buffers)))
        {:keys [launcher]} @me]
    (cond (and auto? (or pending? (not= :normal (tern.core/mode)) (not= :idle (tern.core/state))))
          "busy: not idle in Normal mode"
          unsaved (str "unsaved text in " (str/join ", " (map :name unsaved)))
          (not (executable? launcher)) (str "no Tern at " launcher))))

(defn restart!
  "Restarts this Tern on the build its launcher names now, in place (same
  pid and terminal), reopening its file buffers at their cursors. Saves
  file buffers first; refuses while a buffer without a file has typed text."
  [& {:keys [auto? pending? register?] :or {register? true}}]
  (when (and (some #(and (:dirty %) (:path %)) (tern.core/buffers))
             (not (and auto? (refusal auto? pending?))))
    (t/ex! "wa"))
  (if-let [why (refusal auto? pending?)]
    (do (when auto? (reset! due true))
        (reset! restart-status (cond-> {:at (System/currentTimeMillis) :refused why}
                                 auto? (assoc :due true)))
        (when register? (register!))
        (if auto?
          (t/message (str "restart: " why "; it restarts on the new build once idle, SPC q r does now"))
          (t/error-message (str "restart: " why)))
        nil)
    ;; A Tern the terminal can resume (tern.resume) restarts on its own
    ;; state file, so the terminal's record still names the right file.
    (let [resume-file ((requiring-resolve 'tern.resume/file))
          f (or resume-file (str (run-dir) "/restore-" (:pid @me) ".edn"))
          {:keys [launcher argv0]} @me]
      (.mkdirs (java.io.File. (run-dir)))
      (spit f (pr-str (session)))
      (t/run-hook :quit)
      (reset! restart-status {:at (System/currentTimeMillis) :exec launcher})
      (register!)
      (tern.core/exec! launcher [(or argv0 "tern") (if resume-file "--resume" "--restore") f]))))

(defn- handle-request! [{:keys [id op]} pending?]
  (reset! handled id)
  (load-config! :request false)
  (when (= op :refresh)
    (when (new-build)
      (restart! :auto? true :pending? pending? :register? false)))
  (register!))

(defn- check-due!
  "The restart a refresh asked for while this Tern was busy, now that it is
  idle and no key came for quiet-ms. Keeps @due true if restart! refuses."
  [pending?]
  (when (and @due (>= (- (System/currentTimeMillis) @last-key) quiet-ms) (not (refusal true pending?)))
    (if (new-build)
      (when (restart! :auto? true :pending? pending?)
        (reset! due false))
      (reset! due false))))

(defonce request-mtime (atom nil))

(defn check-requests!
  "A new request.edn from another Tern or a script: act on it once. A
  restart it asked for in vain is tried again when this Tern is idle."
  [pending?]
  (let [m (mtime (request-file))]
    (when (not= m @request-mtime)
      (reset! request-mtime m)
      (let [r (read-request)]
        (when (and (:id r) (not= (:id r) @handled))
          (handle-request! r pending?)))))
  (check-due! pending?))

(defn start!
  "At start: who this Tern is, registered; requests made before it
  started are not its."
  []
  (let [cmdline (try (slurp "/proc/self/cmdline") (catch Throwable _ ""))
        argv0 (first (str/split cmdline #"\x00"))
        exe (real "/proc/self/exe")]
    (reset! me {:pid (.pid (java.lang.ProcessHandle/current)) :exe exe :exe-mtime (mtime exe)
                :launcher (launcher argv0 (System/getProperty "user.dir") exe) :argv0 argv0
                :started (System/currentTimeMillis)})
    (reset! request-mtime (mtime (request-file)))
    (reset! handled (:id (read-request)))
    (register!)
    (t/add-hook! :quit ::registry unregister!)))
