(ns tern.resume
  "Program resume (OSC 7577, https://www.superlogical.com/rex/docs/build/program-resume):
  a Tern in a terminal that supports it (Rex puts a token in OSC7577_TOKEN)
  reports `tern --resume FILE` with its directory, so after the terminal or
  the machine restarts the terminal can run it again and the same files open
  at the same places. FILE is this Tern's own state file under
  $XDG_STATE_HOME/tern/resume, in tern --restore's shape ({:files [{:path
  :cursor}] :current}); Tern rewrites it when its files, current file or
  cursor change, and deletes it and sends clear when you quit. A Tern that
  dies with its terminal (SIGHUP) sends nothing, so it comes back.

  Nothing happens without a well-formed token, in a pair's bottom pane
  (tern --attach) or in varv's or utkik's views (TERN_VARV, TERN_UTKIK:
  they report for them)."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [tern.api :as t]))

(def token-var "OSC7577_TOKEN")
(def max-age-ms "State files untouched this long go (the spec's 30 days)." (* 30 24 3600 1000))

(defn token
  "The terminal's token in ENV, or nil when missing or malformed."
  [env]
  (let [s (get env token-var)]
    (when (and s (re-matches #"[A-Za-z0-9_-]{22,64}" s)) s)))

(defn- b64 [^String s] (.encodeToString (java.util.Base64/getEncoder) (.getBytes s "UTF-8")))

(defn- hex-sha256 [^String s]
  (let [d (.digest (java.security.MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) d))))

(defn- reportable? [s] (and (string? s) (not (re-find #"[\x00-\x1f\x7f-\x9f]" s))))

(defn sequence-for
  "The OSC 7577 sequence for REPORT ({:pid :time :argv [..] :cwd dir} or
  {:pid :time :clear true}) signed with TOKEN; nil when it cannot travel
  (a control character, a relative cwd, past 2048 bytes)."
  [{:keys [pid time argv cwd clear]} token]
  (let [body (cond
               clear (str "pid=" pid ":time=" time ":clear=1")
               (and (seq argv) (every? reportable? argv)
                    (or (nil? cwd) (and (reportable? cwd) (str/starts-with? cwd "/"))))
               (str "pid=" pid ":time=" time ":argv=" (str/join "," (map b64 argv))
                    (when cwd (str ":cwd=" (b64 cwd)))))
        s (when body (str "\u001b]7577;" body ":mac=" (hex-sha256 (str body ":" token)) "\u001b\\"))]
    (when (and s (<= (count (.getBytes ^String s "UTF-8")) 2048)) s)))

(defn dir []
  (str (or (not-empty (System/getenv "XDG_STATE_HOME")) (str (System/getenv "HOME") "/.local/state")) "/tern/resume"))

(defonce state
  ;; nil, or {:file this Tern's state file :token :saved what it last wrote
  ;; :cursors {path cursor} seen while each was current}.
  (atom nil))

(defn file [] (:file @state))

(defn- now-s [] (quot (System/currentTimeMillis) 1000))
(defn- pid [] (.pid (java.lang.ProcessHandle/current)))

(defn- abs [p] (.getAbsolutePath (java.io.File. (str p))))

(defn- chmod! [p mode]
  (java.nio.file.Files/setPosixFilePermissions (.toPath (java.io.File. (str p)))
                                               (java.nio.file.attribute.PosixFilePermissions/fromString mode)))

(defn- private-dir! [d]
  (.mkdirs (java.io.File. (str d)))
  (chmod! d "rwx------"))

(defn- write-private! [path s]
  (let [tmp (java.io.File. (str path ".tmp"))]
    (spit tmp "")
    (chmod! tmp "rw-------")
    (spit tmp s)
    (.renameTo tmp (java.io.File. (str path)))))

(defn read-session
  "FILE's session, or nil when it is missing or unreadable."
  [f]
  (try (let [m (edn/read-string (slurp (str f)))] (when (map? m) m)) (catch Throwable _ nil)))

(defn session
  "The files to bring back: each file buffer with the cursor it had when
  last current (the current one's now), and the current file."
  []
  (let [cur (t/buffer)
        cursors (cond-> (:cursors @state) (:path cur) (assoc (abs (:path cur)) (tern.core/cursor)))]
    {:files (vec (for [b (tern.core/buffers) :when (:path b) :let [p (abs (:path b))]]
                   {:path p :cursor (get cursors p 0)}))
     :current (some-> (:path cur) abs)}))

(defonce ^:private facts-ring (atom nil))
(defonce ^:private facts-ring-tried? (atom false))

(defn- facts-fn [sym]
  (when-let [ns-obj (find-ns 'snabb.facts)]
    (ns-resolve ns-obj sym)))

(defn- ensure-facts-ring! []
  (when (and (find-ns 'snabb.facts) (not= "1" (System/getenv "VIRKE_FACTS_DISABLE")))
    (or @facts-ring
        (when-not @facts-ring-tried?
          (reset! facts-ring-tried? true)
          (try
            (let [rh ((facts-fn 'ring-open) "tern" 6)]
              (reset! facts-ring rh)
              rh)
            (catch Throwable _ nil))))))

(defn- pane-entity-id []
  (when-let [eid-fn (facts-fn 'entity-id)]
    (eid-fn "tern/pane" (or (System/getenv "KAJ_PANE")
                            (some-> (file) str)
                            (str "pid-" (pid))))))

(defn emit-facts-session!
  "Emit tern session/cursor keyframe to virke.facts SPSC ring alongside resume/*.edn."
  [s]
  (when-let [rh (ensure-facts-ring!)]
    (when-let [push! (facts-fn 'ring-push!)]
      (when-let [eid (pane-entity-id)]
        (try
          (push! rh eid :tern/session s :keyframe)
          (when-let [cur (:current s)]
            (push! rh eid :tern/active-file cur :keyframe)
            (when-let [c (some #(when (= cur (:path %)) (:cursor %)) (:files s))]
              (push! rh eid :tern/cursor (long c) :keyframe)))
          (push! rh eid :tern/cwd (System/getProperty "user.dir") :keyframe)
          (catch Throwable _ nil))))))

(defn save!
  "Writes the session when it changed since the last write."
  []
  (when-let [f (file)]
    (let [cur (t/buffer)]
      (when (:path cur) (swap! state assoc-in [:cursors (abs (:path cur))] (tern.core/cursor))))
    (let [s (session)]
      (when (not= s (:saved @state))
        (write-private! f (pr-str s))
        (emit-facts-session! s)
        (swap! state assoc :saved s)))))

(defn open-session!
  "Opens SESSION's files that still exist at their cursors, the current one
  last. Returns how many opened."
  [{:keys [files current]}]
  (let [n (count (for [{:keys [path cursor]} files
                       :when (.exists (java.io.File. (str path)))]
                   (do (tern.core/open! path)
                       (try (tern.core/set-cursor! cursor) (catch Throwable _ nil))
                       path)))]
    (when-let [b (and current (some #(when (= current (some-> (:path %) abs)) %) (tern.core/buffers)))]
      (tern.core/show-buffer! (:handle b)))
    n))

(defn report!
  "Tells the terminal how to bring this Tern back."
  []
  (when-let [{:keys [file token]} @state]
    (when-let [s (sequence-for {:pid (pid) :time (now-s) :argv ["tern" "--resume" file]
                                :cwd (System/getProperty "user.dir")}
                               token)]
      (tern.core/term-write! s))))

(defn quit!
  "You quit: the terminal forgets this Tern and its state file goes."
  []
  (when-let [{:keys [file token]} @state]
    (when-let [s (sequence-for {:pid (pid) :time (now-s) :clear true} token)]
      (tern.core/term-write! s))
    (.delete (java.io.File. (str file)))
    (reset! state nil)))

(defn- prune!
  "State files no Tern has saved or loaded for max-age-ms."
  [keep]
  (let [old (- (System/currentTimeMillis) max-age-ms)]
    (doseq [f (or (.listFiles (java.io.File. (dir))) [])
            :when (and (str/ends-with? (.getName f) ".edn") (not= (str f) keep) (< (.lastModified f) old))]
      (.delete f))))

(defn- new-file []
  (let [r (java.security.SecureRandom.)]
    (str (dir) "/" (apply str (repeatedly 16 #(Integer/toHexString (.nextInt r 16)))) ".edn")))

(defn start!
  "At start, with FILE from tern --resume FILE (or nil): when the terminal
  supports resume, take FILE (or a new one) as this Tern's state file,
  report, and save the session every second it changes."
  [f]
  (when-let [tok (and (not (System/getenv "TERN_VARV")) (not (System/getenv "TERN_BBH")) (not (System/getenv "TERN_UTKIK"))
                      (token (System/getenv)))]
    (let [f (or (when (and f (str/starts-with? (str f) (str (dir) "/"))) (str f)) (new-file))]
      (private-dir! (dir))
      (prune! f)
      (reset! state {:file f :token tok})
      (save!)
      (report!)
      (t/every! ::save 1000 save!))))

(defn resume!
  "tern --resume FILE: FILE's files back (a missing FILE opens nothing),
  then FILE is this Tern's state file."
  [f]
  (let [s (read-session f)
        n (if s (open-session! s) 0)]
    (when s (try (.setLastModified (java.io.File. (str f)) (System/currentTimeMillis)) (catch Throwable _ nil)))
    (when (pos? n) (t/message (str "resumed: " n " file" (when (not= 1 n) "s") " back")))
    n))

(defn resume-fact!
  "Restore tern buffers/cursors from a virke.facts keyframe at T-NS (nil = latest)."
  ([pane-key] (resume-fact! pane-key nil))
  ([pane-key t-ns]
   (when-let [open-f (facts-fn 'open)]
     (let [h (open-f)]
       (try
         (let [eid ((facts-fn 'entity-id) "tern/pane" (str pane-key))
               s ((facts-fn 'as-of) h eid :tern/session t-ns)]
           (if (map? s) (open-session! s) 0))
         (finally ((facts-fn 'close!) h)))))))
