;; Tern against Neovim and Doom Emacs on the same file, each in a pty of
;; 100x30: time until the file's marker line is on screen, the time from a
;; typed key to its echo (median of 30), and resident memory after that.
;; Prints one EDN map. Args: FILE TERN-BINARY. Helix is measured when hx is
;; on PATH.
(require '[babashka.fs :as fs]
         '[clojure.string :as str]
         '[snabb.pty :as pty])

(defn- now [] (/ (System/nanoTime) 1e9))

(defn rss-mb
  "The editor and its children (Emacs may start helpers)."
  [pid]
  (loop [pids [pid] total 0]
    (if-let [p (peek pids)]
      (let [pids (pop pids)
            kb (try (some #(when (str/starts-with? % "VmRSS:") (parse-long (second (str/split % #"\s+"))))
                          (str/split-lines (slurp (str "/proc/" p "/status"))))
                    (catch Exception _ nil))
            kids (try (mapv parse-long (remove str/blank? (str/split (slurp (str "/proc/" p "/task/" p "/children")) #"\s+")))
                      (catch Exception _ []))]
        (recur (into pids kids) (+ total (or kb 0))))
      (/ (Math/round (* 10.0 (/ total 1024.0))) 10.0))))

(defn read-until
  "What the editor writes until NEEDLE shows, or nil after TIMEOUT s."
  [p ^String needle timeout]
  (let [end (+ (now) timeout) buf (StringBuilder.)]
    (loop []
      (when (< (now) end)
        (let [b (try (pty/read p {:timeout-ms 10}) (catch Exception _ nil))]
          (cond (nil? b) nil
                (zero? (alength ^bytes b)) (recur)
                :else (do (.append buf (String. ^bytes b "ISO-8859-1"))
                          (if (str/includes? (str buf) needle) (str buf) (recur)))))))))

(defn drain
  "Reads until the screen is quiet, or for at most MOST seconds, since an
  editor may redraw on a timer."
  ([p quiet] (drain p quiet 1.0))
  ([p quiet most]
   (let [end (+ (now) most)]
     (loop []
       (when (< (now) end)
         (let [b (try (pty/read p {:timeout-ms (long (* quiet 1000))}) (catch Exception _ nil))]
           (when (and b (pos? (alength ^bytes b))) (recur))))))))

(defn- median [xs]
  (let [v (vec (sort xs)) n (count v)]
    (if (odd? n) (v (quot n 2)) (/ (+ (v (dec (quot n 2))) (v (quot n 2))) 2))))

(defn- round [x places] (let [m (Math/pow 10 places)] (/ (Math/round (* x m)) m)))

(defn- measure* [p marker insert-key]
  (let [t0 (now)
        ok (read-until p marker 30)
        startup (* 1000 (- (now) t0))
        _ (drain p 0.5)
        _ (pty/write p insert-key)
        _ (drain p 0.3)
        [lat missed] (reduce (fn [[lat missed] i]
                               (let [ch (subs "qzxjkv" (mod i 6) (inc (mod i 6)))
                                     t (now)
                                     _ (pty/write p ch)
                                     seen (read-until p ch 2)
                                     lat (conj lat (* 1000 (- (now) t)))]
                                 (drain p 0.02)
                                 [lat (if seen missed (inc missed))]))
                             [[] 0] (range 30))]
    (pty/write p "\u001b")
    (drain p 0.3)
    (let [mem (rss-mb (:pid p))]
      (pty/close p)
      {:startup-ms (when ok (round startup 1))
       ;; nil when a typed key never showed: insert mode did not open.
       :key-echo-ms-p50 (when (zero? missed) (round (median lat) 3))
       :rss-mb mem})))

(defn measure [argv env marker insert-key]
  (if-let [p (try (pty/spawn argv {:rows 30 :cols 100 :extra-env env})
                  ;; Not installed: nothing to measure.
                  (catch java.io.IOException _ nil))]
    (measure* p marker insert-key)
    {:startup-ms nil :key-echo-ms-p50 nil :rss-mb 0.0}))

(let [[path tern] *command-line-args*
      marker "MARKER-LINE"
      _ (assert (str/includes? (slurp path) marker) "the file needs a MARKER-LINE near its top")
      env {"TERM" "xterm-256color"}
      out (cond-> (array-map :tern (measure [tern path] env marker "O")
                             :neovim (measure ["nvim" path] env marker "O")
                             :doom-emacs (measure ["emacs" "-nw" path] env marker "O"))
            (fs/which "hx") (assoc :helix (measure ["hx" path] env marker "O")))]
  (println (str "{" (str/join " " (for [[k v] out]
                                     (str k " {" (str/join " " (for [[a b] v] (str a " " (if (nil? b) "nil" b)))) "}")))
                "}")))
