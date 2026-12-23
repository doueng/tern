;; Tern in a pty, read back as a screen: a small terminal emulator over
;; what Tern writes (cursor moves, SGR colours, text), so tests can check the
;; cells, their colours and the cursor. Run a named check (wrap, reload,
;; clipboard, popup); test/kaj_screen.clj has the wrap walk and Ctrl+j in a
;; real Kaj pane:
;;     snabb test/screen.clj wrap rel/tern
;; Each check prints what it saw and exits 1 on a failure.
(ns screen
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]
            [snabb.pty :as pty]))

(defn- now [] (/ (System/nanoTime) 1e9))
(defn- sleep [s] (Thread/sleep (long (* s 1000))))
(def ^:private latin1 "ISO-8859-1")

(defn- blank [cols rows v] (vec (repeat rows (vec (repeat cols v)))))

(defn- which
  "PROG as the child's PATH finds it, as execvp does after the environment
  is set."
  [prog env]
  (if (str/includes? prog "/")
    prog
    (or (some #(let [f (fs/path % prog)] (when (and (fs/regular-file? f) (fs/executable? f)) (str f)))
              (str/split (or (get env "PATH") "") #":"))
        prog)))

(defn screen
  "CMD on a COLS x ROWS terminal, with ENV added to this process's and in CWD."
  ([cmd] (screen cmd 60 16 nil nil))
  ([cmd cols rows env cwd]
   (let [env (merge (into {} (System/getenv)) env)
         p (pty/spawn (into [(which (first cmd) env)] (rest cmd)) {:rows rows :cols cols :env env :dir cwd})]
     (atom {:p p :pid (:pid p) :cols cols :rows rows
            :cells (blank cols rows " ") :fg (blank cols rows nil) :bg (blank cols rows nil)
            :y 0 :x 0 :cur-fg nil :cur-bg nil :pend ""}))))

(def ^:private csi-rx #"^\[([0-9;:?<=>]*)([ -/]*)([@-~])")

(defn- csi [st p f]
  (let [args (if (and (seq p) (not (#{\? \< \= \>} (first p))))
               (mapv #(if (re-matches #"\d+" %) (parse-long %) 0) (str/split p #"[;:]" -1))
               [])]
    (case f
      "H" (assoc st
                 :y (dec (max (if (seq args) (args 0) 1) 1))
                 :x (dec (max (if (> (count args) 1) (args 1) 1) 1)))
      ;; A cell's colours: hex RGB, or nil for the terminal's default.
      "m" (let [st (if (empty? args) (assoc st :cur-fg nil :cur-bg nil) st)]
            (loop [st st k 0]
              (cond (>= k (count args)) st
                    (= 0 (args k)) (recur (assoc st :cur-fg nil :cur-bg nil) (inc k))
                    (and (#{38 48} (args k)) (< (+ k 4) (count args)) (= 2 (args (inc k))))
                    (recur (assoc st (if (= 38 (args k)) :cur-fg :cur-bg) (apply format "%02x%02x%02x" (subvec args (+ k 2) (+ k 5)))) (+ k 5))
                    (= 49 (args k)) (recur (assoc st :cur-bg nil) (inc k))
                    :else (recur st (inc k)))))
      ;; DECTCEM: whether the cursor shows.
      ;; With :frames (a vector), each completed synchronized frame (DEC
      ;; 2026's end) is kept, so a test can see every frame of a change.
      ("h" "l") (cond (= p "?25") (assoc st :cursor-visible (= f "h"))
                      (and (= p "?2026") (= f "l") (:frames st)) (update st :frames conj (select-keys st [:cells :fg :bg]))
                      :else st)
      "J" (if (= 2 (first args)) (assoc st :cells (blank (:cols st) (:rows st) " ")) st)
      ;; DECSTBM: the band SU and SD scroll (Tern's one-line scrolls).
      "r" (assoc st
                 :top (dec (max (if (seq args) (args 0) 1) 1))
                 :bot (dec (min (if (and (> (count args) 1) (pos? (args 1))) (args 1) (:rows st)) (:rows st)))
                 :y 0 :x 0)
      ("S" "T") (let [top (:top st 0) bot (:bot st (dec (:rows st)))
                       n (max (if (seq args) (args 0) 1) 1)
                       shift (fn [grid v]
                               (let [band (subvec grid top (inc bot))
                                     row (vec (repeat (:cols st) v))
                                     band (if (= f "S")
                                            (conj (subvec band 1) row)
                                            (into [row] (pop band)))]
                                 (into (into (subvec grid 0 top) band) (subvec grid (inc bot)))))]
                   (nth (iterate #(-> % (update :cells shift " ") (update :fg shift nil) (update :bg shift nil)) st) n))
      st)))

(defn- index-of [^String s ^String sub from] (let [i (.indexOf s sub (int from))] (if (neg? i) -1 i)))

(defn feed
  "ST after DATA, bytes as a string of one char per byte."
  [st data]
  (let [s (str (:pend st) data)
        n (count s)]
    (loop [st (assoc st :pend "") i 0]
      (if (>= i n)
        st
        (let [c (int (.charAt s i))]
          (cond
            (= c 0x1b)
            (if (>= (inc i) n)
              (assoc st :pend (subs s i))
              (let [k (.charAt s (inc i))]
                (cond
                  (= k \[) (if-let [[m p _ f] (re-find csi-rx (subs s (inc i) (min n (+ i 1 256))))]
                              (recur (csi st p f) (+ i 1 (count m)))
                              (assoc st :pend (subs s i)))
                  (#{\] \_ \P} k) (let [j (index-of s "\u001b\\" i)
                                         b (index-of s "\u0007" i)
                                         ends (filter pos? [(if (>= j 0) (+ j 2) -1) (if (>= b 0) (inc b) -1)])]
                                     (if (empty? ends)
                                       (assoc st :pend (subs s i))
                                       (recur st (apply min ends))))
                  :else (recur st (+ i 2)))))
            (< c 0x20)
            (recur (case c
                     13 (assoc st :x 0)
                     10 (assoc st :y (min (inc (:y st)) (dec (:rows st))))
                     st)
                   (inc i))
            :else
            (let [w (cond (< c 0x80) 1 (< c 0xe0) 2 (< c 0xf0) 3 :else 4)]
              (if (> (+ i w) n)
                (assoc st :pend (subs s i))
                (let [ch (String. (.getBytes (subs s i (+ i w)) latin1) "UTF-8")
                      cp (.codePointAt ch 0)
                      ch (String. (Character/toChars cp))
                      {:keys [x y rows cols cur-fg]} st]
                  (if (or (<= 0x300 cp 0x36f) (<= 0xfe00 cp 0xfe0f))
                    (recur st (+ i w))
                    (recur (cond-> (update st :x inc)
                             (and (< y rows) (< x cols)) (-> (assoc-in [:cells y x] ch)
                                                             (assoc-in [:fg y x] cur-fg)
                                                             (assoc-in [:bg y x] (:cur-bg st))))
                           (+ i w))))))))))))

(defn pump
  "Reads until the terminal is QUIET seconds, for at most MOST."
  ([scr] (pump scr 0.15 3.0))
  ([scr quiet] (pump scr quiet 3.0))
  ([scr quiet most]
   (let [end (+ (now) most)]
     (loop []
       (when (< (now) end)
         (let [data (try (pty/read (:p @scr) {:timeout-ms (long (* quiet 1000))}) (catch Exception _ nil))]
           (when (and data (pos? (alength ^bytes data)))
             (swap! scr feed (String. ^bytes data latin1))
             (recur))))))))

(defn send!
  "Types KEYS, a string (one key per character) or a seq of strings, GAP
  seconds apart."
  ([scr keys] (send! scr keys 0.03))
  ([scr keys gap]
   (doseq [k (if (string? keys) (re-seq #"[\s\S]" keys) keys)]
     (pty/write (:p @scr) k)
     (sleep gap)
     (pump scr 0.02 0.2))
   (pump scr)))

(defn text [scr y] (apply str (get-in @scr [:cells y])))
(defn fg
  "Cell (y, x)'s foreground: hex RGB, or nil for the terminal's default."
  [scr y x]
  (get-in @scr [:fg y x]))
(defn bg
  "Cell (y, x)'s background: hex RGB, or nil for the terminal's default."
  [scr y x]
  (get-in @scr [:bg y x]))
(defn rows [scr] (:rows @scr))
(defn pid [scr] (:pid @scr))
(defn cursor [scr] [(:y @scr) (:x @scr)])
(defn cursor-visible? [scr] (:cursor-visible @scr true))

(defn dump [scr]
  (str/join "\n" (for [y (range (rows scr))] (format "%2d|%s|" y (text scr y)))))

(defn status [scr] (text scr (- (rows scr) 2)))

(defn line-col [scr]
  (when-let [[_ l c] (re-find #"(\d+):(\d+)\s*$" (status scr))] [(parse-long l) (parse-long c)]))

(defn resize!
  "TIOCSWINSZ on the pty sends Tern SIGWINCH, as a window resize does."
  [scr cols rows]
  (swap! scr assoc :cols cols :rows rows :cells (blank cols rows " ") :fg (blank cols rows nil) :bg (blank cols rows nil) :y 0 :x 0)
  (pty/resize (:p @scr) rows cols)
  (pump scr 0.3 3.0))

(defn close! [scr] (try (pty/close (:p @scr)) (catch Exception _)))

(def fails (atom []))

(defn check
  ([what ok] (check what ok nil))
  ([what ok scr]
   (println (str (if ok "ok   " "FAIL ") what))
   (when-not ok
     (swap! fails conj what)
     (when scr (println (dump scr))))))

(defn wait-for
  ([pred] (wait-for pred 5.0 []))
  ([pred most scrs]
   (let [end (+ (now) most)]
     (loop []
       (if (< (now) end)
         (do (doseq [s scrs] (pump s 0.05 0.2))
             (if (pred) true (do (sleep 0.05) (recur))))
         (boolean (pred)))))))

(defn- tmpdir [prefix] (str (fs/create-temp-dir {:prefix prefix})))
(defn- abs [p] (str (fs/absolutize p)))
(defn- path [& xs] (str (apply fs/path xs)))
(defn- exe! [f body] (spit f body) (fs/set-posix-file-permissions f "rwxr-xr-x"))
(defn- slurp? [f] (when (fs/exists? f) (slurp f)))
(defn- strip [s] (str/trim s))

(defn wrap-org-check
  "Org hides link markup off the cursor's line; wrapped rows are laid out
  by what shows, so a table row with a link stays one row."
  [tern]
  (let [d (tmpdir "tern-screen.")]
    (fs/copy "test/org/sample.org" (path d "s.org"))
    (fs/create-dirs (path d "home"))
    (let [scr (screen [(abs tern) "s.org"] 50 20 {"HOME" (path d "home") "TERN_LEADER" "/dev/null"} d)]
      (try
        (pump scr 0.15 5)
        (send! scr " tw")
        (let [y (first (filter #(str/starts-with? (subs (text scr %) 2) "| Notes") (range 18)))]
          (check "Org: a wrapped table row with a concealed link stays one row"
                 (and y (str/ends-with? (str/trimr (text scr y)) "|") (= "" (strip (text scr (inc y))))) scr))
        (finally (close! scr))))))

(defn reload-check
  "Two Terns share one XDG_RUNTIME_DIR: SPC h r r in one reloads both, a
  broken config keeps the old one and says file:line, and a refresh request
  restarts a Tern on a new build in place, same pid, its file reopened at
  its cursor, while a busy one refuses."
  [tern]
  (let [d (tmpdir "tern-reload.")
        [run cfg home bin] (map #(path d %) ["run" "cfg" "home" "bin"])]
    (doseq [x [run (path cfg "tern") home bin]] (fs/create-dirs x))
    (fs/copy (abs tern) (path bin "tern"))
    (fs/set-posix-file-permissions (path bin "tern") "rwxr-xr-x")
    ;; Rex runs the Inbox's Tern as argv[0] varv, which on PATH is varv's CLI.
    (exe! (path bin "varv") "#!/bin/sh\necho NOT-TERN; sleep 30\n")
    (let [init (path cfg "tern" "init.clj")
          write-init (fn [v & [extra]]
                       (spit init (str "(ns user.config (:require [tern.api :as t]))\n(t/reload-on-save! false)\n"
                                       "(t/command! \"hi\" \"\" #(t/message \"hi-" v "\"))\n(t/bind! :normal \"SPC z z\" \"hi\")\n" (or extra ""))))
          _ (write-init "v1")
          _ (doseq [n ["a" "b"]]
              (spit (path d (str n ".txt")) (apply str (for [i (range 1 20)] (str n " line " i "\n")))))
          env {"HOME" home "TERN_LEADER" "/dev/null" "XDG_RUNTIME_DIR" run "XDG_CONFIG_HOME" cfg
               "XDG_STATE_HOME" (path d "state") "PATH" (str bin ":" (or (System/getenv "PATH") ""))}
          a (screen ["tern" "a.txt"] 120 12 env d)
          b (screen ["bash" "-c" "exec -a varv tern b.txt"] 120 12 env d)
          msg (fn [s] (text s (dec (rows s))))
          reg (fn [s] (path run "tern" (str (pid s) ".edn")))]
      (try
        (pump a 0.15 5) (pump b 0.15 5)
        (check "both Terns register" (wait-for #(and (fs/exists? (reg a)) (fs/exists? (reg b))) 5.0 [a b]))
        (send! b " zz")
        (check "SPC z z runs the v1 command" (str/includes? (msg b) "hi-v1") b)
        (write-init "v2")
        (pump b 0.3 1.5)
        (send! b " zz")
        (check "with reload-on-save off, a save waits" (str/includes? (msg b) "hi-v1") b)
        (send! a " hrr")
        (check "SPC h r r says it reloaded, and that one other Tern did too"
               (and (str/includes? (msg a) "config reloaded") (str/includes? (msg a) "1 other Tern too")) a)
        (wait-for (constantly false) 1.5 [b])
        (send! b " zz")
        (check "the other Tern reloaded: SPC z z runs v2" (str/includes? (msg b) "hi-v2") b)
        (write-init "v3" "\n(this-is-not-defined)\n")
        (send! a " hrr")
        (check "a broken config: the error names init.clj:6 and keeps the old one"
               (and (str/includes? (msg a) "kept the old config") (str/includes? (msg a) "init.clj:6: Unable to resolve symbol")) a)
        (send! a " zz")
        (check "the old config still runs" (str/includes? (msg a) "hi-v2") a)
        (write-init "v4")
        ;; A new build: a new file where the launcher (tern on PATH) points.
        (fs/delete (path bin "tern"))
        (fs/copy (abs tern) (path bin "tern"))
       (fs/set-posix-file-permissions (path bin "tern") "rwxr-xr-x")
       (send! a "5G")
       (send! b "ix")
       (spit (path run "tern" "request.edn") "{:id \"refresh-1\" :op :refresh :from 1}")
       (let [ok (wait-for #(str/includes? (msg a) "restarted on the new build") 8 [a b])]
         (check "a refresh request restarts the idle Tern on the new build" ok a))
       (check "in place: the same pid, its file back at line 5"
              (and (fs/exists? (str "/proc/" (pid a))) (some-> (line-col a) first (= 5))
                   (str/includes? (apply str (for [y (range (rows a))] (text a y))) "a line 5")) a)
       (send! a " zz")
       (check "and it loaded the config as it is now" (str/includes? (msg a) "hi-v4") a)
       (wait-for #(str/includes? (slurp (reg b)) "refused") 3 [b])
       (let [breg (slurp (reg b))
             started #(some->> (try (slurp (reg b)) (catch Exception _ nil)) (re-find #":started (\d+)") second)
             t0 (started)]
         (check "the Tern in Insert mode refuses and registers :due true atomically"
                (and (str/includes? breg "busy") (str/includes? breg ":due true") (str/includes? (msg b) "restart: busy")) b)
         (send! b "y")
         (check "it stays in Insert mode without restarting while busy"
                (and (wait-for #(str/includes? (text b 0) "xyb line 1") 2 [b])
                     (= t0 (started))
                     (str/includes? (slurp (reg b)) ":due true")) b))
       (send! b "\u001b")
       (let [ok (wait-for #(str/includes? (msg b) "restarted on the new build") 12 [b])]
         (check "back in Normal mode it restarts by itself, keeping b.txt" (and ok (str/includes? (status b) "b.txt")) b))
       (let [started #(some->> (try (slurp (reg b)) (catch Exception _ nil)) (re-find #":started (\d+)") second)
             t0 (started)]
         (send! b " qr")
         (let [ok (wait-for #(let [t (started)] (and t (not= t t0) (str/includes? (status b) "b.txt"))) 8 [b])]
           (check "SPC q r restarts it too, keeping b.txt" (and t0 ok) b)))
       (let [argv0 (first (str/split (slurp (str "/proc/" (pid b) "/cmdline")) #"\u0000"))]
         (check "run as varv, it restarts as Tern, still named varv"
                (and (= (str (fs/real-path (str "/proc/" (pid b) "/exe"))) (str (fs/real-path (path bin "tern"))))
                     (= argv0 "varv")) b))
       (finally
         (close! a) (close! b)
         (fs/delete-tree d))))))

(defn clipboard-check
  "The unnamed register is the clipboard: y and d copy to it, p reads it,
  and a bracketed paste (Cmd+V: roder's Shift+Insert, Ghostty's
  paste_from_clipboard) puts what p would. A fake wl-copy and wl-paste keep
  the clipboard in a file, so the test never touches the real one."
  [tern]
  (let [d (tmpdir "tern-clip.")
        [bin home clip] (map #(path d %) ["bin" "home" "clip"])]
    (doseq [x [bin home]] (fs/create-dirs x))
    (doseq [[n body] [["wl-copy" "cat > \"$CLIP\""] ["wl-paste" "cat \"$CLIP\" 2>/dev/null"]]]
      (exe! (path bin n) (str "#!/bin/sh\n" body "\n")))
    (let [file (path d "a.txt")
          env {"HOME" home "TERN_LEADER" "/dev/null" "WAYLAND_DISPLAY" "fake" "CLIP" clip
               "XDG_RUNTIME_DIR" d "XDG_CONFIG_HOME" (path d "cfg")
               "PATH" (str bin ":" (or (System/getenv "PATH") ""))}
          base "one two\nthree\n"
          _ (spit file base)
          scr (screen [(abs tern) "a.txt"] 60 12 env d)
          setup (fn [txt & [cb]]
                  (spit file txt)
                  (when cb (spit clip cb))
                  (send! scr [":e!\r" "gg0"]))
          saved (fn [] (send! scr [":w\r"]) (slurp file))
          clip-now #(slurp? clip)
          paste #(str "\u001b[200~" % "\u001b[201~")]
      (try
        (pump scr 0.15 5)
        (setup base "")
        (send! scr "yy")
        (check "yy copies the line to the clipboard, newline and all" (= (clip-now) "one two\n") scr)
        (send! scr "jp")
        (check "p after yy puts it as a line below" (= (saved) "one two\nthree\none two\n") scr)
        (setup base)
        (send! scr "yy")
        (send! scr ["j" (paste "one two\n")])
        (check "Cmd+V of that line puts it as p did" (= (saved) "one two\nthree\none two\n") scr)
        (setup base "EXT")
        (send! scr "p")
        (check "p puts text copied elsewhere, charwise after the cursor" (= (saved) "oEXTne two\nthree\n") scr)
        (setup base)
        (send! scr [(paste "EXT")])
        (check "Cmd+V in normal mode is the same p" (= (saved) "oEXTne two\nthree\n") scr)
        (setup base "L1\nL2\n")
        (send! scr "P")
        (check "P puts copied lines (ending in a newline) above" (= (saved) "L1\nL2\none two\nthree\n") scr)
        (setup base)
        (send! scr ["w" "i" (paste "A\nB") "\u001b"])
        (check "Cmd+V in insert mode inserts at the cursor" (= (saved) "one A\nBtwo\nthree\n") scr)
        (setup base "NEW")
        (send! scr "wviw")
        (send! scr [(paste "NEW")])
        (check "Cmd+V over a visual selection replaces it, as p does" (= (saved) "one NEW\nthree\n") scr)
        (setup base "")
        (send! scr "dw")
        (check "dw copies the deleted word" (= (clip-now) "one ") scr)
        (setup base "X")
        (send! scr "jyiw")
        (check "yiw copies the word" (= (clip-now) "three") scr)
        (send! scr "kP")
        (check "and P puts it charwise" (= (saved) "threeone two\nthree\n") scr)
        (setup base "KEEP")
        (send! scr [":set noclipboard\r" "yy" "p"])
        (check ":set noclipboard keeps yanks and p off the clipboard"
               (and (= (clip-now) "KEEP") (= (saved) "one two\none two\nthree\n")) scr)
        (send! scr [" :" (paste "describe-ke\n")])
        (let [shown (str/join "\n" (for [y (range (rows scr))] (text scr y)))]
          (check "Cmd+V in a prompt types the text, a newline as a space" (str/includes? shown "describe-ke _") scr))
        (send! scr ["\u001b"])
        (finally
          (close! scr)
          (fs/delete-tree d))))))

(defn- words-of [rows]
  (vec (remove str/blank? (str/split (str/join " " (map #(str/join " " (remove str/blank? (str/split % #"\s+"))) rows)) #"\s+"))))

(declare tildes)

(defn popup-stall-check
  "The popup answers keys while its durable disk draft target blocks: the .tmp
  file on disk is a FIFO nobody reads, so the background OS writer blocks in
  open() while typing continues without stalling. No tmpfs shadow file is
  created; once the FIFO unblocks, the latest coalesced text lands directly on
  the durable draft file and survives into the next popup."
  [tern]
  (let [d (tmpdir "tern-popup-stall.")
        [cfg home state src] (map #(path d %) ["cfg" "home" "state" "varv-src"])
        draft (path state "varv" "popup-draft.md")
        fifo (path state "varv" "popup-draft.md.tmp")
        env {"HOME" home "TERN_LEADER" "/dev/null" "XDG_RUNTIME_DIR" d "XDG_CONFIG_HOME" cfg
             "XDG_STATE_HOME" state "TERN_VARV" "popup" "TERN_VARV_SRC" src}
        start #(doto (screen [(abs tern)] 40 16 env d) (pump 0.15 5))
        shows? (fn [scr s] (wait-for #(str/includes? (text scr 0) s) 5.0 [scr]))]
    (doseq [x [(path cfg "tern") home (path state "varv") src]] (fs/create-dirs x))
    (spit (path cfg "tern" "init.clj") "(ns user.config (:require [tern.api :as t]))\n(t/reload-on-save! false)\n(t/modules! :varv)\n")
    (p/check (p/sh "mkfifo" fifo))
    (try
      (let [scr (start)]
        (try
          ;; Each word waits out the 300 ms draft timer, so a save falls between them.
          (doseq [[word so-far] [["one " "one"] ["two " "one two"] ["three" "one two three"]]]
            (send! scr word)
            (check (str "popup: with its disk hung, " (pr-str word) " shows") (shows? scr so-far) scr)
            (pump scr 0.7 0.7))
          (check "popup: no tmpfs shadow draft file is created"
                 (empty? (fs/glob (path d "tern") "popup-draft-*.md")) scr)
          ;; Rename the FIFO out of the way BEFORE opening its read end so the
          ;; worker wakes up on the old inode and immediately writes the latest
          ;; coalesced draft to a fresh regular .tmp file -> durable draft path.
          (let [old (str fifo ".old")]
            (fs/move fifo old)
            (p/check (p/sh "sh" "-c" "cat \"$1\" >/dev/null && rm -f \"$1\"" "_" old)))
          (check "popup: once disk unblocks, durable draft on disk gets the coalesced text"
                 (wait-for #(= "one two three" (slurp? draft)) 5.0 [scr]) scr)
          (finally (close! scr))))
      (let [scr (start)]
        (try
          (check "popup: the next one opens with the durable draft text" (shows? scr "one two three") scr)
          (finally (close! scr))))
      (finally (fs/delete-tree d)))))

(defn popup-check
  "Cmd+I's popup (TERN_VARV=popup): a message longer than the window wraps
  on word boundaries within its width, wraps again when the window resizes,
  j and k move by visual row, and C-n sends the text exactly as typed, its
  own line break kept and no wrap breaks added."
  [tern]
  (let [d (tmpdir "tern-popup.")
        [cfg home state src] (map #(path d %) ["cfg" "home" "state" "varv-src"])]
    (doseq [x [(path cfg "tern") home state src]] (fs/create-dirs x))
    (let [sent (path d "sent.edn")
          _ (spit (path cfg "tern" "init.clj")
                  (str "(ns user.config (:require [tern.api :as t] [tern.mod.varv :as varv]))\n(t/reload-on-save! false)\n(t/modules! :varv)\n"
                       "(alter-var-root (var varv/say!) (constantly (fn [text to & [origin]] (spit \"" sent "\" (pr-str [text to origin])) {:to :router})))\n"))
          first-line (str/join " " (repeat 2 "please wrap this long message so the whole of it shows while typing"))
          msg (str first-line "\nand a second line")
          env {"HOME" home "TERN_LEADER" "/dev/null" "XDG_RUNTIME_DIR" d "XDG_CONFIG_HOME" cfg
               "XDG_STATE_HOME" state "TERN_VARV" "popup" "TERN_VARV_SRC" src}
          scr (doto (screen [(abs tern)] 40 16 env d) (swap! assoc :frames []))
          body (fn [] (vec (take-while #(not (#{"" "~"} (strip %))) (for [y (range (- (rows scr) 2))] (text scr y)))))
          msg-words (vec (remove str/blank? (str/split msg #"\s+")))]
      (try
        (pump scr 0.15 5)
        (let [fs (:frames @scr)]
          (swap! scr dissoc :frames)
          ;; Every cell plain: a ~ row, a mode line or a cursor line would
          ;; have a colour of its own, or the empty buffer's unglassed rows.
          (check "popup: from its first frame (o7635), no ~, no mode line, no cursor line: every cell the terminal's background"
                 (and (seq fs) (every? (fn [f] (and (every? #(every? nil? %) (:bg f))
                                                    (not-any? #(= "~" (str/trim (apply str %))) (:cells f)))) fs))
                 scr))
        (check "popup: glass like the Inbox (T426): no ~, no mode line, no echo line, the terminal's background"
               (and (zero? (tildes scr)) (every? #(str/blank? (text scr %)) (range 1 (rows scr)))
                    (nil? (bg scr 5 20)) (nil? (bg scr (dec (rows scr)) 20))) scr)
        (send! scr (for [c (re-seq #"[\s\S]" msg)] (if (= c "\n") "\r" c)) 0.005)
        (let [rs (body)]
          (check "popup: the long line wraps onto rows within 40 columns" (and (>= (count rs) 5) (every? #(<= (count (str/trimr %)) 40) rs)) scr)
          (check "popup: wrapped rows break between words, losing none" (= (words-of rs) msg-words) scr))
        (send! scr ["\u001b" "gg" "jjj"])
        (pump scr 0.3)
        (check "popup: it keeps its cursor, for typing" (cursor-visible? scr) scr)
        (check "popup: no cursor line in Normal state either, as an input field" (every? nil? (get-in @scr [:bg (first (cursor scr))])) scr)
        ;; Line 1 fills rows 0 to 3: three j stay in it, one visual row each.
        (check "popup: j moves by visual row within line 1" (= (cursor scr) [3 2]) scr)
        (send! scr ["kkk"])
        (pump scr 0.3)
        (check "popup: k comes back to the first row" (= (cursor scr) [0 2]) scr)
        (resize! scr 28 16)
        (let [rs (body)]
          (check "popup: a resize to 28 columns wraps it again"
                 (and (>= (count rs) 7) (every? #(<= (count (str/trimr %)) 28) rs) (= (words-of rs) msg-words)) scr))
        (send! scr ["\u000e"])
        (check "popup: C-n sends the text unchanged"
               (and (wait-for #(and (fs/exists? sent) (pos? (fs/size sent))) 5.0 [scr])
                    (= (slurp sent) (str "[\"" (str/replace msg "\n" "\\n") "\" :router :popup]"))) scr)
        (finally
          (close! scr)
          (fs/delete-tree d))))))

(defn- shown [scr] (str/join "\n" (for [y (range (rows scr))] (text scr y))))

(defn- tildes [scr] (count (filter #(= "~" (strip (text scr %))) (range (rows scr)))))

(defn glass-check
  "Glass by default (T535), and buffer-local status, eob and glass (T426):
  tern's plain cells take the terminal's default background (SGR 49), so it
  is as translucent as the terminal; :set noglass paints the theme's
  opaque one. Then :setlocal nostatus noeob glass
  takes a window's mode line and its ~ rows away and writes its plain
  cells with the terminal's default background (SGR 49), which a
  translucent terminal shows the desktop through; the cursor line keeps
  its colour, another buffer keeps the defaults, and name< restores them."
  [tern]
  (let [d (tmpdir "tern-glass.")]
    (spit (path d "a.txt") "one\ntwo\nthree\n")
    (spit (path d "b.txt") "bee\n")
    (spit (path d "c.txt") (str/join (for [i (range 1 31)] (str "L" i "\n"))))
    (fs/create-dirs (path d "home"))
    (let [scr (screen [(abs tern) "a.txt"] 40 12 {"HOME" (path d "home") "TERN_LEADER" "/dev/null"} d)
          last-row (- 12 2)]
      (try
        (pump scr 0.15 5)
        (check "by default: ~ after the end, a mode line, the cursor, and glass: the terminal's background"
               (and (pos? (tildes scr)) (cursor-visible? scr) (str/includes? (text scr last-row) "a.txt")
                    (nil? (bg scr 5 10)) (nil? (bg scr 1 20))) scr)
        (check "glass by default: the cursor line keeps its colour" (= "2c323c" (bg scr 0 20)) scr)
        (send! scr ":set noglass\r")
        (check ":set noglass: an opaque background" (= "282c34" (bg scr 5 10)) scr)
        (send! scr ":setlocal nostatus noeob glass\r")
        (check "nostatus noeob: no ~ and no mode line"
               (and (zero? (tildes scr)) (not (str/includes? (shown scr) "a.txt"))) scr)
        (check "glass: empty rows, the space after text and the command line take the terminal's background"
               (and (nil? (bg scr 5 10)) (nil? (bg scr 1 20)) (nil? (bg scr last-row 10)) (nil? (bg scr 11 30))) scr)
        (check "glass: the cursor line keeps its colour" (= "2c323c" (bg scr 0 20)) scr)
        (send! scr [":e c.txt\r" ":setlocal nostatus\r"])
        (check "nostatus: the window's last row shows text" (= "L11" (strip (text scr last-row))) scr)
        (send! scr ":e b.txt\r")
        (check "another buffer keeps the mode line, ~ and its background"
               (and (pos? (tildes scr)) (str/includes? (text scr last-row) "b.txt") (= "282c34" (bg scr 5 10))) scr)
        (send! scr [":e a.txt\r" ":setlocal status< eob< glass<\r"])
        (check "name< brings them back"
               (and (pos? (tildes scr)) (str/includes? (text scr last-row) "a.txt") (= "282c34" (bg scr 5 10))) scr)
        (finally
          (close! scr)
          (fs/delete-tree d))))))

(defn latin1-check
  "Text that is not UTF-8 (a Latin-1 file, a 0xFF byte, a sequence cut at a
  line's end) never crashes Tern: drawn, yanked and
  put on the command line with C-r, drawn there and in the buffer, its case
  toggled with ~. Before T437 the command line's draw panicked on the
  invalid byte (Utf8InvalidStartByte) and Tern exited."
  [tern]
  (let [d (tmpdir "tern-latin1.")]
    (fs/write-bytes (path d "l.txt") (byte-array (map unchecked-byte [0x63 0x61 0x66 0xE9 0x20 0x80 0x78 0x0A 0xFF 0x79 0x0A 0x7A 0xE2 0x97 0x0A])))
    (fs/create-dirs (path d "home"))
    (let [scr (screen [(abs tern) "l.txt"] 40 8 {"HOME" (path d "home") "TERN_LEADER" "/dev/null"} d)]
      (try
        (pump scr 0.15 5)
        (send! scr ["yy" ":" "\u0012\""])
        (pump scr 0.3)
        (check "C-r puts the Latin-1 line on the command line" (str/starts-with? (strip (text scr 7)) ":caf") scr)
        (send! scr ["\u001b" "0" "g~~"])
        (pump scr 0.3)
        (check "~ toggles the ASCII around the invalid bytes" (str/starts-with? (strip (text scr 0)) "CAF") scr)
        (send! scr ["A ok" "\u001b"])
        (pump scr 0.3)
        (check "Tern is still running and drawing" (str/includes? (text scr 0) " ok") scr)
        (finally
          (close! scr)
          (fs/delete-tree d))))))

(defn varv-glass-check
  "varv's Inbox, the selected thread over the thread list, with a fake
  controller: neither window shows a mode line, ~ or a text cursor, the
  empty cells are the terminal's background, and no header line shows:
  neither a status nor the keys in the list, nor a line of only the
  thread's id over the details (o7562, o7564). g? says the status."
  [tern]
  (let [d (tmpdir "tern-varv-glass.")
        [cfg home state] (map #(path d %) ["cfg" "home" "state"])]
    (doseq [x [(path cfg "tern") home state]] (fs/create-dirs x))
    (spit (path cfg "tern" "init.clj")
          (str "(ns user.config (:require [tern.api :as t] [tern.mod.varv :as varv]))\n(t/reload-on-save! false)\n"
               "(load-file \"" (abs "src/clj/tern/mod/varv.clj") "\")\n(t/modules! :varv)\n"
               "(alter-var-root #'varv/listen! (constantly (fn [])))\n"
               "(alter-var-root #'varv/fetch-progress (constantly (fn [_] [])))\n"
               "(alter-var-root #'varv/fetch (constantly (fn [] {:sections {:badge 2 :sections [{:section :new :threads [{:id \"T1\" :title \"first\"} {:id \"T2\" :title \"second\"}]}]} "
               ":header \"varv inbox · 2 need you   1-9 pick  . recommended  RET open  g? help\" :lines []})))\n"))
    (let [scr (screen [(abs tern)] 60 20 {"HOME" home "TERN_LEADER" "/dev/null" "XDG_RUNTIME_DIR" d "XDG_CONFIG_HOME" cfg
                                          "XDG_STATE_HOME" state "TERN_VARV" "inbox" "TERN_VARV_PANES" "0"} d)]
      (try
        (wait-for #(str/includes? (shown scr) "T2") 8.0 [scr])
        (pump scr 0.3 2)
        (check "varv: the Inbox shows the list" (str/includes? (shown scr) "second") scr)
        (check "varv: no mode line in either window" (not (re-find #"\*varv thread|\[RO\]" (shown scr))) scr)
        (check "varv: no ~ after the end" (zero? (tildes scr)) scr)
        (check "varv: no text cursor in the list; its line's colour marks the thread"
               (and (not (cursor-visible? scr)) (= "2c323c" (bg scr (first (cursor scr)) 30))) scr)
        (check "varv: no header line, neither status nor keys (g? lists them)"
               (not (re-find #"varv inbox|need you|1-9 pick|RET open" (shown scr))) scr)
        (check "varv: no line of only the thread's id over its details"
               (not-any? #(re-matches #"\s*T\d+\s*" %) (str/split-lines (shown scr))) scr)
        (check "varv: a heading's hidden stars are blanks, not stars that show on glass"
               (not (str/includes? (shown scr) "** History")) scr)
        (let [opaque (vec (remove #(nil? (bg scr % 59)) (range (rows scr))))]
          (check (str "varv: the empty cells show the terminal's background, but for the cursor's line (opaque rows: " opaque ")")
                 (= opaque [(first (cursor scr))]) scr))
        (send! scr "g?")
        (wait-for #(str/includes? (shown scr) "varv keys") 5.0 [scr])
        (check "varv: g? says the status the header said" (str/includes? (shown scr) "status     2 need you") scr)
        (finally
          (close! scr)
          (fs/delete-tree d))))))

(defn messages-check
  "No message stays stuck on the bottom row (T455, o7759). In varv's Inbox,
  . on a thread with no open ask is no error: nothing red shows. In a file,
  an error (E492) shows, stays through a key typed at once, and is gone
  after the next key once it had time to be read; a routine message goes
  on the next key; either goes by itself after its time. :messages lists
  them all afterwards."
  [tern]
  (let [d (tmpdir "tern-messages.")
        [cfg home state] (map #(path d %) ["cfg" "home" "state"])]
    (doseq [x [(path cfg "tern") home state]] (fs/create-dirs x))
    (spit (path d "f.txt") "one\ntwo\nthree\nfour\nfive\n")
    (spit (path cfg "tern" "init.clj")
          (str "(ns user.config (:require [tern.api :as t] [tern.mod.varv :as varv]))\n(t/reload-on-save! false)\n"
               "(load-file \"" (abs "src/clj/tern/mod/varv.clj") "\")\n(t/modules! :varv)\n"
               "(alter-var-root #'varv/listen! (constantly (fn [])))\n"
               "(alter-var-root #'varv/fetch-progress (constantly (fn [_] [])))\n"
               "(alter-var-root #'tern.main/message-ms (constantly 2000))\n(alter-var-root #'tern.main/error-ms (constantly 4000))\n"
               "(alter-var-root #'varv/call! (constantly (fn [{:keys [command]}] (case command :thread {:id \"T1\" :asks []} nil))))\n"
               "(alter-var-root #'varv/fetch (constantly (fn [] {:sections {:badge 0 :sections [{:section :new :threads [{:id \"T1\" :title \"first\"} {:id \"T2\" :title \"second\"}]}]} :lines []})))\n"))
    (let [env {"HOME" home "TERN_LEADER" "/dev/null" "XDG_RUNTIME_DIR" d "XDG_CONFIG_HOME" cfg "XDG_STATE_HOME" state}
          bottom (fn [scr] (strip (text scr (dec (rows scr)))))]
      (let [scr (screen [(abs tern)] 60 20 (assoc env "TERN_VARV" "inbox" "TERN_VARV_PANES" "0") d)]
        (try
          (wait-for #(str/includes? (shown scr) "T2") 8.0 [scr])
          (pump scr 0.3 2)
          (send! scr ".")
          (pump scr 0.5 2)
          (check "messages: . on a thread with no open ask shows no error" (not (str/includes? (bottom scr) "recommended")) scr)
          (send! scr "jk")
          (check "messages: nothing stays on the Inbox's bottom row" (= "" (bottom scr)) scr)
          (finally (close! scr))))
      (let [scr (screen [(abs tern) "f.txt"] 60 12 env d)]
        (try
          (pump scr 0.15 5)
          (send! scr ":nope\r")
          (check "messages: an error shows" (str/includes? (bottom scr) "E492") scr)
          (send! scr "j")
          (check "messages: a key typed at once leaves the error to be read" (str/includes? (bottom scr) "E492") scr)
          (sleep 2.0)
          (send! scr "j")
          (check "messages: the next key after that clears the error" (= "" (bottom scr)) scr)
          (send! scr "\u0007")
          (check "messages: C-g shows a routine message" (str/includes? (bottom scr) "lines") scr)
          (send! scr "k")
          (check "messages: the next key clears it" (= "" (bottom scr)) scr)
          (send! scr "\u0007")
          (wait-for #(= "" (bottom scr)) 8.0 [scr])
          (check "messages: a routine message goes by itself" (= "" (bottom scr)) scr)
          (send! scr ":nope\r")
          (wait-for #(= "" (bottom scr)) 8.0 [scr])
          (check "messages: an error goes by itself" (= "" (bottom scr)) scr)
          (send! scr ":messages\r")
          (wait-for #(str/includes? (shown scr) "E492") 3.0 [scr])
          (check "messages: :messages lists the error and the routine message"
                 (and (str/includes? (shown scr) "E492") (str/includes? (shown scr) "lines")) scr)
          (finally
            (close! scr)
            (fs/delete-tree d)))))))

(defn- grid [scr] (select-keys @scr [:cells :fg :bg]))

(defn- frames-of
  "Type KEYS and wait for WANT on the screen: every synchronized frame
  Tern drew meanwhile."
  [scr keys want]
  (swap! scr assoc :frames [])
  (send! scr keys)
  (wait-for #(str/includes? (shown scr) want) 5.0 [scr])
  (pump scr 0.3 1.5)
  (let [fs (:frames @scr)] (swap! scr dissoc :frames) fs))

(defn varv-pages-check
  "varv's pages under the Inbox (T426, o7507): RET on a thread shows its
  Worker's transcript where the thread was and the input box where the
  list was, the split where it was, in one frame with no blank one between;
  q goes back the same way. The page and the box are glass like the Inbox:
  no mode line, no ~, no echo line, the box keeps its cursor, and an error
  still shows on the bottom row."
  [tern]
  (let [d (tmpdir "tern-varv-pages.")
        [cfg home state conv] (map #(path d %) ["cfg" "home" "state" "conv"])]
    (doseq [x [(path cfg "tern") home state (path conv "super-W1")]] (fs/create-dirs x))
    (spit (path conv "super-W1" "messages.jsonl")
          "{\"role\":\"user\",\"content\":\"the brief\"}\n{\"role\":\"assistant\",\"content\":\"I am W1\"}\n")
    (spit (path cfg "tern" "init.clj")
          (str "(ns user.config (:require [tern.api :as t] [tern.mod.varv :as varv]))\n(t/reload-on-save! false)\n"
               "(load-file \"" (abs "src/clj/tern/mod/varv.clj") "\")\n(t/modules! :varv)\n"
               "(alter-var-root #'varv/listen! (constantly (fn [])))\n"
               "(alter-var-root #'varv/conversations-dir (constantly (fn [] \"" conv "\")))\n"
               "(alter-var-root #'varv/pane (let [real varv/pane] (constantly (fn [s] (if (= 'read! s) (fn [& _]) (real s))))))\n"
               "(alter-var-root #'varv/fetch-progress (constantly (fn [_] [])))\n"
               "(alter-var-root #'varv/fetch (constantly (fn [] {:sections {:badge 1 :sections [{:section :you :threads [{:id \"T1\" :title \"first\"} {:id \"T2\" :title \"second\"}]}]} :header \"varv inbox · 1 needs you\" :lines []})))\n"
               "(alter-var-root #'varv/call! (constantly (fn [{:keys [command]}] (case command :thread {:id \"T1\" :workers [{:id \"W1\" :state :working :conversation \"super-W1\" :started-at 1}]} nil))))\n"))
    (let [h 20
          scr (screen [(abs tern)] 60 h {"HOME" home "TERN_LEADER" "/dev/null" "XDG_RUNTIME_DIR" d "XDG_CONFIG_HOME" cfg
                                         "XDG_STATE_HOME" state "TERN_VARV" "inbox" "TERN_VARV_PANES" "0"} d)
          _ (swap! scr assoc :frames [])
          split (fn [g] (last (filter #(str/includes? (apply str (get-in g [:cells %])) "first") (range h)))) ; the list's top row, T1's
          blank? (fn [g] (every? (fn [row] (str/blank? (apply str row))) (:cells g)))]
      (try
        (wait-for #(str/includes? (shown scr) "T2") 8.0 [scr])
        (pump scr 0.3 2)
        (let [fs (:frames @scr)]
          (swap! scr dissoc :frames)
          (check "pages: the Inbox is glass from its first frame (o7635): no ~, no mode line, plain bottom rows"
                 (and (seq fs) (every? (fn [f] (and (not-any? #(= "~" (str/trim (apply str %))) (:cells f))
                                                    (every? nil? (peek (:bg f))) (every? nil? (peek (pop (:bg f)))))) fs))
                 scr))
        (let [inbox (grid scr)
              list-top (split inbox)
              open (frames-of scr "\r" "I am W1")
              page (grid scr)]
          (check "pages: RET draws the page in one frame, none blank, the page where the thread was"
                 (and (= 1 (count open)) (not-any? blank? open) (= (:cells (last open)) (:cells page))
                      (str/includes? (text scr 0) "T1 W1")) scr)
          (check "pages: no mode line, no ~ and no key hints on the page or its box"
                 (and (zero? (tildes scr)) (not (re-find #"\*varv|\[RO\]|NORMAL|i or C-n|\[w \]w" (shown scr)))) scr)
          (check "pages: the page and the box are glass" (and (nil? (bg scr 5 50)) (nil? (bg scr (+ list-top 3) 50)) (nil? (bg scr (dec h) 50))) scr)
          (send! scr ["i" "\u001b"])
          (check "pages: i goes to the box, where the list was, which keeps its cursor (a page has none); no echo line"
                 (and (cursor-visible? scr) (>= (first (cursor scr)) list-top) (str/blank? (text scr (dec h)))) scr)
          (send! scr "\u000b")
          (check "pages: back on the page, no cursor" (not (cursor-visible? scr)) scr)
          (send! scr ":nosuchcommand\r")
          (check "pages: an error still shows on the bottom row" (str/includes? (text scr (dec h)) "nosuchcommand") scr)
          (let [back (frames-of scr "q" "T2")]
            (check "pages: q goes back to the Inbox in one frame, none blank, the split where it was"
                   (and (= 1 (count back)) (not-any? blank? back) (= list-top (split (grid scr)))
                        (= (take list-top (:cells inbox)) (take list-top (:cells (grid scr))))) scr)))
        (finally
          (close! scr)
          (fs/delete-tree d))))))

(defn anchor-check
  "A view that shows its end (a varv transcript or detail pane, T442) keeps
  its last line on the bottom row whatever its window does: narrowed by a
  side split (oilfm in a Rex pane beside it, or :vsplit) its long lines wrap
  onto more rows and the view scrolls down; widened again they take fewer,
  and the view scrolls back up rather than leave blank rows under the end."
  [tern]
  (let [d (tmpdir "tern-anchor.")]
    (fs/create-dirs (path d "home"))
    (spit (path d "t.txt") (apply str (for [i (range 1 31)]
                                          (str "line " i " " (str/join " " (repeat (if (odd? i) 14 2) "wrapped words")) "\n"))))
    (let [h 20
          scr (screen [(abs tern) "t.txt"] 100 h {"HOME" (path d "home") "TERN_LEADER" "/dev/null"} d)
          ;; The text rows: all but the mode line and the command line.
          body (fn [] (vec (for [y (range (- (rows scr) 2))] (strip (text scr y)))))
          anchored? (fn [] (let [b (body)] (and (str/includes? (str/join " " b) "line 30")
                                                (not (str/blank? (peek b))) (not= "~" (peek b)))))]
      (try
        (pump scr 0.15 5)
        (send! scr [":setlocal wrap\r" "G"])
        (check "anchor: G shows the last line on the bottom row" (anchored?) scr)
        (resize! scr 50 h)
        (check "anchor: narrowed, the last line stays on the bottom row" (anchored?) scr)
        (resize! scr 100 h)
        (check "anchor: widened again, the last line is back on the bottom row, no blank rows under it" (anchored?) scr)
        (send! scr ["G"])
        (resize! scr 100 (+ h 8))
        (check "anchor: taller, still no blank rows under the end" (anchored?) scr)
        (resize! scr 100 h)
        (send! scr ["G" ":vsplit\r"])
        (send! scr [":close\r"])
        (check "anchor: a side split opened and closed leaves the end on the bottom row" (anchored?) scr)
        (finally
          (close! scr)
          (fs/delete-tree d))))))

(defn shebang-check
  "A script with no extension takes its language from its first line's
  shebang (T493): opened, typed into a new file and changed there, saved;
  a name with an extension keeps the extension's. The status line names
  the buffer's language."
  [tern]
  (let [d (tmpdir "tern-shebang.")
        env {"HOME" (path d "home") "TERN_LEADER" "/dev/null"}
        lang? (fn [scr l] (wait-for #(re-find (re-pattern (str "\\s" l "\\s+\\d+:\\d+\\s*$")) (status scr)) 3.0 [scr]))]
    (fs/create-dirs (path d "home"))
    (exe! (path d "tidy") "#!/usr/bin/env snabb\n(println :tidy)\n")
    (exe! (path d "tidy.txt") "#!/usr/bin/env snabb\n(println :tidy)\n")
    (try
      (let [scr (screen [(abs tern) "tidy"] 60 8 env d)]
        (try
          (pump scr 0.15 5)
          (check "shebang: #!/usr/bin/env snabb opens as clojure" (lang? scr "clojure") scr)
          (send! scr [":e tidy.txt\r"])
          (check "shebang: an extension wins (tidy.txt is text)" (lang? scr "text") scr)
          (send! scr [":e run\r" "i#!/usr/bin/env -S python3 -u" "\u001b"])
          (check "shebang: typed into a new file, python3 is python" (lang? scr "python") scr)
          (send! scr ["0fpcw" "bash" "\u001b"])
          (check "shebang: the first line changed to bash, sh" (lang? scr "sh") scr)
          (send! scr ["o" "#!/usr/bin/env node" "\u001b"])
          (check "shebang: a second line is not read" (lang? scr "sh") scr)
          (send! scr [":w\r"])
          (check "shebang: saved, still sh" (and (lang? scr "sh") (fs/exists? (path d "run"))) scr)
          (finally (close! scr))))
      (finally (fs/delete-tree d)))))

(defn filecolor-check
  "Names in the file tree (SPC e) and the file picker (SPC SPC) take GNU
  ls's colours, as skal's ls draws them, each hue in the theme's shade:
  a directory blue, a link cyan, an executable green, an archive red, a
  picture magenta, a plain file the text's own. LS_COLORS is empty, so
  both read dircolors' default table whatever the caller's environment
  sets. Two open folders' run.sh, one executable, have one line text but
  each its own colour."
  [tern]
  (let [d (tmpdir "tern-filecolor.")
        hues {"sub" "51afef" "link" "46d9ff" "run.sh" "98be65" "a.tar.gz" "ff6c6b" "pic.png" "c678dd" "notes.txt" "bbc2cf"}
        name-at (fn [scr nm] (first (for [y (range (- (rows scr) 2))
                                          :let [x (str/index-of (text scr y) nm)]
                                          :when (and x (re-find (re-pattern (str "(^|[\\s/])" (java.util.regex.Pattern/quote nm) "/?(\\s|$)")) (text scr y)))]
                                      [y x])))
        colours (fn [scr names] (into {} (for [nm names :let [[y x] (name-at scr nm)]] [nm (when y (fg scr y x))])))]
    (fs/create-dirs (path d "home"))
    (fs/create-dirs (path d ".git"))
    (fs/create-dirs (path d "sub"))
    (exe! (path d "run.sh") "#!/bin/sh\n")
    (fs/create-sym-link (path d "link") "run.sh")
    (doseq [f ["a.tar.gz" "pic.png" "notes.txt" "sub/inner.txt"]] (spit (path d f) "x\n"))
    (fs/create-dirs (path d "da"))
    (fs/create-dirs (path d "db"))
    (exe! (path d "da" "run.sh") "#!/bin/sh\n")
    (spit (path d "db" "run.sh") "x\n")
    (try
      (let [scr (screen [(abs tern) "notes.txt"] 70 16 {"HOME" (path d "home") "TERN_LEADER" "/dev/null" "LS_COLORS" ""} d)]
        (try
          (pump scr 0.15 5)
          (send! scr " e")
          (wait-for #(name-at scr "pic.png") 5.0 [scr])
          (let [seen (colours scr (keys hues))]
            (check (str "tree: every name in its ls colour " (pr-str seen)) (= hues seen) scr))
          (doseq [dir ["da" "db"]]
            (let [[y] (name-at scr dir)]
              (send! scr (str "gg" (when (pos? y) (str y "j")) "l"))))
          (wait-for #(= 2 (count (filter (fn [y] (re-find #"^\s{6,}run\.sh\s" (text scr y))) (range (- (rows scr) 2))))) 5.0 [scr])
          (let [inner (for [y (range (- (rows scr) 2))
                            :let [t (text scr y)]
                            :when (re-find #"^\s{6,}run\.sh\s" t)]
                        (fg scr y (str/index-of t "run.sh")))]
            (check (str "tree: da/run.sh (executable) green, db/run.sh plain, one line text " (pr-str inner))
                   (= ["98be65" "bbc2cf"] (vec inner)) scr))
          (send! scr " e")
          (send! scr "  ")
          (wait-for #(name-at scr "pic.png") 5.0 [scr])
          ;; fd lists files only: the picker shows no directory or link.
          (let [want (select-keys hues ["run.sh" "a.tar.gz" "pic.png"])
                seen (colours scr (keys want))]
            (check (str "picker: every file in its ls colour " (pr-str seen)) (= want seen) scr))
          (send! scr "\u001b")
          (finally (close! scr))))
      (finally (fs/delete-tree d)))))

(when (= *file* (System/getProperty "babashka.file"))
  (let [[what tern] *command-line-args*]
    ((get {"wrap" wrap-org-check "reload" reload-check "clipboard" clipboard-check "popup" popup-check "popup-stall" popup-stall-check
           "glass" glass-check "varv-glass" varv-glass-check "varv-pages" varv-pages-check "latin1" latin1-check "anchor" anchor-check
           "messages" messages-check "shebang" shebang-check "filecolor" filecolor-check} what) tern)
    (System/exit (if (seq @fails) 1 0))))
