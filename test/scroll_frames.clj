;; Scrolling frames (T407): Tern in a pty, read by a small terminal model
;; that may show the screen at any byte, as Ghostty and Rex do, except while
;; a frame is inside synchronized output (DEC mode 2026). k and j walk a
;; plain file and an Org transcript up and down, in one window and in two
;; stacked windows, and for every key:
;;
;;   - every screen a terminal could show is the frame before or the frame
;;     after: never half drawn or half shifted;
;;   - the frame after equals a full redraw (F12 here invalidates and
;;     redraws), so scroll regions and damage tracking leave nothing stale;
;;   - a key that scrolls the view by one line writes at most BUDGET bytes,
;;     not the whole window again.
;;
;; Run: snabb test/scroll_frames.clj rel/tern [--real 'worker T402']
;; (--real opens a varv view through TERN_VARV instead, with your own state).
;; Exits 1 on a failure.
(require '[babashka.fs :as fs] '[clojure.string :as str] '[snabb.pty :as pty])

(def cols 100)
(def rows 30)
;; Bytes for one key that scrolls a full-width window one line: the
;; terminal scrolls it (DECSTBM, SD/SU), and Tern writes the new line, the
;; cursor line's old and new rows and the status line, with their colours
;; (about 530 for the plain file, 920 for the transcript at 100 columns,
;; where the whole window was 2,300 to 3,800). Side by side windows cannot
;; be scrolled alone, so each rewrites its half.
(def budget 1200)
(def budget-side 2500)

(defn- width
  "Columns CP takes: 0 for a combining mark or variation selector, 2 for an
  East Asian wide or fullwidth character (the ranges of Unicode's EAW W and
  F that text uses), else 1."
  [cp]
  (cond (or (<= 0x300 cp 0x36f) (<= 0x1ab0 cp 0x1aff) (<= 0x1dc0 cp 0x1dff) (<= 0x20d0 cp 0x20ff)
            (<= 0xfe20 cp 0xfe2f) (<= 0xfe00 cp 0xfe0f)) 0
        (or (<= 0x1100 cp 0x115f) (<= 0x2e80 cp 0x303e) (<= 0x3041 cp 0x33ff) (<= 0x3400 cp 0x4dbf)
            (<= 0x4e00 cp 0x9fff) (<= 0xa000 cp 0xa4cf) (<= 0xac00 cp 0xd7a3) (<= 0xf900 cp 0xfaff)
            (<= 0xfe30 cp 0xfe4f) (<= 0xff00 cp 0xff60) (<= 0xffe0 cp 0xffe6) (<= 0x1f300 cp 0x1f64f)
            (<= 0x1f900 cp 0x1f9ff) (<= 0x20000 cp 0x3fffd)) 2
        :else 1))

;; The terminal: cells of [char fg bg]; CUP, SGR, EL, ED, DECSTBM, SU, SD,
;; IL, DL, IND, RI, and mode 2026. Erases fill with the current background,
;; as Ghostty's do.
(defn term [] {:fg nil :bg nil :cells (vec (repeat rows (vec (repeat cols [" " nil nil])))) :y 0 :x 0 :top 0 :bot (dec rows) :sync false})
(defn- blank [t] [" " nil (:bg t)])
(defn- shift [t dir n top bot]
  (let [top (or top (:top t)) bot (or bot (:bot t))
        row (vec (repeat cols (blank t)))]
    (update t :cells (fn [cells]
                       (nth (iterate (fn [c]
                                       (let [band (subvec c top (inc bot))
                                             band (if (= dir :up) (conj (subvec band 1) row) (into [row] (pop band)))]
                                         (into (into (subvec c 0 top) band) (subvec c (inc bot)))))
                                     cells)
                            n)))))
(defn- scroll-up [t n & [top bot]] (shift t :up n top bot))
(defn- scroll-down [t n & [top bot]] (shift t :down n top bot))
(defn text [cells] (map-indexed (fn [y r] (format "%2d|%s|" y (apply str (map first r)))) cells))

(def ^:private csi-rx #"^\[([0-9;:?<=>]*)([ -/]*)([@-~])")

(defn tokens
  "BYTES split into escape sequences and characters, each a byte vector."
  [^bytes bs]
  (let [n (alength bs) b #(bit-and (aget bs %) 0xff) s (String. bs "ISO-8859-1")]
    (loop [i 0 out (transient [])]
      (if (>= i n)
        (persistent! out)
        (let [c (b i)]
          (if (= c 0x1b)
            (let [k (when (< (inc i) n) (b (inc i)))]
              (cond
                (= k (int \[)) (let [[m] (re-find csi-rx (subs s (inc i) (min n (+ i 1 256))))
                                      e (+ i 1 (count m))]
                                  (recur e (conj! out (subs s i e))))
                (#{(int \]) (int \_) (int \P)} k)
                (let [e1 (str/index-of s "\u001b\\" i) e2 (str/index-of s "\u0007" i)
                      e (apply min (remove nil? [(some-> e1 (+ 2)) (some-> e2 inc)]))]
                  (recur e (conj! out (subs s i e))))
                :else (recur (+ i 2) (conj! out (subs s i (min n (+ i 2)))))))
            (let [w (cond (< c 0x80) 1 (< c 0xe0) 2 (< c 0xf0) 3 :else 4)
                  e (min n (+ i w))]
              (recur e (conj! out (subs s i e))))))))))

(defn- sgr [t a]
  (loop [t t k 0]
    (if (>= k (count a))
      t
      (let [v (a k)]
        (cond (= v 0) (recur (assoc t :fg nil :bg nil) (inc k))
              (and (#{38 48} v) (< (+ k 4) (count a)) (= 2 (a (inc k))))
              (let [rgb (apply format "%02x%02x%02x" (subvec a (+ k 2) (+ k 5)))]
                (recur (assoc t (if (= v 38) :fg :bg) rgb) (+ k 5)))
              (= v 39) (recur (assoc t :fg nil) (inc k))
              (= v 49) (recur (assoc t :bg nil) (inc k))
              :else (recur t (inc k)))))))

(defn- csi [t p f]
  (let [priv (and (seq p) (#{\? \< \= \>} (first p)))
        args (if (seq p) (mapv #(if (re-matches #"\d+" %) (parse-long %) 0) (str/split (if priv (subs p 1) p) #"[;:]" -1)) [])
        a0 (if (seq args) (args 0) 0)
        clamp (fn [v lo hi] (min (max v lo) hi))]
    (if priv
      (if (and (some #{2026} args) (#{"h" "l"} f)) (assoc t :sync (= f "h")) t)
      (case f
        ("H" "f") (assoc t :y (dec (clamp a0 1 rows)) :x (dec (clamp (if (> (count args) 1) (args 1) 1) 1 cols)))
        "m" (sgr t (if (seq args) args [0]))
        "K" (let [xs (case a0 0 (range (:x t) cols) 1 (range 0 (inc (:x t))) (range cols))]
              (update-in t [:cells (:y t)] (fn [row] (reduce #(assoc %1 %2 (blank t)) row xs))))
        "J" (if (= a0 2) (assoc t :cells (vec (repeat rows (vec (repeat cols (blank t))))))
                (throw (ex-info (str "ED " p " not modelled") {})))
        "r" (assoc t :top (dec (max a0 1)) :bot (dec (min (if (and (> (count args) 1) (pos? (args 1))) (args 1) rows) rows)) :y 0 :x 0)
        "S" (scroll-up t (max a0 1))
        "T" (scroll-down t (max a0 1))
        ("L" "M") (if (<= (:top t) (:y t) (:bot t))
                    ((if (= f "L") scroll-down scroll-up) t (max a0 1) (:y t) (:bot t))
                    t)
        "A" (assoc t :y (max 0 (- (:y t) (max a0 1))))
        "B" (assoc t :y (min (dec rows) (+ (:y t) (max a0 1))))
        "C" (assoc t :x (min (dec cols) (+ (:x t) (max a0 1))))
        "D" (assoc t :x (max 0 (- (:x t) (max a0 1))))
        "G" (assoc t :x (dec (min (max a0 1) cols)))
        "d" (assoc t :y (dec (min (max a0 1) rows)))
        "q" t
        (throw (ex-info (str "CSI " p f " not modelled") {}))))))

(defn apply-token [t ^String tok]
  (let [c (int (.charAt tok 0))]
    (cond
      (= c 0x1b)
      (cond (and (> (count tok) 1) (= \[ (.charAt tok 1)))
            (csi t (subs tok 2 (dec (count tok))) (subs tok (dec (count tok))))
            (= tok "\u001bM") (if (= (:y t) (:top t)) (scroll-down t 1) (update t :y #(max 0 (dec %))))
            (= tok "\u001bD") (if (= (:y t) (:bot t)) (scroll-up t 1) (update t :y #(min (dec rows) (inc %))))
            :else t)
      (< c 0x20)
      (case c
        13 (assoc t :x 0)
        10 (if (= (:y t) (:bot t)) (scroll-up t 1) (update t :y #(min (dec rows) (inc %))))
        8 (update t :x #(max 0 (dec %)))
        t)
      :else
      (let [ch (String. (.getBytes tok "ISO-8859-1") "UTF-8")
            cp (.codePointAt ch 0)
            w (width cp)
            {:keys [x y fg bg]} t]
        (if (zero? w)
          t
          (cond-> (update t :x + w)
            (and (< y rows) (< x cols)) (assoc-in [:cells y x] [ch fg bg])
            (and (< y rows) (= w 2) (< (inc x) cols)) (assoc-in [:cells y (inc x)] ["" fg bg])))))))

(defn- now [] (/ (System/nanoTime) 1e9))

(def ^:dynamic *dir* nil)

(defn start [tern argv env]
  {:term (atom (term)) :p (pty/spawn (into [tern] argv) {:rows rows :cols cols :extra-env env :dir *dir*})})

(defn read-out
  "What Tern writes until QUIET seconds pass with nothing, for at most MOST."
  ([s quiet] (read-out s quiet 5.0))
  ([s quiet most]
   (let [end (+ (now) most) out (java.io.ByteArrayOutputStream.)]
     (loop []
       (when (< (now) end)
         (let [d (pty/read (:p s) {:max (bit-shift-left 1 20) :timeout-ms (long (* quiet 1000))})]
           (when (and d (pos? (alength ^bytes d)))
             (.write out ^bytes d 0 (alength ^bytes d))
             (recur)))))
     (.toByteArray out))))

(defn key!
  "Sends K; returns [bytes, the screens a terminal could show]."
  ([s k] (key! s k 0.08))
  ([s k quiet]
   (when (seq k) (pty/write (:p s) k))
   (let [data (read-out s quiet)
         shown (reduce (fn [shown tok]
                         (swap! (:term s) apply-token tok)
                         (if (:sync @(:term s)) shown (conj shown (:cells @(:term s)))))
                       [(:cells @(:term s))] (tokens data))]
     [data shown])))

(def fails (atom []))
(defn report
  ([what ok] (report what ok ""))
  ([what ok detail]
   (println (str (if ok "ok   " "FAIL ") what))
   (when-not ok
     (swap! fails conj what)
     (when (seq detail) (println detail)))))

(defn- text-of [snap] (str/join "\n" (text snap)))

(defn walk
  "G, then k PRESSES times, then j as many; checks each key's frames."
  [name tern argv env & {:keys [setup presses wait budget] :or {setup "" presses 60 wait "" budget budget}}]
  (let [t (start tern argv env)]
    (try
      (key! t "" 0.8)
      (when (seq wait)
        (let [end (+ (now) 10)]
          (while (and (not (str/includes? (text-of (:cells @(:term t))) wait)) (< (now) end)) (key! t "" 0.3))))
      (when (seq setup) (key! t setup 0.4))
      (key! t "G" 0.4)
      (key! t "\u001b[24~" 0.3)
      (let [r (reduce (fn [acc k]
                        (let [[data shown] (key! t k)
                              before (first shown) after (peek shown)
                              bad (filter #(and (not= % before) (not= % after)) shown)
                              acc (cond-> acc (seq bad) (-> (update :torn inc) (update :first-torn #(or % [k (first bad)]))))
                              [_ full] (key! t "\u001b[24~")
                              acc (cond-> acc (not= (peek full) after) (-> (update :stale inc) (update :first-stale #(or % [k after (peek full)]))))]
                          (cond-> acc (not= (first before) (first after)) (update :sizes conj (alength ^bytes data)))))
                      {:torn 0 :stale 0 :sizes []}
                      (concat (repeat presses "k") (repeat presses "j")))
            sizes (vec (sort (:sizes r)))
            p (fn [q] (if (seq sizes) (sizes (min (dec (count sizes)) (int (* q (count sizes))))) 0))
            mx (if (seq sizes) (peek sizes) 0)]
        (println (format "%s: %d keys, %d scrolled the view; bytes per scroll p50 %d, p99 %d, max %d" name (* 2 presses) (count sizes) (p 0.5) (p 0.99) mx))
        (report (format "%s: no half-drawn or half-shifted screen (torn on %d keys)" name (:torn r)) (zero? (:torn r))
                (if-let [[k m] (:first-torn r)] (format "after %s a terminal could show this between frames:\n%s" (pr-str k) (text-of m)) ""))
        (report (format "%s: every frame equals a full redraw (%d differ)" name (:stale r)) (zero? (:stale r))
                (if-let [[k a f] (:first-stale r)] (format "after %s:\n%s\na full redraw:\n%s" (pr-str k) (text-of a) (text-of f)) ""))
        (report (str name ": the view scrolled") (> (count sizes) (quot presses 2)))
        (report (format "%s: a one-line scroll writes at most %d bytes (max %d)" name budget mx) (and (seq sizes) (<= mx budget)))
        ;; Idle, a Tern whose screen did not change writes nothing (the varv
        ;; views redraw on a timer: no cursor hide, show or reshape).
        (read-out t 0.3 0.5)
        (let [idle (read-out t 1.2 1.2)]
          (report (format "%s: idle for a second, it writes nothing (%d bytes)" name (alength ^bytes idle)) (zero? (alength ^bytes idle))
                  (pr-str (String. ^bytes idle 0 (min 200 (alength ^bytes idle)) "ISO-8859-1")))))
      (finally (pty/close (:p t))))))

(defn transcript
  "An Org transcript as varv's views draw one: headings, prose, links,
  frames, a table and wide characters."
  []
  (str (str/join "\n"
                 (into ["W566 transcript   i or C-n write  TAB result  RET open path  gr reload  q close"]
                       (mapcat (fn [i]
                                 [(format "* [Mail %04d] [T407 reply p-%d]" i i)
                                  (format "  - When this reply is handled, run (super-answered! \"p-%d\")." i)
                                  "  ╭─ clojure"
                                  (format "    (super-note! \"step %d: *bold* and ~code~ and [[https://example.com/%d][a link]]\")" i i)
                                  "  ╰─" "  ╭─ result" "    => nil" "  ╰─"
                                  (format "    The text wraps here at the window, %s." (apply str (repeat (mod i 4) "a sentence of words ")))
                                  "    | col | 値 |" "    |-----+----|" (format "    | %d | 漢字 |" i) ""])
                               (range 120))))
       "\n"))

(defn plain [] (apply str (for [i (range 2000)] (str i " " (apply str (repeat (mod i 6) "lorem ipsum dolor ")) "\n"))))

(let [args (vec *command-line-args*)
      tern (str (fs/absolutize (or (first args) "rel/tern")))
      d (str (fs/create-temp-dir {:prefix "tern-scroll."}))]
  (try
    (doseq [x ["home" "cfg/tern" "run" "state"]] (fs/create-dirs (fs/path d x)))
    (spit (str d "/cfg/tern/init.clj")
          (str "(ns user.config (:require [tern.api :as t]))\n"
               "(t/command! \"full-redraw\" \"Draw every cell again.\" #(do (tern.core/invalidate) (tern.core/redraw)))\n"
               "(t/bind! :normal \"<f12>\" \"full-redraw\")\n"))
    (spit (str d "/plain.txt") (plain))
    (spit (str d "/transcript.org") (transcript))
    (let [env {"HOME" (str d "/home") "TERN_LEADER" "/dev/null" "TERM" "xterm-256color"
               "XDG_CONFIG_HOME" (str d "/cfg") "XDG_RUNTIME_DIR" (str d "/run") "XDG_STATE_HOME" (str d "/state")}
          real-i (.indexOf args "--real")]
      (if (>= real-i 0)
        (let [view (args (inc real-i))
              home (System/getenv "HOME")
              real (assoc env "HOME" home "XDG_STATE_HOME" (or (System/getenv "XDG_STATE_HOME") (str home "/.local/state")) "TERN_VARV" view)]
          ;; Your own transcripts run wider than these: the budget is the
          ;; side by side one.
          (walk (str "varv " view) tern [] real :presses 80 :wait "NORMAL" :budget budget-side))
        ;; Tern runs in the temp dir, as the Python harness did after chdir.
        (binding [*dir* d]
          (walk "plain file" tern ["plain.txt"] env)
          (walk "Org transcript" tern ["transcript.org"] env)
          (walk "Org transcript, two windows" tern ["transcript.org"] env :setup ":split\r")
          (walk "plain file, side by side" tern ["plain.txt"] env :setup ":vsplit\r" :budget budget-side))))
    (finally (fs/delete-tree d)))
  (when (seq @fails)
    (println (count @fails) "failed")
    (System/exit 1))
  (println "all scroll frame checks pass"))
