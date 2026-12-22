(ns tern.main
  "The loop: read a key, look it up in the keymaps (which-key after a
  pause on a prefix), else hand it to the Vim engine; run what the engine
  asked for, timers, posted work and config reloads; draw."
  (:require [clojure.string :as str]
            [tern.api :as t]
            [tern.control :as control]
            [tern.pair :as pair]
            [tern.reload :as reload]
            [tern.resume :as resume]))

(def which-key-ms 400)
(def timeout-ms 600)

;; The echo line forgets a message, as Vim and Emacs do (T455): on the next
;; key, or after message-ms (an error: error-ms). An error outlasts keys
;; typed in its first error-read-ms, so it can be read; :messages (SPC h e)
;; keeps them all. A prompt (recording @q, a jump's char 1:) stays while
;; its state lasts.
(def message-ms 4000)
(def error-ms 10000)
(def error-read-ms 1500)

(defonce shown (atom nil))

(defn- note-message!
  "The message the command line holds: {:gen :at :text :error :sticky}, a
  new one logged."
  []
  (let [[gen text error sticky] (tern.core/message-state)]
    (when (not= gen (:gen @shown))
      (reset! shown {:gen gen :at (System/currentTimeMillis) :text text :error error :sticky sticky})
      (when (and (seq text) (not sticky)) (t/log-message! text error)))
    @shown))

(defn- expires? [{:keys [text sticky]}] (and (seq text) (not sticky)))

(defn- clear-message! [{:keys [gen]}]
  (tern.core/clear-message! gen)
  (swap! shown assoc :text ""))

(defn- expire-message!
  "The message goes once it has been shown its time."
  []
  (let [{:keys [at error] :as s} (note-message!)]
    (when (and (expires? s) (>= (- (System/currentTimeMillis) at) (if error error-ms message-ms)))
      (clear-message! s))))

(defn- mode-keys
  "The keymaps to try for the current mode, most specific first."
  []
  (let [m (tern.core/mode)
        b (t/buffer)
        base (case m
               (:visual :visual_line :visual_block) [:visual :motion]
               (:insert :replace) [:insert]
               :cmdline []
               [:normal :motion])]
    (concat (map (fn [x] [:buffer-mode (:name b) x]) base)
            [[:buffer (:name b)]]
            ;; q and the like for every *buffer*, as Emacs's special-mode:
            ;; not while typing in one (*scratch*).
            (when (and (str/starts-with? (str (:name b)) "*") (not (#{:insert :replace} m))) [[:buffer "*"]])
            (map (fn [x] [:lang-mode (:lang b) x]) base)
            [[:lang (:lang b)]]
            base
            [:global])))

(defn- km-get [k] (get @t/keymaps k))

(defn lookup
  "For the keys typed so far: {:exact target :prefix? bool}."
  [ks]
  (let [maps (keep km-get (mode-keys))
        n (count ks)]
    {:exact (some #(get % ks) maps)
     :prefix? (boolean (some (fn [m] (some (fn [[k _]] (and (> (count k) n) (= ks (subvec k 0 n)))) m)) maps))}))

(defn- label-of [ks target]
  (or (some #(get @t/labels [% ks]) (mode-keys))
      (get @t/labels [:group ks])
      (cond (string? target) (if (str/starts-with? target "keys:") (subs target 5) target)
            (fn? target) "(function)"
            :else "+prefix")))

(defn which-key
  "The popup of what can follow the prefix ks."
  [ks]
  (let [maps (keep km-get (mode-keys))
        n (count ks)
        nexts (->> maps
                   (mapcat (fn [m] (keep (fn [[k target]]
                                           (when (and (> (count k) n) (= ks (subvec k 0 n)))
                                             (let [nk (subvec k 0 (inc n))]
                                               [nk (if (= (count k) (inc n)) target ::group)])))
                                         m)))
                   (reduce (fn [acc [nk tg]] (if (contains? acc nk) acc (assoc acc nk tg))) {})
                   (sort-by (fn [[nk _]] (str/lower-case (tern.core/key-name (peek nk))))))
        cells (for [[nk tg] nexts]
                (format "%s  %s" (tern.core/key-name (peek nk))
                        (let [l (if (= tg ::group) (str "+" (or (get @t/labels [:group nk]) "prefix")) (label-of nk tg))]
                          (subs l 0 (min 24 (count l))))))
        [_ cols] (tern.core/size)
        per (max 1 (quot (or cols 80) 28))
        lines (mapv #(str/join "\t" %) (partition-all per cells))]
    (tern.core/popup! (t/key-names ks) lines nil false)))

(defn run-target [target]
  (cond (fn? target) (try (target) (catch Throwable e (t/error-message (ex-message e))))
        (and (string? target) (str/starts-with? target "keys:")) (tern.core/feed-keys (subs target 5))
        (string? target) (t/run-command target)
        (keyword? target) (t/run-command (name target))
        :else (t/error-message "bad binding" (pr-str target))))

(defonce pending (atom []))

(defn- flush-to-engine! [ks]
  (doseq [k ks] (tern.core/feed k)))

(def ^:private k-esc (tern.core/parse-key "ESC"))
(def ^:private alt-bit (- (tern.core/parse-key "M-a") (int \a)))

(defn- esc-then-key
  "A terminal sends Alt+x as ESC x, and a lone ESC is Escape only when
  nothing follows it in the same read: ESC then : typed while Tern was
  busy reads as M-:. When no keymap binds that Alt key (a character, not
  a named key), it was the two keys, as Vim reads them: [ESC x]. Else nil."
  [k]
  (when (and (pos? (bit-and k alt-bit)) (< (bit-and k 0xffffff) 0x110000))
    (let [{:keys [exact prefix?]} (lookup (conj @pending k))]
      (when-not (or exact prefix?) [k-esc (bit-and-not k alt-bit)]))))

(declare handle-key*)

(defn handle-key
  "One key typed: keymaps apply when the engine waits for a new command
  (or in Insert mode); otherwise the key is the engine's."
  [k]
  (if-let [ks (esc-then-key k)]
    (run! handle-key ks)
    (handle-key* k)))

(defn- handle-key*
  [k]
  (when @t/tip
    (reset! t/tip false)
    (tern.core/popup! nil [] nil false))
  (let [m (tern.core/mode)
        b0 (:handle (t/buffer))
        c0 (tern.core/cursor)
        ours? (or (seq @pending)
                  (#{:insert :replace} m)
                  (and (#{:normal :visual :visual_line :visual_block} m) (= :idle (tern.core/state))))]
    (if-not ours?
      (do (tern.core/feed k)
          (when (or (not= b0 (:handle (t/buffer)))
                    (and (not= c0 (tern.core/cursor)) (str/starts-with? (str (:name (t/buffer))) "*")))
            (t/run-hook :after-command)))
      (let [ks (conj @pending k)
            {:keys [exact prefix?]} (lookup ks)]
        (cond
          (and exact (not prefix?)) (do (reset! pending []) (tern.core/popup! nil [] nil false) (run-target exact) (t/run-hook :after-command))
          prefix? (reset! pending ks)
          :else (do (reset! pending []) (tern.core/popup! nil [] nil false) (flush-to-engine! ks)
                    (when (= :insert m) (t/run-hook :insert-char k))
                    (when (or (not= b0 (:handle (t/buffer)))
                              (and (not= c0 (tern.core/cursor)) (str/starts-with? (str (:name (t/buffer))) "*")))
                      (t/run-hook :after-command))))))))

(defn- timeout-pending!
  "A prefix waited long enough: an exact binding on it runs."
  []
  (let [ks @pending
        {:keys [exact]} (lookup ks)]
    (when exact
      (reset! pending [])
      (tern.core/popup! nil [] nil false)
      (run-target exact))))

;; Requests from the engine: an ex command it does not know, LSP keys.

(defn handle-request [r]
  (cond
    (str/starts-with? r "ex ")
    (let [line (str/trim (subs r 3))
          [cmd & args] (str/split line #"\s+" 2)
          cmd (str/replace cmd #"!$" "")]
      (cond (get @t/commands cmd) (binding [t/*args* (first args)] (t/run-command cmd))
            :else (t/error-message (str "E492: Not an editor command: " line))))
    (= r "write")
    (if-let [f (get @t/writers (:name (t/buffer)))]
      (try (f) (catch Throwable e (t/error-message (str "write: " (or (ex-message e) e)))))
      (t/error-message "E32: No file name"))
    (get @t/commands r) (t/run-command r)
    :else (t/error-message "nothing handles" r)))

(defn- run-timers! []
  (let [now (System/currentTimeMillis)]
    (doseq [[id {:keys [ms f next]}] @t/timers]
      (when (>= now next)
        (swap! t/timers assoc-in [id :next] (+ now ms))
        (try (tern.core/deadline! 200) (f)
             (catch Throwable e (t/error-message (str "timer " id ": " (ex-message e))))
             (finally (tern.core/deadline! 0)))))))

(defn- run-posted! []
  (let [q @t/inbox]
    (when (seq q)
      (reset! t/inbox clojure.lang.PersistentQueue/EMPTY)
      (doseq [f q]
        (try (f) (catch Throwable e (t/error-message (ex-message e))))))))

(defn step!
  "One turn of the loop."
  []
  (tern.core/redraw)
  (let [before (note-message!)
        wait (cond (seq @pending) which-key-ms
                   (or (seq @t/timers) (seq @t/inbox)) 100
                   (expires? before) 250
                   :else 1000)
        k (tern.core/read-key wait)]
    (when k (reload/key-seen!))
    (if k
      (if (pair/attached?)
        (do (pair/before-key!)
            (handle-key k)
            (pair/after-key!))
        (handle-key k))
      (when (seq @pending)
        ;; A pause on a prefix: which-key; a longer one runs an exact match.
        (if (:exact (lookup @pending))
          (timeout-pending!)
          (which-key @pending))))
    (when-let [r (tern.core/take-request)] (handle-request r))
    ;; A key clears the message it found, unless that key set a new one
    ;; (clear-message! keeps a newer one) or it is an error still being read.
    (when (and k (expires? before)
               (or (not (:error before)) (>= (- (System/currentTimeMillis) (:at before)) error-read-ms)))
      (clear-message! before))
    (run-posted!)
    (run-timers!)
    (expire-message!)
    ;; Config: init.clj when saved, and requests from other Terns (tern.reload).
    (reload/check-reload!)
    (reload/check-requests! (seq @pending))))

(declare run)

(defn main
  "From Zig: run, and print what killed it after the terminal is back."
  [files]
  (try (run files)
       (catch Throwable e
         (tern.core/leave-terminal!)
         (binding [*out* *err*]
           (println "tern:" (or (ex-message e) (str e)))
           (println (pr-str e))))))

(defn run
  "The editor, until :q."
  [files]
  (tern.core/enter-terminal!)
  (try
    (require 'tern.default)
    ((resolve 'tern.default/init!))
    (reload/start!)
    (control/start!)
    (reload/load-config!)
    ;; tern --restore FILE: a restart in place (SPC q r) reopens its files.
    ;; tern --resume FILE: the terminal brings this Tern back (OSC 7577).
    (case (first files)
      "--restore" (reload/restore! (second files))
      "--resume" (resume/resume! (second files))
      (doseq [f files] (tern.core/open! f)))
    (resume/start! (when (= "--resume" (first files)) (second files)))
    (t/run-hook :startup)
    ;; What startup posted (TERN_VARV's view, T426) runs before the first
    ;; frame, so that frame is already the view in its own style: no
    ;; flash of the empty buffer's ~ rows, mode line and cursor line.
    (run-posted!)
    (loop []
      (try (step!)
           (catch Throwable e
             (tern.core/deadline! 0)
             (reset! pending [])
             (t/error-message (str "error: " (or (ex-message e) e)))))
      (when-not (tern.core/quit?) (recur)))
    ;; Only :q and its kin end the loop; a closed terminal kills Tern
    ;; (SIGHUP), which leaves the record for the restart.
    (resume/quit!)
    (t/run-hook :quit)
    (finally (pair/stop!) (tern.core/leave-terminal!))))
