(ns inbox-select-e2e
  "Selecting text in varv's Inbox with the pointer. Run inside `segel
  --headless-eval` (inbox_select_e2e.sh): a real headless segel, an isolated
  Kaj on it, and Tern's Inbox (a fake controller) in its two native panes, the
  thread over the list. In each pane, through segel's pointer and keys: a
  triple-click finds the row of a known line, a drag over part of it (forwards
  and backwards) copies exactly those columns, a double-click its word, and a
  click alone copies nothing. Prints INBOX-SELECT-E2E OK, or FAILED with what each gesture
  copied. KAJ_BIN and TERN_BIN pick the binaries."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [segel.core :as core]
            [segel.main :as vm]))

(defn pump-until! [pred ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (doseq [ev (core/step! 5)] (vm/handle-event! ev))
      (or (pred) (if (< (System/currentTimeMillis) deadline) (recur) false)))))
(defn pump! [ms] (pump-until! (constantly false) ms))

(def root (str (fs/parent (fs/parent (fs/parent (fs/absolutize *file*))))))
(def rt (str (fs/create-temp-dir {:prefix "inbox-select-"})))
(def home (str rt "/home"))
(def bin (str rt "/bin"))
(def cfg (str home "/.config/tern"))
(doseq [d [home bin cfg]] (fs/create-dirs d))
(def kaj-bin (str (fs/absolutize (or (System/getenv "KAJ_BIN") (fs/which "kaj")))))
(def tern-bin (str (fs/absolutize (or (System/getenv "TERN_BIN") (str root "/rel/tern")))))
;; Tern opens the list's pane with the kaj on its PATH.
(fs/create-sym-link (str bin "/kaj") kaj-bin)

;; The title of the one thread: in the list, and over the thread's page.
(def line "alpha bravo-charlie delta")
(spit (str cfg "/init.clj")
      (str/join "\n"
                ["(ns user.config (:require [tern.api :as t] [tern.mod.varv :as varv]))"
                 "(t/reload-on-save! false)"
                 (str "(load-file " (pr-str (str root "/src/clj/tern/mod/varv.clj")) ")")
                 "(t/modules! :varv)"
                 "(alter-var-root #'varv/listen! (constantly (fn [])))"
                 "(alter-var-root #'varv/fetch-progress (constantly (fn [_] [])))"
                 (str "(alter-var-root #'varv/fetch (constantly (fn [] "
                      (pr-str {:sections {:badge 1 :sections [{:section :you :threads [{:id "T1" :title line} {:id "T2" :title "second"}]}]}
                               :lines []}) ")))")
                 (str "(alter-var-root #'varv/call! (constantly (fn [{:keys [command]}] (case command :thread "
                      (pr-str {:id "T1" :title line :asks []}) " nil))))")]))

(def env {"WAYLAND_DISPLAY" (core/socket-name) "SEGEL_SOCKET" (core/ipc-path) "HOME" home
          "PATH" (str bin ":" (System/getenv "PATH"))
          "KAJ_SOCKET" (str (System/getenv "XDG_RUNTIME_DIR") "/kaj/kaj.sock")
          "KAJ_SHELL" "/bin/sh" "SHELL" "/bin/sh" "TERN_LEADER" "/dev/null" "TERN_VARV" "inbox"
          "TERN_VARV_SRC" (or (System/getenv "TERN_VARV_SRC") (str (fs/home) "/projects/varv/src"))
          "XDG_CONFIG_HOME" (str home "/.config") "XDG_STATE_HOME" (str home "/.state")})

(defn run-cmd [argv]
  (let [pr (p/process argv {:extra-env env :out :string :err :string})]
    (pump-until! #(not (.isAlive (:proc pr))) 5000)
    (when (.isAlive (:proc pr)) (p/destroy pr))
    (let [r @pr] (str (:out r) (:err r)))))
(defn ctl [& args] (str/trim (run-cmd (into [kaj-bin "ctl"] args))))
(defn tab [] (try (first (:tabs (json/parse-string (ctl "status") true))) (catch Exception _ nil)))
(defn say [& xs] (apply println "  " xs) (flush))

(defn slot
  "Where segel shows Kaj's pane ID: {:x :y :w :h}."
  [id]
  (let [tag (str "kaj-pane-" id)
        win (some (fn [[k w]] (when (= tag (:tag w)) k)) (:windows @vm/wm))]
    (some #(when (= win (or (:id %) (:win %))) %) (core/scene-windows))))

;; Kaj sizes a grid to its slot less 10 and 8 px of padding a side (vt_pane.zig
;; resizeFromPixels); a native pane draws that grid from the slot's corner.
(def pad [0 0])
(defn point!
  "The pointer to the middle of cell [COL ROW] of a pane in SLOT of COLS by ROWS cells."
  [{:keys [x y w h]} [cols rows] [col row]]
  (core/inject-pointer! (+ x (first pad) (* (+ col 0.5) (/ (- w 20.0) cols)))
                        (+ y (second pad) (* (+ row 0.5) (/ (- h 16.0) rows))))
  (pump! 15))
(defn button! [down?] (core/inject-button! 0x110 down?) (pump! 25))

(defn copied!
  "What Cmd+C (roder's Ctrl+Insert) copies; :nothing when it leaves the clipboard alone."
  []
  (let [pr (p/process ["wl-copy" "NOTHING"] {:extra-env env :out (str rt "/wl-copy.out") :err (str rt "/wl-copy.out")})]
    ;; wl-copy leaves a server behind that holds the selection: wait for the parent only.
    (pump-until! #(not (.isAlive (:proc pr))) 3000))
  (pump! 100)
  (core/inject-key! 2 110 true)
  (core/inject-key! 2 110 false)
  (let [paste #(run-cmd ["wl-paste" "--no-newline"])]
    (pump-until! #(not= "NOTHING" (paste)) 700)
    (let [s (paste)] (if (= "NOTHING" s) :nothing s))))

(defn clicks! [slot size cell n]
  ;; Past the double-click time, so earlier clicks do not count.
  (pump! 600)
  (point! slot size cell)
  (dotimes [_ n] (button! true) (button! false)))

(defn drag! [slot size [c0 row] c1]
  (pump! 600)
  (point! slot size [c0 row])
  (button! true)
  (doseq [c (if (< c0 c1) (range (inc c0) (inc c1)) (range (dec c0) (dec c1) -1))] (point! slot size [c row]))
  (button! false)
  (copied!))

(defn check-pane
  "{gesture [copied wanted]} for pane ID, or {:row ...} when no row copies the line."
  [id [_ rows :as size]]
  (let [s (slot id)
        focus (ctl "pair.focus" (str id))
        _ (pump! 200)
        whole (fn [row] (clicks! s size [2 row] 3) (copied!))
        seen (atom #{})
        found (some (fn [row] (let [t (whole row)] (swap! seen conj t) (when (and (string? t) (str/includes? t line)) [row t]))) (range (min rows 12)))]
    (say "pane" id size "slot" (select-keys s [:x :y :w :h]) "row and text:" (pr-str found) focus)
    (if-not found
      {:row [@seen line]}
      (let [[row text] found
            ;; Triple-click copies from column 0, so an index in the text is a column.
            word (second (str/split line #" "))
            c0 (str/index-of text word)
            c1 (+ c0 (count word) -1)]
        {:drag [(drag! s size [c0 row] c1) word]
         :across [(drag! s size [(+ c0 2) row] (+ c1 3)) (subs text (+ c0 2) (+ c1 4))]
         :backwards [(drag! s size [c1 row] c0) word]
         :word [(do (clicks! s size [(+ c0 3) row] 2) (copied!)) word]
         :click [(do (clicks! s size [(+ c0 3) row] 1) (copied!)) :nothing]}))))

(def kaj (p/process [kaj-bin "server"] {:extra-env env :out (str rt "/kaj.out") :err (str rt "/kaj.err")}))
(try
  (assert (pump-until! tab 8000) "kaj starts with a tab")
  (let [owner (:id (tab))
        b64 #(.encodeToString (java.util.Base64/getEncoder) (.getBytes ^String %))]
    (ctl "input" (str owner) (b64 (str "exec " tern-bin "\r")))
    (assert (pump-until! #(let [t (tab)] (and (= "native_sgtg2" (:mode t)) (pos? (or (:pair_id t) 0)))) 20000)
            "the Inbox draws in two native panes")
    (pump! 2000)
    (let [t (tab)
          pair (:pair_id t)
          got {:thread (check-pane owner [(:cols t) (:rows t)])
               :list (check-pane pair [(:cols t) (:pair_rows t)])}
          bad (for [[pane gs] got [g [have want]] gs :when (not= have want)] [pane g])]
      (doseq [[pane gs] got [g [have want]] gs] (say pane g "copied" (pr-str have) "want" (pr-str want)))
      (println (if (empty? bad) "INBOX-SELECT-E2E OK" (str "INBOX-SELECT-E2E FAILED: " (pr-str (vec bad)))))))
  (catch Throwable e
    (println "INBOX-SELECT-E2E FAILED:" (ex-message e))
    (println "status" (ctl "status"))
    (println (slurp (str rt "/kaj.err"))))
  (finally (p/destroy-tree kaj)
           ;; Kaj writes its checkpoint as it exits: wait, then remove the scratch dir.
           (pump-until! #(not (.isAlive (:proc kaj))) 5000)
           (fs/delete-tree rt)))
