(ns pair-e2e
  "A pair (T415) in real Kaj panes of a throwaway headless Kaj (kajdrive's,
  never your own): :pair 8 opens a pane under Tern's with `kaj ctl
  pair.open`, `tern --attach` hands it over, and Tern draws its top window in
  its own pane and the bottom window and the command line in the new one.
  Checked through Kaj: the tab's pair pane and the rows it asked for, each
  pane's screen, keys typed in either pane going to that pane's window, C-j
  and C-k moving Kaj's focus between the panes (pair.focus, the tab's
  pair_focus), and closing the bottom pane making Tern one pane again.

  Run: snabb test/pair_e2e.clj [rel/tern]; exits 2 without kajdrive (KAJDRIVE,
  else ~/projects/kaj/drive). KAJ_BIN picks kaj."
  (:require [babashka.classpath :as cp]
            [babashka.fs :as fs]
            [clojure.string :as str]))

(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(cp/add-classpath (or (System/getenv "KAJDRIVE")
                      (let [d (str (fs/path (fs/home) "projects" "kaj" "drive"))] (when (fs/exists? (str d "/kajdrive.clj")) d))
                      (do (println "pair_e2e: no kajdrive; set KAJDRIVE to kaj's drive/") (System/exit 2))))
(require '[kajdrive :as kd])

(def tern (str (fs/absolutize (or (first *command-line-args*) (str root "/rel/tern")))))
(def fails (atom 0))
(defn check [what ok & more]
  (println (if ok "ok  " "FAIL") what (if ok "" (pr-str more)))
  (when-not ok (swap! fails inc)))

(defn -main []
  (let [d (str (fs/create-temp-dir {:prefix "tern-pair-"}))
        _ (doseq [x ["home" "run" "cfg"]] (fs/create-dirs (str d "/" x)))
        _ (spit (str d "/a.txt") "alpha 1\nalpha 2\n")
        _ (spit (str d "/b.txt") "beta 1\nbeta 2\n")
        k (kd/start! {:cmd [tern "a.txt"] :cwd d :size [80 30]
                      :env {"HOME" (str d "/home") "XDG_RUNTIME_DIR" (str d "/run")
                            "XDG_CONFIG_HOME" (str d "/cfg") "TERN_LEADER" "/dev/null" "TERM" "xterm-256color"}})]
    (try
      (let [top (:pane k)
            tab #(first (:tabs (kd/ctl-json k "status")))
            screen (fn [p] (or (kd/ctl k "read" p) ""))
            send (fn [p text] (kd/send! (assoc k :pane p) text))
            wait (fn [what f] (loop [i 0] (let [v (try (f) (catch Exception _ nil))] (cond v v (< i 300) (do (Thread/sleep 50) (recur (inc i))) :else (do (check what false :timeout) nil)))))]
        (wait "Tern starts" #(str/includes? (screen top) "alpha 1"))
        (send top ":split\r")
        (send top ":e b.txt\r")
        (wait "b.txt over a.txt" #(str/includes? (screen top) "beta 1"))
        (send top ":pair 8\r")
        (let [bottom (wait "the pair's pane" #(let [p (:pair_id (tab))] (when (pos? (or p 0)) p)))]
          (check "it asked for 8 rows" (= 8 (:pair_rows (tab))) (tab))
          (wait "the bottom pane shows a.txt and the command line" #(str/includes? (screen bottom) "a.txt"))
          (check "the top pane shows b.txt only" (and (str/includes? (screen top) "beta 1") (not (str/includes? (screen top) "alpha 1"))) (screen top))
          ;; C-j: Tern's focus moves to a.txt, so Kaj focuses the bottom pane.
          (send top "\n")
          (wait "C-j focuses the bottom pane" #(= bottom (:pair_focus (tab))))
          (send bottom "\u000b")
          (wait "C-k focuses the top pane" #(= 0 (:pair_focus (tab))))
          ;; Keys typed in a pane edit that pane's window, wherever Tern's focus was.
          (send bottom "Ix")
          (wait "insert mode from the bottom pane" #(str/includes? (str (screen top) (screen bottom)) "INSERT"))
          (send bottom "\u001b")
          (wait "normal mode again" #(not (str/includes? (str (screen top) (screen bottom)) "INSERT")))
          (send bottom ":w\r")
          (wait "keys from the bottom pane edit a.txt" #(= "xalpha 1\nalpha 2\n" (slurp (str d "/a.txt"))))
          (send top "Iy")
          (wait "insert mode from the top pane" #(str/includes? (str (screen top) (screen bottom)) "INSERT"))
          (send top "\u001b")
          (wait "normal mode again" #(not (str/includes? (str (screen top) (screen bottom)) "INSERT")))
          (send top ":w\r")
          (wait "keys from the top pane edit b.txt" #(= "ybeta 1\nbeta 2\n" (slurp (str d "/b.txt"))))
          ;; Insert is the buffer's: a box left open for typing in one pane
          ;; must not swallow the other's keys, and typing goes on where it was.
          (send top "iQ")
          (wait "insert mode from the top pane" #(str/includes? (str (screen top) (screen bottom)) "INSERT"))
          (send bottom "x:w\r")
          (wait "the bottom pane's keys are Normal mode's while the top one is left in Insert"
                #(= "alpha 1\nalpha 2\n" (slurp (str d "/a.txt"))))
          (send top "Z")
          (send top "\u001b")
          (send top ":w\r")
          (wait "back in the top pane, typing goes on in Insert at its cursor"
                #(= "QZybeta 1\nbeta 2\n" (slurp (str d "/b.txt"))))
          (kd/ctl k "pair.close" bottom)
          (wait "closing the bottom pane leaves one pane" #(= 0 (:pair_id (tab))))
          (wait "Tern draws every window in its own pane again" #(let [t (screen top)] (and (str/includes? t "beta 1") (str/includes? t "alpha 1"))))
          (send top ":qa!\r")
          (wait "Tern quits" #(empty? (:tabs (kd/ctl-json k "status"))))))
      (finally (kd/stop! k) (fs/delete-tree d)))
    (println (if (zero? @fails) "pair e2e: every check passes" (str "pair e2e: " @fails " failed")))
    (System/exit (if (zero? @fails) 0 1))))

(-main)
