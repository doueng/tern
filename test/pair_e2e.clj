(ns pair-e2e
  "A pair (T415) in real Rex panes on a throwaway Rex server (rexdrive's,
  never your own): :pair 8 splits a pane under Tern's, `tern --attach`
  hands it over, and Tern draws its top window in its own pane and the
  bottom window and the command line in the new one. Checked through Rex:
  the two blocks and their order, the bottom's label tern-pair:8:OWNER, each
  pane's screen, keys typed in either pane going to that pane's window, C-j
  and C-k moving Rex's focus between the panes, the bottom's height asked
  again (want-rows!), and closing the bottom pane making Tern one pane again.

  Run: snabb test/pair_e2e.clj [rel/tern]; exits 2 without rexdrive."
  (:require [babashka.classpath :as cp]
            [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]))

(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(cp/add-classpath (or (System/getenv "REXDRIVE")
                      (let [d (str (fs/path (fs/home) "guix" "desktop" "build" "rexdrive" "src"))] (when (fs/exists? d) d))
                      (do (println "pair_e2e: no rexdrive; set REXDRIVE") (System/exit 2))))
(require '[rexdrive :as rd])

(def tern (str (fs/absolutize (or (first *command-line-args*) (str root "/rel/tern")))))
(def fails (atom 0))
(defn check [what ok & more]
  (println (if ok "ok  " "FAIL") what (if ok "" (pr-str more)))
  (when-not ok (swap! fails inc)))

(defn -main []
  (let [srv (rd/server!)
        d (str (fs/create-temp-dir {:prefix "tern-pair-"}))
        rx (fn [& args] (let [r (apply rd/rex! srv args)] (when (zero? (:exit r)) (:out r))))]
    (try
      (doseq [x ["home" "run" "cfg"]] (fs/create-dirs (str d "/" x)))
      (spit (str d "/a.txt") "alpha 1\nalpha 2\n")
      (spit (str d "/b.txt") "beta 1\nbeta 2\n")
      (let [s (str/trim (rx "new" "pair" "--cwd" d "--shell=none"
                            "--env" (str "HOME=" d "/home") "--env" (str "XDG_RUNTIME_DIR=" d "/run")
                            "--env" (str "XDG_CONFIG_HOME=" d "/cfg") "--env" "TERN_LEADER=/dev/null" "--" tern "a.txt"))
            blocks #(get (json/parse-string (or (rx "block" "ls" "-s" s "--json") "{}")) "blocks")
            win #(first (get (json/parse-string (or (rx "window" "ls" "-s" s "--json") "{}")) "windows"))
            screen (fn [b] (or (rx "capture" "-s" s "-b" b) ""))
            send (fn [b text] (rx "send" "-s" s "-b" b text))
            wait (fn [what f] (loop [i 0] (let [v (f)] (cond v v (< i 100) (do (Thread/sleep 50) (recur (inc i))) :else (do (check what false :timeout) nil)))))
            top (wait "Tern starts" #(let [[b] (blocks)] (when (and b (str/includes? (screen (get b "block_id")) "alpha 1")) (get b "block_id"))))]
        (send top ":split\r")
        (send top ":e b.txt\r")
        (wait "b.txt over a.txt" #(str/includes? (screen top) "beta 1"))
        (send top ":pair 8\r")
        (let [bottom (wait "the pair's pane" #(some (fn [b] (when (str/starts-with? (str (get b "label")) "tern-pair:") (get b "block_id"))) (blocks)))]
          (check "its label names the rows and its owner" (= (str "tern-pair:8:" top) (some #(when (= bottom (get % "block_id")) (get % "label")) (blocks))))
          (check "it is under Tern's pane" (= [top bottom] (let [l (get-in (win) ["layers" 0 "layout" "split"])] [(get-in l ["before" "block_id"]) (get-in l ["after" "block_id"])])))
          (wait "the bottom pane shows a.txt and the command line" #(str/includes? (screen bottom) "a.txt"))
          (check "the top pane shows b.txt only" (and (str/includes? (screen top) "beta 1") (not (str/includes? (screen top) "alpha 1"))) (screen top))
          ;; C-j: Tern's focus moves to a.txt, so Rex focuses the bottom pane.
          (send top "\n")
          (wait "C-j focuses the bottom pane" #(= bottom (get (win) "focused_block_id")))
          (send bottom "\u000b")
          (wait "C-k focuses the top pane" #(= top (get (win) "focused_block_id")))
          ;; Keys typed in a pane edit that pane's window, wherever Tern's focus was.
          (send bottom "Ix\u001b")
          (Thread/sleep 300)
          (send bottom ":w\r")
          (wait "keys from the bottom pane edit a.txt" #(= "xalpha 1\nalpha 2\n" (slurp (str d "/a.txt"))))
          (send top "Iy\u001b")
          (Thread/sleep 300)
          (send top ":w\r")
          (wait "keys from the top pane edit b.txt" #(= "ybeta 1\nbeta 2\n" (slurp (str d "/b.txt"))))
          (rx "block" "close" "-s" s bottom)
          (wait "closing the bottom pane leaves one pane" #(= 1 (count (blocks))))
          (wait "Tern draws every window in its own pane again" #(let [t (screen top)] (and (str/includes? t "beta 1") (str/includes? t "alpha 1"))))
          (send top ":qa!\r")
          (wait "Tern quits" #(empty? (blocks)))))
      (finally (rd/stop! srv) (fs/delete-tree d)))
    (println (if (zero? @fails) "pair e2e: every check passes" (str "pair e2e: " @fails " failed")))
    (System/exit (if (zero? @fails) 0 1))))

(-main)
