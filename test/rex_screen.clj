(ns rex-screen
  "Tern in real Rex panes on a throwaway Rex server (never your own), run as
  rexdrive scenarios: steps are data, run inside Rex's Lua engine with Rex's
  own key encoder and terminal emulator, and every wait is for a state, never
  a fixed sleep. Both run at once, each in its own session:

  - wrap: SPC t w wraps line 2 between words, j moves
    by screen row, $ on a 15,000-byte line, dj stays linewise, numbers on a
    wrapped line's first row only, SPC t w again unwraps. Each
    [:expect name] waits for the exact screen and cursor in
    test/rex/golden/wrap.<name>.txt and checks it holds 30 ms.
  - tree: SPC e, rename, delete, open; Ctrl+h (BS) focuses the tree and
    Ctrl+l the file again.
  - ctrlj: Ctrl+j and
    Ctrl+k, as Rex encodes them, move focus between split windows in normal
    and insert mode, and Enter still breaks the line; each :w is awaited by
    the file's contents.

  Run: bb test/rex_screen.clj [rel/tern]. rexdrive comes from REXDRIVE, else
  ~/guix's desktop/build/rexdrive/src; exits 2 when there is none.
  REXDRIVE_UPDATE=1 rewrites the goldens."
  (:require [babashka.classpath :as cp]
            [babashka.fs :as fs]
            [clojure.string :as str]))

(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(cp/add-classpath (or (System/getenv "REXDRIVE")
                      (let [d (str (fs/path (fs/home) "guix" "desktop" "build" "rexdrive" "src"))] (when (fs/exists? d) d))
                      (do (println "rex_screen: no rexdrive; set REXDRIVE to guix's desktop/build/rexdrive/src") (System/exit 2))))
(require '[rexdrive :as rd])

(def tern (str (fs/absolutize (or (first *command-line-args*) (str root "/rel/tern")))))

(defn- env [d] {"HOME" (str d "/home") "TERN_LEADER" "/dev/null" "XDG_CONFIG_HOME" (str d "/cfg")
                "XDG_RUNTIME_DIR" (str d "/run") "TERM" "xterm-256color"})

(defn wrap [d]
  (let [doc (str/join " " (repeat 6 "the quick brown fox jumps over the lazy dog"))]
    (spit (str d "/sample.txt") (str "(ns sample)\n" doc "\nshort\n" (apply str (repeat 3000 "word ")) "\nlast line\n"))
    {:name "wrap" :cmd [tern "sample.txt"] :cwd d :size [60 16] :env (env d) :golden (str root "/test/rex/golden")
     :steps [[:raw] [:screen "(ns sample)"] [:expect "start"]
             [:type " tw"] [:expect "wrapped"]
             [:type "jj"] [:expect "jj-line-2-row-2"]
             [:type "j"] [:expect "j-line-2-row-3"]
             [:type "4G$"] [:expect "long-line-end"]
             [:type "j"] [:expect "j-to-line-5"]
             [:type "k"] [:expect "k-to-long-line"]
             [:type "ggdj"] [:expect "dj-linewise"]
             [:type "ugg tl"] [:expect "numbers"]
             [:type " tl tl tw"] [:expect "unwrapped"]]}))

(defn scroll
  "k and j typed fast over an Org file: Tern scrolls the window with DECSTBM
  and SD/SU inside synchronized output (T407), and Rex's own emulator must
  end on the same screen a full redraw draws."
  [d]
  (spit (str d "/t.org") (apply str (for [i (range 300)]
                                        (str (if (zero? (mod i 7)) (str "* Heading " i "\n") "")
                                             "  - line " i " with *bold* and ~code~ 漢字\n"))))
  {:name "scroll" :cmd [tern "t.org"] :cwd d :size [60 16] :env (env d) :golden (str root "/test/rex/golden")
   :steps [[:raw] [:screen "* Heading 0"] [:type "G"] [:visible "line 299"]
           [:type (apply str (repeat 40 "k"))] [:expect "k40"]
           [:type (apply str (repeat 25 "j"))] [:expect "j25"]]})

(defn ctrlj [d]
  (spit (str d "/a.txt") "a1\na2\n")
  (spit (str d "/b.txt") "b1\nb2\n")
  (let [a (str d "/a.txt") b (str d "/b.txt")
        cmd (fn [c] [[:type c] [:key "enter"]])
        ;; Escape then : at once reads as Alt+: (Tern has no unambiguous key
        ;; protocol), so wait for normal mode as a person would.
        esc [[:key "escape"] [:visible "NORMAL"]]]
    {:name "ctrlj" :cmd [tern "a.txt"] :cwd d :size [80 24] :env (env d)
     :steps (vec (concat
                  [[:raw] [:screen "a1"]]
                  (cmd ":split") (cmd ":e b.txt") [[:screen "b1"]]
                  ;; b.txt shows on top, a.txt below.
                  [[:key "ctrl+j"] [:type "ix"]] esc (cmd ":w")
                  [[:file a "xa1\na2\n"]]
                  [[:key "ctrl+k"] [:type "iy"]] esc (cmd ":w")
                  [[:file b "yb1\nb2\n"]]
                  [[:type "i"] [:key "ctrl+j"]] esc [[:type "iz"]] esc (cmd ":w")
                  [[:file a "zxa1\na2\n"]]
                  [[:type "i"] [:key "ctrl+k"]] esc [[:type "iw"]] esc (cmd ":w")
                  [[:file b "wyb1\nb2\n"] [:file a "zxa1\na2\n"]]
                  [[:type "iq"] [:key "enter"]] esc (cmd ":w")
                  [[:file b "q\nwyb1\nb2\n"]]))}))

(defn tree [d]
  (let [p (str d "/proj")
        esc [[:key "escape"] [:visible "NORMAL"]]
        cmd (fn [c] [[:type c] [:key "enter"]])]
    (fs/create-dirs (str p "/.git"))
    (fs/create-dirs (str p "/src"))
    (fs/create-dirs (str p "/docs"))
    (spit (str p "/src/a.clj") "(ns a)\n")
    (spit (str p "/docs/guide.md") "# Guide\n")
    (spit (str p "/README.md") "R\n")
    {:name "tree" :cmd [tern "src/a.clj"] :cwd p :size [70 14]
     :env (assoc (env d) "XDG_DATA_HOME" (str d "/data")) :golden (str root "/test/rex/golden")
     :steps (vec (concat
                  [[:raw] [:screen "(ns a)"]
                   ;; SPC e: the tree at the left edge, src/ open to show a.clj.
                   [:type " e"] [:visible "proj/"] [:expect "open"]
                   ;; cw renames; :w shows the plan; y applies it.
                   [:type "cwalpha"]] esc (cmd ":w")
                  [[:visible "Apply 1 change"] [:expect "confirm"] [:type "y"]
                   [:file (str p "/src/alpha.clj") "(ns a)\n"] [:visible "alpha.clj"]
                   ;; dd deletes: the plan asks, and the file goes to the Trash.
                   [:type "Gdd"]] (cmd ":w")
                  [[:visible "to the Trash"] [:type "y"]
                   [:file (str d "/data/Trash/files/README.md") "R\n"]
                   ;; l opens docs/, RET opens guide.md beside the tree.
                   [:type "ggj"] [:type "l"] [:visible "guide.md"] [:type "j"] [:key "enter"]
                   [:visible "# Guide"] [:expect "opened"]
                   ;; Ctrl+h (BS as Rex sends it) back into the tree, Ctrl+l to the file.
                   [:key "ctrl+h"] [:expect "ctrl-h"]
                   [:key "ctrl+l"] [:expect "ctrl-l"]
                   ;; SPC e again: the tree goes.
                   [:type " e"] [:expect "closed"]]))}))

(defn -main []
  (let [dirs (vec (repeatedly 4 #(str (fs/create-temp-dir {:prefix "tern-rex-"}))))
        _ (doseq [d dirs] (fs/create-dirs (str d "/home")) (fs/create-dirs (str d "/run")))
        srv (rd/server!)]
    (System/exit
     (try
       (let [results (rd/run-all! srv [(wrap (dirs 0)) (ctrlj (dirs 1)) (tree (dirs 2)) (scroll (dirs 3))] :parallel 4)
             golden (mapcat #(rd/golden! (str root "/test/rex/golden") %) results)
             ok (every? rd/report results)]
         (doseq [{:keys [file want got]} golden]
           (println "FAIL golden" file) (println "want:") (print want) (println "got:") (print got))
         (if (and ok (empty? golden)) 0 1))
       (finally (rd/stop! srv) (doseq [d dirs] (fs/delete-tree d)))))))

(-main)
