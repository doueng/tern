; The file tree (tern.mod.tree) through its keys, in a real Tern:
; SPC e opens it at the left edge on the project, following the file; l
; opens a directory; RET on a file opens it beside the tree; cw renames,
; dd deletes, dd and p move, o creates; :w shows the plan and y applies it
; (n keeps the edits); a delete needs y, not RET; SPC m u undoes the save;
; h shuts a directory; .gitignore'd and dot files show only after g.; a
; tree with edits waiting refuses to shut a directory that would change them.
;   TERN_LEADER=/dev/null XDG_DATA_HOME=$(mktemp -d) rel/tern --eval '(load-file "test/tree/tree_test.clj")'
(require '[clojure.string :as str] '[tern.api :as t] '[tern.main] '[tern.default] '[tern.mod.tree :as tree])
(tern.default/init!)
(def fails (atom []))
(def n-checks (atom 0))
(defn check [what want got]
  (swap! n-checks inc)
  (when-not (= want got) (swap! fails conj [what :want want :got got])))

(def root (str "/tmp/tern-tree-test-" (System/currentTimeMillis)))
(defn f [p] (java.io.File. (str root "/" p)))
(defn mk [p s] (.mkdirs (.getParentFile (f p))) (spit (f p) s))
(.mkdirs (f ".git"))
(spit (f ".gitignore") "build/\n")
(mk "src/a.clj" "A")
(mk "src/b.clj" "B")
(mk "build/out.bin" "O")
(mk "README.md" "R")
(mk "docs/guide.md" "G")
(when (zero? (:exit (t/sh root "git" "init" "-q"))) nil)

(defn keys! [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))
(defn typed! [s] (tern.core/feed-keys s))
(defn lines [] (mapv tern.core/line-text (range (tern.core/line-count))))
(defn with-keys
  "f with the popup's read-key answering ks."
  [ks f]
  (let [q (atom (t/parse-keys ks))]
    (with-redefs [tern.core/read-key (fn [_] (let [k (first @q)] (swap! q rest) k))]
      (f))))
(defn write! [answer]
  (typed! ":w<CR>")
  (with-keys answer #(when-let [r (tern.core/take-request)] (tern.main/handle-request r))))
(defn goto! [text] (let [l (.indexOf (lines) text)] (tern.core/set-cursor! (tern.core/pos l 0)) l))

(tern.core/open! (str root "/src/a.clj"))
(keys! "SPC e")
(check "SPC e: the tree is current" "*tree*" (:name (t/buffer)))
(check "two windows" 2 (count (tern.core/windows)))
(def root-line (str (.getName (java.io.File. root)) "/"))
(check "root, then directories first, src open to follow a.clj, build/ and dot files hidden"
       [root-line "  docs/" "  src/" "    a.clj" "    b.clj" "  README.md"] (lines))
(check "cursor on the followed file" 3 (first (tern.core/line-col)))

(goto! "  docs/")
(keys! "l")
(check "l opens docs/" "    guide.md" (get (lines) 2))
(keys! "h")
(check "h shuts it" "  src/" (get (lines) 2))

(goto! "    b.clj")
(keys! "RET")
(check "RET opens b.clj beside the tree" (str root "/src/b.clj") (t/buffer-path))
(check "focus left the tree" false (= "*tree*" (:name (t/buffer))))
(keys! "C-h")
(check "C-h back into the tree" "*tree*" (:name (t/buffer)))
(keys! "C-l")
(check "C-l back to the file" (str root "/src/b.clj") (t/buffer-path))
(keys! "i C-h")
(check "C-h in insert: into the tree, back in normal there" ["*tree*" :normal] [(:name (t/buffer)) (tern.core/mode)])
(keys! "C-l")
(check "C-l: the file again, insert resumed" [(str root "/src/b.clj") :insert] [(t/buffer-path) (tern.core/mode)])
(keys! "ESC C-h")
;; In a prompt C-h still deletes, as DEL does (Vim's prompts; a terminal whose Backspace sends BS).
(check "read-line*: C-h and DEL delete" "x" (with-keys "x y z C-h DEL RET" #(t/read-line* "> ")))
(check "select: C-h deletes from the query" "beta" (with-keys "a l C-h C-h b RET" #(t/select "> " ["alpha" "beta"])))

;; Rename, delete, move, create in one save.
(goto! "    a.clj")
(typed! "wcwalpha<Esc>")
(goto! "  README.md")
(typed! "dd")
(goto! "    b.clj")
(typed! "dd")
(goto! "  docs/")
(typed! "p")
(typed! "Gonotes/todo.txt<Esc>")
(check "the edits wait" true (:dirty (t/buffer)))
(write! "n")
(check "n: nothing on disk changed" [true true true] [(.exists (f "src/a.clj")) (.exists (f "README.md")) (.exists (f "src/b.clj"))])
(check "n: the edits still wait" true (:dirty (t/buffer)))
(write! "RET ESC")
(check "RET does not apply a plan with a delete" true (.exists (f "README.md")))
(write! "y")
(check "renamed" "A" (slurp (f "src/alpha.clj")))
(check "moved" "B" (slurp (f "docs/b.clj")))
(check "created with its parent, under src/ where o indented it" [true 0] [(.exists (f "src/notes/todo.txt")) (.length (f "src/notes/todo.txt"))])
(check "deleted: in the Trash, not here" [false "R"]
       [(.exists (f "README.md")) (slurp (str (System/getenv "XDG_DATA_HOME") "/Trash/files/README.md"))])
(check "the tree drawn again, clean" false (:dirty (t/buffer)))
(check "the open buffer on b.clj follows it" true
       (boolean (some #(= (str root "/docs/b.clj") (:path %)) (tern.core/buffers))))
(check "no buffer on the old path" false
       (boolean (some #(= (str root "/src/b.clj") (:path %)) (tern.core/buffers))))

(with-keys "y RET" #(keys! "SPC m u"))
(check "SPC m u: all back" ["A" "B" "R" false false]
       [(slurp (f "src/a.clj")) (slurp (f "src/b.clj")) (slurp (f "README.md")) (.exists (f "src/notes")) (.exists (f "docs/b.clj"))])

;; Refusals touch nothing.
(goto! "    a.clj")
(typed! "ccb.clj<Esc>")
(write! "ESC")
(check "two b.clj: refused, both files kept" ["A" "B"] [(slurp (f "src/a.clj")) (slurp (f "src/b.clj"))])
(typed! "u")
(check "u undoes the line" false (:dirty (t/buffer)))

;; With edits waiting, shutting src/ would drop them: refused.
(goto! "    b.clj")
(typed! "wcwbeta<Esc>")
(goto! "  src/")
(keys! "h")
(check "h refused while src/ holds edits" true (some? (some #{"    beta.clj"} (lines))))
(goto! "  docs/")
(keys! "l")
(check "l opens docs/ with edits waiting, as an edit" ["    guide.md" true] [(get (lines) 2) (:dirty (t/buffer))])
(check "and the plan is still the one rename" [{:op :move :from "src/b.clj" :to "src/beta.clj" :dir? false}]
       (:ops (tern.tree.plan/plan (.getName (java.io.File. root)) (:entries @tree/state) (lines))))
(with-keys "y RET" #(keys! "g r"))
(check "g r drops the edits after you agree" [false false] [(:dirty (t/buffer)) (boolean (some #{"    beta.clj"} (lines)))])

;; Hidden: g. shows dot files and build/.
(keys! "g .")
(check "g. shows .gitignore and build/" [true true] [(boolean (some #{"  build/"} (lines))) (boolean (some #{"  .gitignore"} (lines)))])
(keys! "g .")
(check "g. again hides them" false (boolean (some #{"  build/"} (lines))))

;; u after a fresh drawing has nothing to undo into.
(typed! "u")
(check "u after drawing: the tree stays" false (:dirty (t/buffer)))

(keys! "SPC e")
(check "SPC e again closes it" 1 (count (tern.core/windows)))
(keys! "SPC e")
(check "SPC e opens it again" "*tree*" (:name (t/buffer)))
(tern.core/message "")
(keys! "q")
(check "q in the tree closes it, quietly" [1 false] [(count (tern.core/windows)) (= "*tree*" (:name (t/buffer)))])

(t/sh "/" "rm" "-rf" root)
(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (println (str "file tree: " @n-checks " checks pass")))
