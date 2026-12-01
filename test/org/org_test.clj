; tern.mod.org through Tern's own keymaps, on a scratch copy of
; test/org/sample.org: rel/tern --eval '(load-file "test/org/org_test.clj")'
; Writes {:pass n :fail [...]} to $TERN_ORG_OUT (default /tmp/tern-org-test.edn)
; and exits 1 on a failure. check.sh runs it.
(require '[tern.api :as t] '[tern.main] '[tern.default] '[clojure.string :as str])
(tern.default/init!)
(def out (or (System/getenv "TERN_ORG_OUT") "/tmp/tern-org-test.edn"))
(def results (atom {:pass 0 :fail []}))
(defmacro check [name expr]
  `(let [v# (try ~expr (catch Throwable e# (str "threw " (ex-message e#))))]
     (if (true? v#)
       (swap! results update :pass inc)
       (swap! results update :fail conj [~name v#]))))
(def tmp "/tmp/tern-org-test.org")
(spit tmp (slurp "test/org/sample.org"))
(tern.core/open! tmp)
(defn press [& ks]
  (doseq [k ks tok (str/split k #" ")]
    (tern.main/handle-key (tern.core/parse-key tok))))
(defn text [] (tern.core/text 0 (tern.core/buf-len)))
(defn lines [] (str/split-lines (text)))
(defn line-of [prefix] (first (keep-indexed (fn [i s] (when (str/starts-with? s prefix) i)) (lines))))
(defn cur [] (first (tern.core/line-col)))
(defn at! [prefix] (tern.core/set-cursor! (tern.core/pos (line-of prefix) 0)))
(defn cur-text [] (nth (lines) (cur)))
(defn folded [] (set (map first (tern.core/folds))))

; Tables: align as org-table-align, links counted by their description.
(at! "| Tern")
(press "SPC m b a")
(check :table-aligned (= ["| Name  | Link    |"
                          "|-------+---------|"
                          "| Tern  | [[https://example.org][example]] |"
                          "| Notes | [[file:sample.org::*Lists][lists]]   |"]
                         (subvec (lines) 3 7)))
(def aligned (text))
(check :table-align-idempotent (do (press "SPC m b a") (= aligned (text))))
(check :link-at (= "https://example.org" (tern.mod.org/link-at (nth (lines) 5) 12)))
(check :link-at-file (= "file:sample.org::*Lists" (tern.mod.org/link-at (nth (lines) 6) 12)))
; TAB moves by field in Insert mode.
(at! "| Tern")
(press "i" "TAB")
(check :table-tab (= 2 (count (re-seq #"\|" (subs (cur-text) 0 (inc (second (tern.core/line-col))))))))
(press "ESC")

; org-cycle: FOLDED, CHILDREN, SUBTREE.
(def h1 (line-of "* TODO First"))
; The file opened with its drawer folded (on-visit!, as org-startup).
(def props (line-of ":PROPERTIES:"))
(check :drawer-folded-at-open (= #{props} (folded)))
(at! "* TODO First")
(press "TAB")
(check :folded (= #{h1 props} (folded)))
(press "j")
(check :j-skips-fold (= (line-of "* Lists") (cur)))
(press "k")
(check :k-skips-fold (= h1 (cur)))
(tern.core/redraw)
(press "TAB")
(check :children (= #{(line-of "** Child one") (line-of "** Child two") props} (folded)))
(press "TAB")
; SUBTREE shows everything but the drawer, as org-cycle-hide-drawers.
(check :subtree (= #{props} (folded)))
; A cursor moved into a fold opens it when drawn, as org-reveal.
(press "TAB")
(tern.core/set-cursor! (tern.core/pos (line-of "Text under child one") 0))
(tern.core/redraw)
(check :reveal (not (contains? (folded) h1)))

; org-global-cycle: OVERVIEW, CONTENTS, SHOW ALL. From inside a subtree,
; the cursor moves to its heading and the fold stays closed.
(at! "Text under child one")
(press "S-TAB")
(tern.core/redraw)
(check :overview-from-inside (and (= h1 (cur)) (contains? (folded) h1)))
(press "S-TAB" "S-TAB")
(check :show-all-again (= #{props} (folded)))
(press "S-TAB")
(check :overview (= #{h1 (line-of "* Lists") (line-of "* DONE Last")} (folded)))
(at! "* TODO First")
(press "j" "j")
(check :overview-j (= (line-of "* DONE Last") (cur)))
(press "S-TAB")
(check :contents (= 5 (count (folded))))
(press "S-TAB")
(check :show-all (= #{props} (folded)))
(press "z M")
(check :zM (= 3 (count (folded))))
(press "z R")
(check :zR (empty? (folded)))

; Motion by heading.
(at! "* TODO First")
(press "g j")
(check :gj (= (line-of "* Lists") (cur)))
(press "g k")
(check :gk (= h1 (cur)))
(press "g l")
(check :gl (= (line-of "** Child one") (cur)))
(press "g j")
(check :gj-child (= (line-of "** Child two") (cur)))
(press "g h")
(check :gh (= h1 (cur)))

; Promote, demote, move: each undone by its inverse, byte for byte.
(def before (text))
(at! "** Child one")
(press "M-l")
(check :demote (= "*** Child one" (cur-text)))
(press "M-h")
(check :promote-back (= before (text)))
(at! "** Child two")
(press "> >")
(check :demote-subtree (= "*** Child two" (cur-text)))
(press "< <")
(check :promote-subtree-back (= before (text)))
(at! "* TODO First")
(press "M-j")
(check :move-down (< (line-of "* Lists") (line-of "* TODO First") (line-of "* DONE Last")))
(check :move-down-cursor (= "* TODO First heading :work:" (cur-text)))
(press "M-k")
(check :move-up-back (= before (text)))
(at! "- [ ] a task")
(press "M-j")
(check :item-down (= (inc (line-of "  - nested item")) (line-of "- [ ] a task")))
(press "M-k")
(check :item-up-back (= before (text)))
(at! "- [ ] a task")
(press "M-l")
(check :item-indent (= "  - [ ] a task" (cur-text)))
(press "M-h")
(check :item-outdent-back (= before (text)))

; M-h on a table row's closing bar, past its last cell, moves nothing and
; does not throw (Bombadil found it reading a cell past the end).
(at! "| Tern")
(press "$")
(let [before (text) errs (atom [])]
  (with-redefs [tern.core/error-message #(swap! errs conj %)] (press "M-h"))
  (check :metaleft-past-last-cell (and (empty? @errs) (= before (text)))))

; TODO keywords and checkboxes.
(at! "* TODO First")
(press "S-<right>")
(check :shiftright (= "* PROJ First heading :work:" (cur-text)))
(press "S-<left>")
(check :shiftleft (= before (text)))
(press "RET")
(check :dwim-done (= "* DONE First heading :work:" (cur-text)))
(press "RET")
(check :dwim-todo (= before (text)))
(at! "- [ ] a task")
(press "SPC m x")
(check :checkbox (= "- [X] a task" (cur-text)))
(press "RET")
(check :checkbox-dwim (= before (text)))
(press "u")
(check :undo (= "- [X] a task" (cur-text)))
(press "C-r")
(check :redo (= before (text)))

; Insert a heading after the subtree, in Insert mode.
(at! "** Child one")
(press "M-RET")
(doseq [c "New"] (tern.core/feed (int c)))
(press "ESC")
(check :insert-heading (= (inc (line-of "Text under child one")) (line-of "** New")))
(press "d d")
(check :insert-heading-gone (= before (text)))

; A fold stays on its heading while lines above it change.
(at! "* Lists")
(press "TAB")
(at! "# A file")
(press "d d")
(check :fold-moves (= #{(line-of "* Lists")} (folded)))
(press "u")
(press "z R")

; An Org file opens with its drawers folded.
(tern.mod.org/on-visit! {:lang :org :path tmp :handle -1})
(check :drawers-at-open (= #{props} (folded)))
(press "z R")

; Export offers make where a Makefile names the file (the CV's way).
(check :export-make (let [d "/tmp/tern-org-export"]
                      (.mkdirs (java.io.File. d))
                      (spit (str d "/Makefile") "cv.pdf: cv.org\n\tpandoc cv.org -o cv.pdf\n")
                      (= "make (the Makefile here)" (:label (first (tern.mod.org/exporters (str d "/cv.org")))))))
(check :file-unchanged-on-disk (= (slurp "test/org/sample.org") (slurp tmp)))

(spit out (pr-str @results))
(binding [*out* *err*] (println "org tests:" (:pass @results) "pass," (count (:fail @results)) "fail" (pr-str (:fail @results))))
(System/exit (if (empty? (:fail @results)) 0 1))
