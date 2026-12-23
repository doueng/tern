(ns tern.mod.tree
  "SPC e: the project as a tree at the screen's left edge, as Doom's
  treemacs, that you edit as oil.nvim: rename by changing a line, create
  by adding one (a name ending in / is a directory, a/b/c makes the
  parents), delete by deleting one, move by cutting and pasting it under
  another directory. :w (or SPC f s) shows the operations and applies them
  when you agree; deletes go to the Trash; SPC m u undoes the last apply.
  tern.tree.plan turns the edit into operations, tern.tree.fs runs them."
  (:require [clojure.string :as str]
            [tern.api :as t :refer [defcommand]]
            [tern.tree.plan :as plan]
            [tern.tree.fs :as tfs]
            [tern.filecolor :as fc]
            [tern.lscolors :as ls]))

(def buf-name "*tree*")
(def width 30)

;; {:root "/abs" :open #{paths} :hidden? bool :entries [...] :main window
;;  :journals [journal ...]}; :entries is the tree as last drawn from disk.
(defonce state (atom {:open #{""} :hidden? false :journals []}))

(defn- root-name [] (.getName (java.io.File. (str (:root @state)))))

(defn- handle [] (some #(when (= buf-name (:name %)) (:handle %)) (tern.core/buffers)))

(defn- tree-window [] (when-let [h (handle)] (some #(when (= h (:buffer %)) (:index %)) (tern.core/windows))))

(defn- in-window
  "f run with window i current; the current window after is the one
  before, unless f closed it."
  [i f]
  (let [before (tern.core/window)]
    (tern.core/select-window! i :raw)
    (try (f)
         (finally (when (some #(= before (:index %)) (tern.core/windows))
                    (tern.core/select-window! before :raw))))))

(defn- in-tree [f] (when-let [i (tree-window)] (in-window i f)))

(defn- buffer-lines []
  (mapv tern.core/line-text (range (tern.core/line-count))))

(defn- dirty? [] (boolean (some #(when (= buf-name (:name %)) (:dirty %)) (tern.core/buffers))))

(defn- line-of-path [path] (first (keep-indexed (fn [i e] (when (= path (:path e)) i)) (:entries @state))))

(defn- goto-line! [l] (tern.core/set-cursor! (tern.core/pos l (* plan/indent-width (plan/depth (:path ((:entries @state) l)))))))

(defn- cur-line [] (first (tern.core/line-col)))

(defn- ids
  "For each line of the tree buffer (current), the index of the entry it
  is, or nil for a new line."
  []
  (let [ls (buffer-lines)]
    (plan/identify (plan/render (root-name) (:entries @state)) (mapv :dir? (:entries @state)) ls (mapv plan/parse-line ls))))

(defn- entry-here
  "The entry on the cursor's line of the tree buffer (current), or nil."
  []
  (when-let [i (get (ids) (cur-line))] ((:entries @state) i)))

(defn- utf8-len [s] (count (.getBytes ^String s "UTF-8")))

(defn paints
  "set-paints! entries for the tree of root drawn from es: each line's
  name (not its indent or the / after a directory) in the colour GNU ls
  shows it in. Lines of one text that ls colours differently (run.sh in
  two folders, one executable) carry their line number, as the text
  alone cannot tell them apart."
  [root root-name es]
  (let [tbl (ls/table)
        ps (vec (map-indexed
                 (fn [i e]
                   (let [path (if (= "" (:path e)) (str root) (str root "/" (:path e)))
                         nm (if (= "" (:path e)) root-name (plan/base-name (:path e)))
                         col (* plan/indent-width (plan/depth (:path e)))]
                     {:i i :line (plan/line-of root-name e) :col col :end (+ col (utf8-len nm))
                      :colour (fc/of-file tbl path nm)}))
                 es))
        mixed (set (for [[line g] (group-by :line ps) :when (< 1 (count (set (map :colour g))))] line))]
    (vec (for [{:keys [i line col end colour]} ps
               :let [[c bold?] colour]
               :when c]
           (cond-> [line col end c bold?] (mixed line) (conj i))))))

(defn- draw!
  "The tree buffer (current) drawn again from the disk, the cursor on
  path (else where it was); no undo back past it."
  ([] (draw! (:path (entry-here))))
  ([path]
   (let [{:keys [root open hidden?]} @state
         es (tfs/entries root open hidden?)]
     (swap! state assoc :entries es)
     (let [h (handle) l (cur-line)]
       (tern.core/set-text! h (str (str/join "\n" (plan/render (root-name) es)) "\n"))
       (tern.core/set-paints! h (paints root (root-name) es))
       (tern.core/reset-undo! h)
       (goto-line! (or (some-> path line-of-path) (min l (dec (count es)))))))))

;; Showing it.

(defn- show-tree!
  "The tree buffer in the current window, drawn."
  []
  (tern.core/scratch! buf-name "")
  (t/line-numbers! :off :local)
  (t/wrap! false :local)
  (draw! ""))

(declare reveal!)

(defn- open-tree!
  "A window at the left edge on the tree of root, the cursor on path."
  [root path]
  (when (not= root (:root @state))
    (swap! state assoc :root root :open #{""} :journals []))
  (swap! state assoc :main (tern.core/window))
  (tern.core/split-left-edge! width)
  (show-tree!)
  (when path (reveal! path)))

(defn- rel-path [p]
  (let [root (str (:root @state))]
    (when (and p (str/starts-with? p (str root "/"))) (subs p (inc (count root))))))

(defn reveal!
  "In the tree buffer (current): path's directories opened, unless edits
  are waiting, and the cursor on its line."
  [path]
  (let [anc (take-while #(not= "" %) (rest (iterate plan/parent-path path)))]
    (when (and (not (dirty?)) (not-every? (:open @state) anc))
      (swap! state update :open into anc)
      (draw!))
    (when-let [l (and (not (dirty?)) (line-of-path path))] (goto-line! l))))

(defn- follow!
  "The tree, when shown, follows the file in the current window."
  []
  (when-let [i (tree-window)]
    (when (not= i (tern.core/window))
      (when-let [p (rel-path (t/buffer-path))]
        (swap! state assoc :main (tern.core/window))
        (in-window i #(reveal! p))))))

(defcommand file-tree "SPC e: the project's file tree at the left edge, or away when it is shown (treemacs)." []
  (if-let [i (tree-window)]
    (in-window i #(t/ex! "close"))
    (let [p (t/buffer-path)
          root (t/project-root)]
      (open-tree! root (some-> p (as-> p (when (str/starts-with? p (str root "/")) (subs p (inc (count root))))))))))

(defcommand file-tree-close "Close the file tree's window." []
  (when-let [i (tree-window)] (in-window i #(t/ex! "close"))))

;; Moving about.

(defn- main-window
  "The window a file opens in: the last one beside the tree, else a new one."
  []
  (let [tw (tree-window)
        others (remove #(= tw (:index %)) (tern.core/windows))]
    (or (some #(when (= (:main @state) (:index %)) (:index %)) others)
        (:index (first others)))))

(defn- open-file! [path]
  (let [abs (str (:root @state) "/" path)]
    (if-let [w (main-window)]
      (do (tern.core/select-window! w) (tern.core/open! abs))
      ;; The tree alone: the file takes its window and the tree comes back beside it.
      (do (tern.core/open! abs)
          (let [fw (tern.core/window)]
            (tern.core/split-left-edge! width)
            (show-tree!)
            (reveal! path)
            (tern.core/select-window! fw))))
    (swap! state assoc :main (tern.core/window))))

(defn- dir-line-here?
  "Whether the cursor's line names a directory."
  []
  (:dir? (plan/parse-line (or (tern.core/line-text (cur-line)) ""))))

(defn- subtree-end
  "The line after line l's subtree in the tree buffer."
  [ls l]
  (let [ind (:indent (plan/parse-line (ls l)))]
    (or (first (filter #(let [p (plan/parse-line (ls %))] (and p (<= (:indent p) ind))) (range (inc l) (count ls))))
        (count ls))))

(defn- same-plan? [entries lines entries' lines']
  (let [a (plan/plan (root-name) entries lines)
        b (plan/plan (root-name) entries' lines')]
    (and (empty? (:errors a)) (= (set (:ops a)) (set (:ops b))))))

(defn- set-open!
  "Directory e open (or shut): drawn again when nothing waits; with edits
  waiting, its lines go in (or out) as an edit, only when that changes
  nothing a save would do."
  [e open?]
  (let [path (:path e)]
    (if-not (dirty?)
      (do (swap! state update :open (if open? conj disj) path) (draw! path))
      (let [es (:entries @state)
            ls (buffer-lines)
            l (cur-line)
            i (line-of-path path)
            in? (fn [x] (and (not= path (:path x)) (plan/under? (:path x) path)))
            fresh (filterv in? (tfs/entries (:root @state) (conj (:open @state) path) (:hidden? @state)))
            ind (:indent (plan/parse-line (ls l)))
            es' (vec (concat (subvec es 0 (inc i))
                             (if open? fresh [])
                             (remove in? (subvec es (inc i)))))
            new (mapv #(str (apply str (repeat (+ ind plan/indent-width
                                                  (* plan/indent-width (- (plan/depth (:path %)) (plan/depth path) 1)))
                                               \space))
                            (plan/base-name (:path %)) (when (:dir? %) "/"))
                      fresh)
            end (subtree-end ls l)
            ls' (vec (concat (subvec ls 0 (inc l)) (if open? new []) (subvec ls (if open? (inc l) end))))]
        (if-not (same-plan? es ls es' ls')
          (t/message "edits are waiting under" (str path "/:") "save (:w) or undo them first")
          (do (swap! state assoc :entries es')
              (swap! state update :open (if open? conj disj) path)
              (if open?
                (when (seq new)
                  (tern.core/insert! (tern.core/pos (inc l) 0) (str (str/join "\n" new) "\n")))
                (let [a (tern.core/pos (inc l) 0)
                      z (if (< end (count ls)) (tern.core/pos end 0) (tern.core/buf-len))]
                  (tern.core/delete! a (- z a))))
              (tern.core/commit!)
              (tern.core/set-cursor! (tern.core/pos l ind))))))))

(defn- here-or-message []
  (or (entry-here) (do (t/message "not on disk yet: save (:w) first") nil)))

(defcommand file-tree-toggle "In the file tree: open or shut the directory here; open the file here." []
  (when-let [e (here-or-message)]
    (cond (not (:dir? e)) (open-file! (:path e))
          (= "" (:path e)) nil
          :else (set-open! e (not ((:open @state) (:path e)))))))

(defcommand file-tree-expand "In the file tree, l: open the directory here (or go into it); open the file here." []
  (when-let [e (here-or-message)]
    (cond (not (:dir? e)) (open-file! (:path e))
          ((:open @state) (:path e)) (t/keys! "j")
          :else (set-open! e true))))

(defcommand file-tree-collapse "In the file tree, h: shut the directory here, or go to its parent." []
  (let [e (entry-here)]
    (if (and e (:dir? e) (not= "" (:path e)) ((:open @state) (:path e)))
      (set-open! e false)
      (let [ls (buffer-lines)
            l (cur-line)
            ind (:indent (plan/parse-line (or (get ls l) "")) 0)]
        (when-let [p (last (filter #(let [x (plan/parse-line (ls %))] (and x (< (:indent x) ind))) (range l)))]
          (tern.core/set-cursor! (tern.core/pos p (:indent (plan/parse-line (ls p))))))))))

(defcommand file-tree-refresh "In the file tree: draw it again from the disk (edits waiting go, after you agree)." []
  (when (or (not (dirty?)) (t/yes? "Drop the tree's edits?"))
    (draw!)))

(defcommand file-tree-hidden "In the file tree: show dot files and what .gitignore ignores, or not." []
  (if (dirty?)
    (t/message "save (:w) or undo the edits first")
    (do (swap! state update :hidden? not)
        (draw!)
        (t/message (if (:hidden? @state) "hidden files shown" "hidden files hidden")))))

;; Saving: the plan, its confirmation, the disk.

(defn- confirm
  "Shows the plan's ops and waits: true to apply. With a delete only y
  applies; RET does too when nothing is deleted."
  [ops]
  (let [root (:root @state)
        dels (filter #(= :delete (:op %)) ops)
        line (fn [op]
               (str (plan/op-line op)
                    (when (and (= :delete (:op op)) (:dir? op))
                      (let [n (tfs/count-inside (java.io.File. (str root "/" (:path op))))]
                        (when (pos? n) (str "  (and " n " inside)"))))))
        lines (vec (concat (map line (sort-by :path dels))
                           (map line (filter #(= :move (:op %)) ops))
                           (map line (filter #(= :create (:op %)) ops))))
        title (str "Apply " (count ops) (if (= 1 (count ops)) " change" " changes")
                   (when (seq dels) (str ", " (count dels) " to the Trash"))
                   "?  y yes" (when (empty? dels) " (RET)") "  n no")
        y (tern.core/parse-key "y")
        ret (tern.core/parse-key "RET")
        no #{(tern.core/parse-key "n") (tern.core/parse-key "q") (tern.core/parse-key "ESC") (tern.core/parse-key "C-g")}]
    (tern.core/popup! title lines nil false)
    (tern.core/redraw)
    (loop []
      (let [k (tern.core/read-key -1)]
        (cond (= k y) (do (tern.core/popup! nil [] nil false) true)
              (and (= k ret) (empty? dels)) (do (tern.core/popup! nil [] nil false) true)
              (no k) (do (tern.core/popup! nil [] nil false) false)
              :else (recur))))))

(defn- refuse! [title msgs]
  (tern.core/popup! title (vec msgs) nil false)
  (tern.core/redraw)
  (tern.core/read-key -1)
  (tern.core/popup! nil [] nil false))

(defn- touched
  "The open buffers with a file the ops move or delete: [buffer new-path-or-nil]."
  [ops]
  (let [root (str (:root @state))]
    (for [b (tern.core/buffers)
          :let [p (rel-path (:path b))]
          :when p
          op ops
          :let [from (or (:from op) (when (= :delete (:op op)) (:path op)))]
          :when (and from (plan/under? p from))]
      [b (when (:to op) (str root "/" (:to op) (subs p (count from))))])))

(defn- follow-buffers!
  "Buffers on moved files show them at their new paths; on deleted ones close."
  [moved]
  (doseq [[b new] moved]
    (let [wins (filter #(= (:handle b) (:buffer %)) (tern.core/windows))]
      (if (and new (seq wins))
        (doseq [w wins] (in-window (:index w) #(tern.core/open! new)))
        (when new (in-tree #(do (tern.core/open! new) (tern.core/show-buffer! (handle))))))
      (tern.core/kill-buffer! (:handle b)))))

(defn save!
  "The tree buffer's edits: planned, checked against the disk, confirmed,
  applied."
  []
  (let [{:keys [root entries]} @state
        {:keys [ops errors]} (plan/plan (root-name) entries (buffer-lines))]
    (cond
      (seq errors) (refuse! "Cannot save the tree:" (map #(str "line " (:line %) ": " (:msg %)) errors))
      (empty? ops) (do (draw!) (t/message "no changes"))
      :else
      (let [moved (touched ops)
            unsaved (filter (comp :dirty first) moved)
            disk (tfs/check root ops)]
        (cond
          (seq unsaved) (refuse! "Save these files first:" (map (comp :name first) unsaved))
          (seq disk) (refuse! "Cannot save the tree:" (map :msg disk))
          (confirm ops)
          (let [{:keys [journal error]} (tfs/apply! root ops (tfs/trash-dir))]
            (if error
              (refuse! "Nothing changed:" [error])
              (let [path (:path (entry-here))]
                (swap! state update :journals #(vec (take-last 20 (conj % journal))))
                (swap! state update :open (fn [o] (into #{} (map (fn [p] (or (some (fn [{:keys [op from to]}]
                                                                                    (when (and (= :move op) (plan/under? p from)) (str to (subs p (count from)))))
                                                                                  ops)
                                                                            p))
                                                                 o))))
                (let [here (tern.core/window)]
                  (follow-buffers! moved)
                  (tern.core/select-window! here))
                (draw! path)
                (t/message (str "tree: " (count ops) " applied; SPC m u undoes them")))))
          :else (t/message "not saved: the edits wait"))))))

(defcommand file-tree-undo "In the file tree, SPC m u: undo the last save's changes to the disk (from the Trash too)." []
  (if-let [j (peek (:journals @state))]
    (when (t/yes? (str "Undo the tree's last save (" (count j) " steps)?"))
      (let [{:keys [skipped]} (tfs/undo! j)]
        (swap! state update :journals pop)
        (when (handle) (in-tree #(draw!)))
        (if (seq skipped)
          (t/message (str "undone, but: " (str/join "; " skipped)))
          (t/message "tree: last save undone"))))
    (t/message "no tree save to undo")))

(defn init! []
  (t/bind! [:normal :visual] "SPC e" "file-tree" "File tree")
  (t/on-write! buf-name save!)
  (doseq [[ks cmd] [["RET" "file-tree-toggle"] ["TAB" "file-tree-toggle"] ["l" "file-tree-expand"]
                    ["h" "file-tree-collapse"] ["q" "file-tree-close"] ["g r" "file-tree-refresh"]
                    ["g ." "file-tree-hidden"] ["SPC m u" "file-tree-undo"] ["SPC m r" "file-tree-refresh"]
                    ["SPC m h" "file-tree-hidden"]]]
    (t/bind! {:buffer buf-name :mode :normal} ks cmd))
  (t/add-hook! :buffer-visited ::follow (fn [_] (t/post! follow!))))

(t/module! :tree "SPC e: the project's file tree at the left edge (treemacs), edited as oil.nvim: :w applies renames, moves, creates and deletes (to the Trash) after you agree." init!)
