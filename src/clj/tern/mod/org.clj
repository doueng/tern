(ns tern.mod.org
  "Org buffers (T262): what the person uses of Org mode, on Doom's and
  evil-org's keys. The parser, its edits and folds are Zig
  (src/syntax/org.zig, tern.core/org-line, org-edit, fold!); this module
  reads lines, asks for one part changed, and writes the line back, so
  every byte an edit does not name is kept. docs/decisions.html, 43-58."
  (:require [clojure.string :as str]
            [tern.api :as t :refer [defcommand]]))

;; Lines of the current buffer.

(defn- cur-line [] (first (tern.core/line-col)))
(defn- cur-col [] (second (tern.core/line-col)))
(defn- line [l] (tern.core/line-text l))
(defn- nlines [] (tern.core/line-count))
(defn- parse [l] (some-> (line l) tern.core/org-line))
(def ^:private eol 1000000000)

(defn- goto! [l col] (tern.core/set-cursor! (tern.core/pos l col)))

(defn- replace-lines!
  "Lines a..b (inclusive) become new-lines, one undo step."
  [a b new-lines]
  (let [from (tern.core/pos a 0)
        to (tern.core/pos b eol)]
    (tern.core/delete! from (- to from))
    (tern.core/insert! from (str/join "\n" new-lines))
    (tern.core/commit!)))

(defn- set-line! [l s]
  (when (not= s (line l)) (replace-lines! l l [s])))

(defn- edit-line!
  "Line l with one part changed (tern.core/org-edit); the cursor keeps
  its place in the text after the change."
  [l op arg]
  (let [old (line l)
        new (tern.core/org-edit old op arg)
        col (cur-col)]
    (set-line! l new)
    (when (= l (cur-line)) (goto! l (max 0 (+ col (- (count new) (count old))))))))

;; The outline.

(defn- headings [] (tern.core/org-headings))

(defn- heading-at
  "The heading at or above line l: [line level], or nil."
  [l]
  (last (take-while #(<= (first %) l) (headings))))

(defn- subtree-end
  "The last line of the subtree of the heading [h lv]: before the next
  heading of level lv or less, else the buffer's last line."
  [[h lv] hs]
  (if-let [[n] (first (filter (fn [[l v]] (and (> l h) (<= v lv))) hs))]
    (dec n)
    (dec (nlines))))

(defn- children [[h lv :as hd] hs]
  (let [e (subtree-end hd hs)
        inner (filter (fn [[l _]] (and (> l h) (<= l e))) hs)
        lv' (when (seq inner) (apply min (map second inner)))]
    (filter #(= lv' (second %)) inner)))

(defn- folded? [l] (some #(= l (first %)) (tern.core/folds)))

(defn- show-cursor!
  "After folding: a cursor on a hidden line goes to the line of the
  outermost fold hiding it, as org moves point out of what it folds
  (else drawing would reveal it again)."
  []
  (let [l (cur-line)]
    (when-let [h (first (sort (keep (fn [[f kind]] (when-let [[a z] (tern.core/fold-range f kind)] (when (<= a l z) f)))
                                    (tern.core/folds))))]
      (goto! h 0))))

;; Folding: org-cycle and org-global-cycle (TAB, S-TAB), and evil's z keys.

(defn hide-drawers!
  "Folds the drawers (:PROPERTIES: ... :END:) in lines a..z, as
  org-cycle-hide-drawers does on opening a file and after cycling."
  ([] (hide-drawers! 0 (dec (nlines))))
  ([a z]
   (doseq [l (range a (inc z))
           :let [s (line l)]
           :when (and s (str/includes? s ":") (= :drawer_begin (:kind (tern.core/org-line s))))]
     (tern.core/fold! l "block"))))

(defonce ^:private cycle-state (atom nil))

(defn- remember! [k state] (reset! cycle-state {:k k :state state :edits (tern.core/edits)}))
(defn- recalled [k] (let [{k' :k :keys [state edits]} @cycle-state] (when (and (= k k') (= edits (tern.core/edits))) state)))

(defn cycle-heading!
  "FOLDED, then CHILDREN, then SUBTREE, as org-cycle."
  [[h _ :as hd]]
  (let [hs (headings)
        e (subtree-end hd hs)
        k [(:path (t/buffer)) h]]
    (cond
      (not (tern.core/fold-range h "subtree")) (t/message "EMPTY ENTRY")
      (folded? h)
      (let [cs (children hd hs)]
        (tern.core/unfold! h)
        (doseq [[c] cs] (tern.core/fold! c "subtree"))
        (hide-drawers! h e)
        (show-cursor!)
        (if (seq cs)
          (do (remember! k :children) (t/message "CHILDREN"))
          (do (remember! k :subtree) (t/message "SUBTREE (NO CHILDREN)"))))
      (= :children (recalled k))
      (do (doseq [l (range h (inc e))] (tern.core/unfold! l))
          (hide-drawers! h e)
          (remember! k :subtree)
          (t/message "SUBTREE"))
      :else (do (tern.core/fold! h "subtree") (remember! k :folded) (t/message "FOLDED")))))

(defn- block-line? [p] (#{:block_begin :drawer_begin} (:kind p)))

(defn- table-line? [p] (#{:table :rule} (:kind p)))

(declare table-next! table-prev!)

(defcommand org-cycle "TAB: fold or unfold the heading, block or drawer here; in a table, the next field." []
  (let [l (cur-line)
        p (parse l)]
    (cond
      (= :heading (:kind p)) (cycle-heading! [l (:level p)])
      (block-line? p) (when-not (tern.core/unfold! l) (tern.core/fold! l "block"))
      (table-line? p) (table-next!)
      :else (tern.core/feed (tern.core/parse-key "TAB")))))

(defn- min-level [hs] (when (seq hs) (apply min (map second hs))))

(defn overview! []
  (let [hs (headings) top (min-level hs)]
    (tern.core/unfold-all!)
    (doseq [[l v] hs :when (= v top)] (tern.core/fold! l "subtree"))
    (show-cursor!)))

(defn contents! []
  (tern.core/unfold-all!)
  (doseq [[l] (headings)] (tern.core/fold! l "body"))
  (show-cursor!))

(defcommand org-global-cycle "S-TAB: OVERVIEW, CONTENTS, SHOW ALL, as org-global-cycle; in a table, the previous field." []
  (if (table-line? (parse (cur-line)))
    (table-prev!)
    (let [k [(:path (t/buffer)) :global]
          st (recalled k)]
      (cond
        (= st :overview) (do (contents!) (remember! k :contents) (t/message "CONTENTS"))
        (= st :contents) (do (tern.core/unfold-all!) (hide-drawers!) (remember! k :all) (t/message "SHOW ALL"))
        :else (do (overview!) (remember! k :overview) (t/message "OVERVIEW"))))))

(defn- fold-target
  "The line and kind a z key acts on: the block or drawer here, else the
  heading at or above the cursor."
  []
  (let [l (cur-line) p (parse l)]
    (cond (block-line? p) [l "block"]
          :else (when-let [[h] (heading-at l)] [h "subtree"]))))

(defcommand org-fold-close "zc: close the fold here." []
  (when-let [[l k] (fold-target)] (tern.core/fold! l k) (goto! l 0)))
(defcommand org-fold-open "zo: open the fold here." []
  (when-let [[l] (fold-target)] (tern.core/unfold! l)))
(defcommand org-fold-toggle "za: open or close the fold here." []
  (when-let [[l k] (fold-target)]
    (when-not (tern.core/unfold! l) (tern.core/fold! l k) (goto! l 0))))
(defcommand org-fold-open-all "zR: open every fold." [] (tern.core/unfold-all!))
(defcommand org-fold-close-all "zM: show only the top headings." [] (overview!))

;; Motion by heading (evil-org's gj gk gh gl, and ]h [h).

(defn- jump-heading! [l] (when l (goto! l 0)))

(defcommand org-forward-heading-same-level "gj: the next heading at this level." []
  (let [hs (headings)]
    (when-let [[h lv :as hd] (heading-at (cur-line))]
      (let [e (subtree-end hd hs)]
        (jump-heading! (ffirst (filter (fn [[l v]] (and (> l e) (= v lv))) (take-while (fn [[l v]] (or (<= l e) (>= v lv))) hs))))))))

(defcommand org-backward-heading-same-level "gk: the previous heading at this level." []
  (let [hs (headings)
        l (cur-line)]
    (when-let [[h lv] (heading-at l)]
      (if (< h l)
        (jump-heading! h)
        (jump-heading! (ffirst (filter #(= lv (second %)) (take-while #(>= (second %) lv) (reverse (filter #(< (first %) h) hs))))))))))

(defcommand org-up-heading "gh: the parent heading." []
  (when-let [[h lv] (heading-at (cur-line))]
    (jump-heading! (ffirst (filter #(< (second %) lv) (reverse (filter #(< (first %) h) (headings))))))))

(defcommand org-down-heading "gl: the first child heading." []
  (let [hs (headings)]
    (when-let [hd (heading-at (cur-line))]
      (jump-heading! (ffirst (children hd hs))))))

(defcommand org-next-visible-heading "]h: the next heading." []
  (let [l (cur-line)] (jump-heading! (ffirst (filter #(> (first %) l) (headings))))))

(defcommand org-previous-visible-heading "[h: the previous heading." []
  (let [l (cur-line)] (jump-heading! (ffirst (filter #(< (first %) l) (reverse (headings)))))))

;; Structure: promote, demote, move (org-metaleft/right/up/down).

(defn- set-levels!
  "Each heading in lines a..b changes level by d (never below 1)."
  [a b d]
  (let [ls (mapv line (range a (inc b)))
        new (mapv (fn [s] (let [p (tern.core/org-line s)]
                            (if (= :heading (:kind p)) (tern.core/org-edit s "level" (max 1 (+ d (:level p)))) s)))
                  ls)]
    (when (not= ls new)
      (let [col (cur-col) l (cur-line) old (line l)]
        (replace-lines! a b new)
        (goto! l (max 0 (+ col (- (count (line l)) (count old)))))))))

(defn- item-end
  "The last line of the item at l with its children: lines indented
  deeper, or blank, below it."
  [l]
  (let [ind (count (:lead (parse l)))
        n (nlines)]
    (loop [k (inc l) last-text l]
      (if (>= k n)
        last-text
        (let [s (line k)]
          (cond (str/blank? s) (recur (inc k) last-text)
                (> (count (re-find #"^[ \t]*" s)) ind) (recur (inc k) k)
                :else last-text))))))

(defn- indent-item! [l d]
  (let [e (item-end l)
        ls (mapv line (range l (inc e)))
        new (mapv (fn [s] (cond (str/blank? s) s
                                (pos? d) (str "  " s)
                                :else (str/replace-first s #"^ {1,2}" "")))
                  ls)]
    (when (and (neg? d) (not (re-find #"^ " (first ls)))) (throw (ex-info "Cannot outdent beyond margin" {})))
    (let [col (cur-col)]
      (replace-lines! l e new)
      (goto! l (max 0 (+ col (if (pos? d) 2 -2)))))))

(defn- table-row-cells [s]
  (let [t (str/trim s)]
    (when (str/starts-with? t "|")
      (mapv str/trim (str/split (subs t 1 (cond-> (count t) (str/ends-with? t "|") dec)) #"\|" -1)))))

(declare table-bounds align-table! table-col goto-cell!)

(defn- move-column! [d]
  (let [[a b] (table-bounds (cur-line))
        c (table-col)
        rows (mapv line (range a (inc b)))
        lead (re-find #"^[ \t]*" (first rows))
        c' (+ c d)
        n (apply max (map #(count (table-row-cells %)) rows))]
    (when (and (< c n) (<= 0 c') (< c' n))
      (let [swap (fn [v] (let [v (into v (repeat (- n (count v)) ""))] (assoc v c (v c') c' (v c))))
            new (mapv (fn [s] (if (re-find #"^[ \t]*\|-" s) s (str lead "| " (str/join " | " (swap (table-row-cells s))) " |"))) rows)]
        (replace-lines! a b (tern.core/org-align-table new))
        (goto-cell! (cur-line) c')))))

(defcommand org-metaleft "M-h: promote the heading, outdent the item, or move the table column left." []
  (let [l (cur-line) p (parse l)]
    (case (:kind p)
      :heading (set-levels! l l -1)
      :item (indent-item! l -1)
      (:table :rule) (move-column! -1)
      (t/message "org-metaleft: not on a heading, item or table"))))

(defcommand org-metaright "M-l: demote the heading, indent the item, or move the table column right." []
  (let [l (cur-line) p (parse l)]
    (case (:kind p)
      :heading (set-levels! l l 1)
      :item (indent-item! l 1)
      (:table :rule) (move-column! 1)
      (t/message "org-metaright: not on a heading, item or table"))))

(defcommand org-promote-subtree "M-H, <<: promote the heading and its subtree." []
  (when-let [hd (heading-at (cur-line))] (set-levels! (first hd) (subtree-end hd (headings)) -1)))

(defcommand org-demote-subtree "M-L, >>: demote the heading and its subtree." []
  (when-let [hd (heading-at (cur-line))] (set-levels! (first hd) (subtree-end hd (headings)) 1)))

(defn- swap-blocks!
  "Lines a..m and m+1..z trade places; the cursor goes with the line it
  was on, which is in the block starting at a."
  [a m z up?]
  (let [x (mapv line (range a (inc m)))
        y (mapv line (range (inc m) (inc z)))
        off (- (cur-line) (if up? (inc m) a))
        col (cur-col)]
    (replace-lines! a z (into y x))
    (goto! (if up? (+ a off) (+ a (count y) off)) col)))

(defn- move-subtree! [down?]
  (let [hs (headings) l (cur-line)]
    (when-let [[h lv :as hd] (heading-at l)]
      (let [e (subtree-end hd hs)]
        (if down?
          (let [[n v :as nx] (first (filter #(> (first %) e) hs))]
            (if (and nx (= v lv)) (swap-blocks! h e (subtree-end nx hs) false) (t/message "Cannot move past superior level or buffer limit")))
          (let [[p v :as pv] (last (filter #(and (< (first %) h) (<= (second %) lv)) hs))]
            (if (and pv (= v lv)) (swap-blocks! p (dec h) e true) (t/message "Cannot move past superior level or buffer limit"))))))))

(defn- move-item! [down?]
  (let [l (cur-line) e (item-end l) ind (:lead (parse l))
        sib? (fn [k] (when (< -1 k (nlines)) (let [q (parse k)] (and (= :item (:kind q)) (= ind (:lead q))))))]
    (if down?
      (if (sib? (inc e)) (swap-blocks! l e (item-end (inc e)) false) (t/message "Cannot move this item further down"))
      (if-let [p (first (filter #(and (sib? %) (= (item-end %) (dec l))) (range (dec l) -1 -1)))]
        (swap-blocks! p (dec l) e true)
        (t/message "Cannot move this item further up")))))

(defn- move-row! [down?]
  (let [l (cur-line) [a b] (table-bounds l)]
    (if down?
      (when (< l b) (swap-blocks! l l (inc l) false))
      (when (> l a) (swap-blocks! (dec l) (dec l) l true)))))

(defcommand org-metadown "M-j: move the subtree, item or table row down." []
  (case (:kind (parse (cur-line))) :item (move-item! true) (:table :rule) (move-row! true) (move-subtree! true)))

(defcommand org-metaup "M-k: move the subtree, item or table row up." []
  (case (:kind (parse (cur-line))) :item (move-item! false) (:table :rule) (move-row! false) (move-subtree! false)))

(defn- insert-at! [l s]
  (let [at (if (< l (nlines)) (tern.core/pos l 0) (tern.core/buf-len))
        txt (if (< l (nlines)) (str s "\n") (str (when (pos? at) "\n") s))]
    (tern.core/insert! at txt)
    (tern.core/commit!)))

(defn- insert-item! [below?]
  (let [l (cur-line) p (parse l)]
    (case (:kind p)
      :heading (let [hd (heading-at l)
                     at (if below? (inc (subtree-end hd (headings))) l)
                     s (str (apply str (repeat (:level p) "*")) " ")]
                 (insert-at! at s) (goto! at (count s)) (t/keys! "A"))
      :item (let [bullet (let [m (:mark p)] (if-let [[_ n d] (re-find #"^(\d+)([.)])$" m)] (str (+ (parse-long n) (if below? 1 0)) d) m))
                  s (str (:lead p) bullet " " (when (seq (:todo p)) "[ ] "))
                  at (if below? (inc (item-end l)) l)]
              (insert-at! at s) (goto! at (count s)) (t/keys! "A"))
      (let [[h] (heading-at l)
            lv (if h (:level (parse h)) 1)
            at (if below? (inc l) l)
            s (str (apply str (repeat lv "*")) " ")]
        (insert-at! at s) (goto! at (count s)) (t/keys! "A")))))

(defcommand org-insert-item-below "M-RET, C-RET: a new heading after this subtree, or item after this one." [] (insert-item! true))
(defcommand org-insert-item-above "C-S-RET: a new heading or item above this one." [] (insert-item! false))

(defcommand org-toggle-heading "SPC m h: make the line a heading, or a heading plain text." []
  (let [l (cur-line) p (parse l) s (line l)]
    (if (= :heading (:kind p))
      (set-line! l (subs s (count (re-find #"^\*+ *" s))))
      (let [[_ lv] (heading-at l)] (set-line! l (str (apply str (repeat (or lv 1) "*")) " " (str/triml s)))))))

;; TODO keywords and checkboxes.

(def keywords ["TODO" "PROJ" "LOOP" "STRT" "WAIT" "HOLD" "IDEA" "DONE" "KILL" "[ ]" "[-]" "[?]" "[X]" "OKAY" "YES" "NO"])

(defn- heading-line [] (first (heading-at (cur-line))))

(defn- shift-todo! [back?]
  (when-let [h (heading-line)]
    (edit-line! h "todo" (tern.core/org-next-todo (:todo (parse h)) back?))))

(defcommand org-shiftright "S-<right>: the next TODO keyword." [] (shift-todo! false))
(defcommand org-shiftleft "S-<left>: the previous TODO keyword." [] (shift-todo! true))

(defcommand org-todo "SPC m t: choose the heading's TODO keyword." []
  (when-let [h (heading-line)]
    (when-let [kw (t/select "TODO keyword: " (conj keywords "(none)"))]
      (edit-line! h "todo" (if (= kw "(none)") "" kw)))))

(defn- done? [kw] (contains? #{"DONE" "KILL" "[X]" "OKAY" "YES" "NO"} kw))

(defcommand org-toggle-checkbox "SPC m x: tick or untick the checkbox; add one to an item without." []
  (let [l (cur-line) p (parse l)]
    (when (= :item (:kind p))
      (edit-line! l "todo" (if (#{"[X]" "[x]"} (:todo p)) "[ ]" "[X]")))))

;; Tags, planning, properties.

(defcommand org-set-tags "SPC m q: set the heading's tags (a:b or :a:b:)." []
  (when-let [h (heading-line)]
    (when-let [s (t/read-line* "Tags: " (:tags (parse h)))]
      (let [ts (remove str/blank? (str/split s #"[:\s]+"))]
        (edit-line! h "tags" (if (seq ts) (str ":" (str/join ":" ts) ":") ""))))))

(def ^:private days ["Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"])

(defn- today []
  (let [d (java.time.LocalDate/now)]
    (str d " " (days (dec (.getValue (.getDayOfWeek d)))))))

(defn- read-date [prompt]
  (when-let [s (t/read-line* prompt (today))]
    (let [s (str/trim s)]
      (if-let [[_ ymd] (re-find #"^(\d{4}-\d{2}-\d{2})" s)]
        (let [d (java.time.LocalDate/parse ymd)]
          (str ymd " " (days (dec (.getValue (.getDayOfWeek d)))) (subs s (count ymd) (count (str/replace s #"^\d{4}-\d{2}-\d{2}( \w{3})?" (str ymd))))))
        (throw (ex-info (str "not a date: " s) {}))))))

(defn- plan! [word]
  (when-let [h (heading-line)]
    (when-let [d (read-date (str word " "))]
      (let [stamp (str word ": <" d ">")
            nx (inc h)
            p (when (< nx (nlines)) (parse nx))]
        (if (= :planning (:kind p))
          (let [s (line nx)
                re (re-pattern (str word ": <[^>]*>"))]
            (set-line! nx (if (re-find re s) (str/replace s re stamp) (str (str/trimr s) " " stamp))))
          (insert-at! nx stamp))))))

(defcommand org-schedule "SPC m d s: schedule the heading." [] (plan! "SCHEDULED"))
(defcommand org-deadline "SPC m d d: give the heading a deadline." [] (plan! "DEADLINE"))
(defcommand org-time-stamp "SPC m d t: insert a timestamp." []
  (when-let [d (read-date "Date: ")]
    (tern.core/insert! (tern.core/cursor) (str "<" d ">"))
    (tern.core/commit!)))

(defcommand org-set-property "SPC m o: set a property in the heading's drawer (KEY value)." []
  (when-let [h (heading-line)]
    (when-let [s (t/read-line* "Property (KEY value): ")]
      (let [[k v] (str/split (str/trim s) #"\s+" 2)
            k (str/upper-case (str/replace (or k "") #":" ""))
            entry (format "%-10s %s" (str ":" k ":") (or v ""))
            after (if (= :planning (:kind (parse (inc h)))) (+ h 2) (inc h))
            drawer? (and (< after (nlines)) (= ":PROPERTIES:" (str/trim (line after))))]
        (when (seq k)
          (if drawer?
            (let [end (first (filter #(= :drawer_end (:kind (parse %))) (range (inc after) (nlines))))
                  existing (first (filter #(str/starts-with? (str/trim (line %)) (str ":" k ":")) (range (inc after) (or end after))))]
              (cond existing (set-line! existing entry)
                    end (insert-at! end entry)))
            (do (insert-at! after ":END:") (insert-at! after entry) (insert-at! after ":PROPERTIES:"))))))))

;; Tables: TAB and S-TAB move by field and align, RET goes down a row.

(defn- table-bounds [l]
  (let [in? #(and (< -1 % (nlines)) (table-line? (parse %)))]
    [(loop [a l] (if (in? (dec a)) (recur (dec a)) a))
     (loop [b l] (if (in? (inc b)) (recur (inc b)) b))]))

(defn- bar-positions [s] (keep-indexed (fn [i c] (when (= c \|) i)) s))

(defn- table-col
  "The field the cursor is in: 0 for the first."
  []
  (let [s (line (cur-line)) c (cur-col)]
    (max 0 (dec (count (filter #(<= % c) (bar-positions (subs s 0 (min (count s) (inc c))))))))))

(defn- goto-cell! [l c]
  (let [s (line l) bars (vec (bar-positions s))]
    (when (< c (dec (count bars)))
      (goto! l (min (+ 2 (bars c)) (max 0 (dec (count s))))))))

(defn align-table!
  "Aligns the table at line l; one undo step, nothing when aligned."
  [l]
  (let [[a b] (table-bounds l)
        rows (mapv line (range a (inc b)))
        new (tern.core/org-align-table rows)]
    (when (not= rows new) (replace-lines! a b new))))

(defn- ncols [l] (dec (count (bar-positions (line l)))))

(defn- new-row! [l]
  (let [s (line l)
        row (str/replace s #"[^|]" " ")]
    (insert-at! (inc l) row)))

(defn table-next! []
  (let [l (cur-line) c (table-col)]
    (align-table! l)
    (let [[_ b] (table-bounds l)]
      (cond (< (inc c) (ncols l)) (goto-cell! l (inc c))
            :else (let [nx (first (filter #(= :table (:kind (parse %))) (range (inc l) (inc b))))]
                    (if nx
                      (goto-cell! nx 0)
                      (do (new-row! l) (align-table! l) (goto-cell! (inc l) 0))))))))

(defn table-prev! []
  (let [l (cur-line) c (table-col)]
    (align-table! l)
    (let [[a _] (table-bounds l)]
      (if (pos? c)
        (goto-cell! l (dec c))
        (when-let [p (first (filter #(= :table (:kind (parse %))) (range (dec l) (dec a) -1)))]
          (goto-cell! p (dec (ncols p))))))))

(defcommand org-table-next-row "RET in a table (Insert): the same field in the next row, adding one at the end." []
  (let [l (cur-line) c (table-col)]
    (align-table! l)
    (let [[_ b] (table-bounds l)]
      (when (= l b) (new-row! l) (align-table! l))
      (goto-cell! (inc l) c))))

(defcommand org-table-align "SPC m b a: align the table." [] (align-table! (cur-line)))

(defcommand org-table-insert-hline "SPC m b -: a rule below this row." []
  (let [l (cur-line)] (insert-at! (inc l) "|-") (align-table! l)))

(defn- map-rows! [f]
  (let [l (cur-line) [a b] (table-bounds l) c (table-col)
        rows (mapv line (range a (inc b)))
        lead (re-find #"^[ \t]*" (first rows))
        new (mapv (fn [s] (if (re-find #"^[ \t]*\|-" s) s (str lead "| " (str/join " | " (f (table-row-cells s) c)) " |"))) rows)]
    (replace-lines! a b (tern.core/org-align-table new))
    (goto-cell! l (max 0 (min c (dec (ncols l)))))))

(defcommand org-table-insert-column "SPC m b i c: an empty column here." []
  (map-rows! (fn [cs c] (let [cs (vec cs)] (into (conj (subvec cs 0 (min c (count cs))) "") (subvec cs (min c (count cs))))))))
(defcommand org-table-delete-column "SPC m b d c: delete this column." []
  (map-rows! (fn [cs c] (let [cs (vec cs)] (if (< c (count cs)) (into (subvec cs 0 c) (subvec cs (inc c))) cs)))))
(defcommand org-table-insert-row "SPC m b i r: an empty row above this one." []
  (let [l (cur-line) c (table-col)]
    (insert-at! l (str/replace (line l) #"[^|]" " ")) (align-table! l) (goto-cell! l c)))
(defcommand org-table-delete-row "SPC m b d r: delete this row." []
  (let [l (cur-line) from (tern.core/pos l 0)
        to (if (< (inc l) (nlines)) (tern.core/pos (inc l) 0) (tern.core/pos l eol))]
    (tern.core/delete! (if (and (= to (tern.core/pos l eol)) (pos? from)) (dec from) from) (- to (if (and (= to (tern.core/pos l eol)) (pos? from)) (dec from) from)))
    (tern.core/commit!)))

(defcommand org-insert-tab "TAB in Insert: the next table field, else a tab." []
  (if (table-line? (parse (cur-line))) (table-next!) (tern.core/feed (tern.core/parse-key "TAB"))))
(defcommand org-insert-ret "RET in Insert: the next table row, else a newline." []
  (if (= :table (:kind (parse (cur-line)))) (t/run-command "org-table-next-row") (tern.core/feed (tern.core/parse-key "RET"))))

;; Links: [[target][description]], [[target]], and bare URLs and paths.

(defn link-at
  "The link at column c of s: a bracket link's target, or a bare URL or
  path; nil when there is none."
  [s c]
  (or (loop [from 0]
        (when-let [a (str/index-of s "[[" from)]
          (when-let [e (str/index-of s "]]" a)]
            (if (<= a c (inc e))
              (first (str/split (subs s (+ a 2) e) #"\]\[" 2))
              (recur (+ e 2))))))
      (loop [i 0]
        (when-let [w (re-find #"\S+" (subs s i))]
          (let [a (str/index-of s w i) e (+ a (count w))]
            (if (<= a c (dec e))
              (when (re-find #"^(https?://|mailto:|file:|/|~/|\./)" w) (str/replace w #"[.,;:)]+$" ""))
              (recur e)))))))

(defn- home [p] (if (str/starts-with? p "~/") (str (System/getenv "HOME") (subs p 1)) p))

(defn- resolve-path [p]
  (let [p (home p)]
    (if (str/starts-with? p "/")
      p
      (str (or (some-> (t/buffer-path) java.io.File. .getParent) (tern.core/cwd)) "/" p))))

(defn- search-heading! [title]
  (let [want (str/lower-case (str/trim title))]
    (if-let [[h] (first (filter (fn [[l]] (= want (str/lower-case (:body (parse l))))) (headings)))]
      (goto! h 0)
      (t/message (str "No match for " title)))))

(defn- goto-search! [search]
  (cond (re-matches #"\d+" search) (goto! (dec (parse-long search)) 0)
        (str/starts-with? search "*") (search-heading! (subs search 1))
        :else (t/ex! (str "/" search))))

(defn- async! [f] (future (try (f) (catch Throwable e (t/error-message (ex-message e))))))

(defn follow!
  "Opens target as org-open-at-point: a URL in the browser, a file in
  Tern (at ::line, ::*heading or ::text), an id: by its :ID: property in
  the project's Org files, *heading in this buffer."
  [target]
  (cond
    (re-find #"^(https?|mailto):" target) (do (async! #(t/sh (System/getenv "HOME") "xdg-open" target)) (t/message "Opening" target))
    (str/starts-with? target "id:")
    (let [id (subs target 3)
          root (t/project-root)
          {:keys [out]} (t/sh root "rg" "-n" "--no-heading" "-g" "*.org" (str "^\\s*:ID:\\s+" id "\\s*$") root)]
      (if-let [[_ f n] (re-find #"^([^:]+):(\d+):" (or out ""))]
        (do (tern.core/open! f) (when-let [[h] (heading-at (dec (parse-long n)))] (goto! h 0)))
        (t/message (str "Cannot find entry with ID " id))))
    (str/starts-with? target "*") (search-heading! (subs target 1))
    (or (str/starts-with? target "file:") (re-find #"^(/|~/|\./|\.\./)" target))
    (let [[p search] (str/split (str/replace-first target #"^file:" "") #"::" 2)]
      (tern.core/open! (resolve-path p))
      (when search (goto-search! search)))
    (str/includes? target ":") (t/message (str "No handler for link type: " target))
    :else (search-heading! target)))

(defcommand org-open-at-point "Follow the link at the cursor." []
  (if-let [target (link-at (line (cur-line)) (cur-col))]
    (follow! target)
    (t/message "No link here")))

(defcommand org-insert-link "SPC m l l: insert a link, asking for its target and description." []
  (when-let [target (t/read-line* "Link: ")]
    (let [desc (t/read-line* "Description: ")
          s (if (str/blank? desc) (str "[[" target "]]") (str "[[" target "][" desc "]]"))]
      (tern.core/insert! (tern.core/cursor) s)
      (tern.core/commit!))))

;; RET: Doom's +org/dwim-at-point.

(defcommand org-dwim-at-point "RET: follow a link, tick a checkbox, toggle DONE, or align a table." []
  (let [l (cur-line) p (parse l) s (line l)]
    (cond
      (link-at s (cur-col)) (follow! (link-at s (cur-col)))
      (and (= :item (:kind p)) (seq (:todo p))) (t/run-command "org-toggle-checkbox")
      (and (= :heading (:kind p)) (seq (:todo p))) (edit-line! l "todo" (if (done? (:todo p)) (if (str/starts-with? (:todo p) "[") "[ ]" "TODO") (if (str/starts-with? (:todo p) "[") "[X]" "DONE")))
      (table-line? p) (align-table! l)
      (= :heading (:kind p)) (cycle-heading! [l (:level p)])
      :else (tern.core/feed (tern.core/parse-key "RET")))))

;; Export and preview: delegated (decision 54).

(defn- run-export! [label dir argv]
  (t/message (str "Exporting: " label "..."))
  (async! (fn []
            (let [{:keys [exit out err]} (apply t/sh dir argv)]
              (if (zero? exit)
                (t/message (str "Exported: " label))
                (t/error-message (str label " failed: " (last (str/split-lines (str err out))))))))))

(defn exporters
  "What can export this file: make when a Makefile beside it names the
  file (the CV's way), pandoc to HTML, PDF (typst) and Markdown, and Emacs
  in batch for org's own HTML."
  [path]
  (let [f (java.io.File. path)
        dir (.getParent f)
        base (str/replace (.getName f) #"\.org$" "")
        mk (java.io.File. dir "Makefile")]
    (concat
     (when (and (.exists mk) (str/includes? (slurp mk) (.getName f)))
       [{:label "make (the Makefile here)" :dir dir :argv ["make"]}])
     [{:label (str "pandoc to " base ".html") :dir dir :argv ["pandoc" "-s" (.getName f) "-o" (str base ".html")]}
      {:label (str "pandoc to " base ".pdf (typst)") :dir dir :argv ["pandoc" (.getName f) "--pdf-engine" "typst" "-o" (str base ".pdf")]}
      {:label (str "pandoc to " base ".md") :dir dir :argv ["pandoc" (.getName f) "-t" "gfm" "-o" (str base ".md")]}
      {:label (str "Emacs batch to " base ".html (ox-html)") :dir dir
       :argv ["emacs" "--batch" (.getName f) "-f" "org-html-export-to-html"]}])))

(defcommand org-export-dispatch "SPC m e: export the file: make, pandoc or Emacs in batch." []
  (if-let [p (t/buffer-path)]
    (do (t/ex! "w")
        (when-let [e (t/select "Export: " (exporters p) :display :label)]
          (run-export! (:label e) (:dir e) (:argv e))))
    (t/error-message "export needs a file")))

(defcommand org-view "SPC m v: save, then show the file in Chrome with live reload (~/.local/bin/view)." []
  (if-let [p (t/buffer-path)]
    (do (t/ex! "w")
        (async! #(t/sh (System/getenv "HOME") (str (System/getenv "HOME") "/.local/bin/view") p)))
    (t/error-message "view needs a file")))

;; Keys.

(def normal-keys
  [["TAB" "org-cycle"] ["S-TAB" "org-global-cycle"] ["RET" "org-dwim-at-point"]
   ["z a" "org-fold-toggle"] ["z c" "org-fold-close"] ["z o" "org-fold-open"]
   ["z R" "org-fold-open-all"] ["z M" "org-fold-close-all"]
   ["g j" "org-forward-heading-same-level"] ["g k" "org-backward-heading-same-level"]
   ["g h" "org-up-heading"] ["g l" "org-down-heading"]
   ["] h" "org-next-visible-heading"] ["[ h" "org-previous-visible-heading"]
   ["M-h" "org-metaleft"] ["M-l" "org-metaright"] ["M-j" "org-metadown"] ["M-k" "org-metaup"]
   ["M-H" "org-promote-subtree"] ["M-L" "org-demote-subtree"]
   ["< <" "org-promote-subtree"] ["> >" "org-demote-subtree"]
   ["M-RET" "org-insert-item-below"] ["C-RET" "org-insert-item-below"] ["C-S-RET" "org-insert-item-above"]
   ["S-<right>" "org-shiftright"] ["S-<left>" "org-shiftleft"]
   ["g x" "org-open-at-point"]])

(def leader-keys
  [["SPC m t" "org-todo"] ["SPC m x" "org-toggle-checkbox"] ["SPC m q" "org-set-tags"]
   ["SPC m h" "org-toggle-heading"] ["SPC m o" "org-set-property"]
   ["SPC m e" "org-export-dispatch"] ["SPC m v" "org-view"]
   ["SPC m l l" "org-insert-link"] ["SPC m l o" "org-open-at-point"]
   ["SPC m d s" "org-schedule"] ["SPC m d d" "org-deadline"] ["SPC m d t" "org-time-stamp"]
   ["SPC m b a" "org-table-align"] ["SPC m b -" "org-table-insert-hline"]
   ["SPC m b i c" "org-table-insert-column"] ["SPC m b i r" "org-table-insert-row"]
   ["SPC m b d c" "org-table-delete-column"] ["SPC m b d r" "org-table-delete-row"]
   ["SPC m s h" "org-promote-subtree"] ["SPC m s l" "org-demote-subtree"]
   ["SPC m s j" "org-metadown"] ["SPC m s k" "org-metaup"]])

(defonce ^:private visited (atom #{}))

(defn on-visit!
  "An Org file opens with its drawers folded, as org-startup does."
  [b]
  (when (and (= :org (:lang b)) (:path b) (not (contains? @visited (:handle b))))
    (swap! visited conj (:handle b))
    (hide-drawers!)
    (show-cursor!)))

(defn init! []
  (t/add-hook! :buffer-visited ::drawers on-visit!)
  (doseq [[ks cmd] (concat normal-keys leader-keys)]
    (t/bind! {:lang :org :mode :normal} ks cmd))
  (doseq [[ks cmd] [["TAB" "org-insert-tab"] ["RET" "org-insert-ret"] ["M-RET" "org-insert-item-below"]
                    ["M-h" "org-metaleft"] ["M-l" "org-metaright"]]]
    (t/bind! {:lang :org :mode :insert} ks cmd))
  (doseq [[ks label] [["SPC m b" "Table"] ["SPC m b i" "Insert"] ["SPC m b d" "Delete"]
                      ["SPC m d" "Date"] ["SPC m l" "Link"] ["SPC m s" "Subtree"]]]
    (t/group! ks label)))

(t/module! :org "Org files: folding, headings, TODO keywords, checkboxes, tables, links, export (Doom's org and evil-org keys)." init!)
