;; The file tree's planner and disk side, as properties (test.check) over
;; random trees on disk and random edits of the drawn buffer:
;;   1. apply, then read the disk again: it is the edited buffer (and what
;;      shut/hidden directories held moved with them);
;;   2. per-path content conservation: every surviving file keeps its exact
;;      content at its relocated path, and every deleted file is in the Trash;
;;   3. undo puts back the tree as it was, every file's text with it;
;;   4. a plan with errors has no ops; when tfs/check passes, tfs/apply!
;;      succeeds with (nil? error);
;;   5. reject-direction property: invalid names/duplicates/cycles/kind-flips
;;      are always refused;
;;   6. pure diff-pairs & plan properties + scale probe near dp-cells-max.
;;   snabb -cp src/clj test/tree/plan_test.clj [trials] [seed]
(require '[clojure.string :as str]
         '[clojure.test.check :as tc]
         '[clojure.test.check.generators :as gen]
         '[clojure.test.check.properties :as prop]
         '[babashka.fs :as fs]
         '[tern.tree.plan :as plan]
         '[tern.tree.fs :as tfs])

(def names ["a" "b" "c" "d.txt" "e.md" "f g" ".env" ".hidden" "café.txt" "日本"])

;; Decoupled tree representation: {:type :file} or {:type :dir :children {name node}}.
;; Dir vs file is independent of filename length!
(def gen-node
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of [(gen/return {:type :file})
                  (gen/fmap (fn [m] {:type :dir :children m})
                            (gen/map (gen/elements names) inner {:max-elements 4}))]))
   (gen/one-of [(gen/return {:type :file})
                (gen/return {:type :dir :children {}})])))

(def gen-tree
  (gen/map (gen/elements names) gen-node {:max-elements 4}))

(defn write-tree!
  "Writes tree under dir: {:type :dir :children m} is a directory, {:type :file}
  a file whose text is unique (its path)."
  [dir tree depth]
  (doseq [[n {:keys [type children]}] tree]
    (let [p (str dir "/" n)]
      (if (and (= type :dir) (< depth 4))
        (do (fs/create-dirs p)
            (when (seq children) (write-tree! p children (inc depth))))
        (if (= type :dir)
          (fs/create-dirs p)
          (spit p (str "text of " p)))))))

(defn walk
  "Every entry under root: {path [dir? text]}."
  [root]
  (into {} (for [f (fs/glob root "**" {:hidden true})
                 :let [rel (str (fs/relativize root f))]]
             [rel (if (fs/directory? f) [true nil] [false (slurp (str f))])])))

;; Edits of the drawn lines, as a person makes them in the buffer.

(defn indent-of [s] (- (count s) (count (str/triml s))))

(defn subtree-end
  "The line after line i's subtree."
  [lines i]
  (let [ind (indent-of (lines i))]
    (or (first (filter #(<= (indent-of (lines %)) ind) (range (inc i) (count lines)))) (count lines))))

(defn edit [lines [kind a b k]]
  (let [n (count lines)
        i (inc (mod a (max 1 (dec n))))       ; never the root line
        name (str (names (mod k (count names))) (when (odd? k) "2"))]
    (if (< n 2)
      (case kind (:create :mkdir) (conj lines (str "  " name (when (= kind :mkdir) "/"))) lines)
      (let [s (lines i)
            ind (apply str (repeat (indent-of s) \space))
            dir? (str/ends-with? s "/")]
        (case kind
          :rename (assoc lines i (str ind name (when dir? "/")))
          :dd (vec (concat (subvec lines 0 i) (subvec lines (inc i))))
          :dsubtree (vec (concat (subvec lines 0 i) (subvec lines (subtree-end lines i))))
          :move (let [e (subtree-end lines i)
                      block (subvec lines i e)
                      rest-lines (vec (concat (subvec lines 0 i) (subvec lines e)))
                      dirs (filterv #(str/ends-with? (rest-lines %) "/") (range (count rest-lines)))
                      t (dirs (mod b (count dirs)))
                      shift (- (+ 2 (indent-of (rest-lines t))) (indent-of (first block)))
                      moved (mapv #(if (neg? shift) (subs % (min (- shift) (indent-of %))) (str (apply str (repeat shift \space)) %)) block)]
                  (vec (concat (subvec rest-lines 0 (inc t)) moved (subvec rest-lines (inc t)))))
          :create (vec (concat (subvec lines 0 (inc i)) [(str ind (if dir? "  " "") name)] (subvec lines (inc i))))
          :mkdir (vec (concat (subvec lines 0 (inc i)) [(str ind name "/")] (subvec lines (inc i))))
          :path (vec (concat (subvec lines 0 (inc i)) [(str ind name "/x/" name)] (subvec lines (inc i))))
          :indent (assoc lines i (str "  " s))
          :outdent (assoc lines i (subs s (min 2 (indent-of s))))
          :swap (let [j (inc (mod b (max 1 (dec n))))
                      nm (fn [s] (str/triml s))]
                  (-> lines (assoc i (str ind (nm (lines j)))) (assoc j (str (apply str (repeat (indent-of (lines j)) \space)) (nm s))))))))))

(def gen-edit (gen/tuple (gen/elements [:rename :dd :dsubtree :move :create :mkdir :path :indent :outdent :swap])
                         gen/nat gen/nat gen/nat))

(defn buffer-tree
  "The edited buffer read on its own: {path dir?}, by indent."
  [lines]
  (loop [ls (rest lines) stack [[(indent-of (first lines)) ""]] acc {}]
    (if-let [s (first ls)]
      (if (str/blank? s)
        (recur (rest ls) stack acc)
        (let [ind (indent-of s)
              t (str/trim s)
              dir? (str/ends-with? t "/")
              nm (str/replace t #"/+$" "")
              stack (vec (take-while #(< (first %) ind) stack))
              p (plan/join-path (second (peek stack)) nm)
              parts (str/split p #"/")
              implied (for [k (range 1 (count parts))] [(str/join "/" (take k parts)) true])]
          (recur (rest ls) (conj stack [ind p]) (merge (into {} implied) acc {p dir?}))))
      acc)))

(def stats (atom {}))

(defn trial [tree open-bits hidden? edits]
  (let [d (str (fs/create-temp-dir {:prefix "tern-tree-prop-"}))
        root (str d "/proj")
        trash (str d "/Trash")]
    (try
      (fs/create-dirs root)
      (write-tree! root tree 0)
      (let [before (walk root)
            dirs (sort (map key (filter (comp first val) before)))
            open (into #{""} (keep-indexed (fn [k p] (when (bit-test open-bits (mod k 30)) p)) dirs))
            es (tfs/entries root open hidden?)
            drawn (plan/render "proj" es)
            edited (reduce edit drawn edits)
            {:keys [ops errors]} (plan/plan "proj" es edited)]
        (cond
          (seq errors) (do (swap! stats update :refused (fnil inc 0)) (empty? ops))
          (seq (tfs/check root ops)) (do (swap! stats update :in-the-way (fnil inc 0)) true)
          :else
          (let [{:keys [journal error]} (tfs/apply! root ops trash)
                after (walk root)
                shown-paths (set (map :path es))
                new-of (into {} (for [{:keys [op from to]} ops :when (= :move op)] [from to]))
                relocate (fn [p] (or (some (fn [[from to]] (when (plan/under? p from) (str to (subs p (count from)))))
                                           (sort-by #(- (count (key %))) new-of))
                                     p))
                ;; Nearest ancestor (or self) that has a move/delete op determines fate.
                fate (fn [p] (some (fn [q] (some #(when (and (#{:move :delete} (:op %)) (= q (or (:from %) (:path %)))) (:op %)) ops))
                                   (take-while #(not= "" %) (iterate plan/parent-path p))))
                bt (buffer-tree edited)
                ;; Entries not shown (inside shut directories, or dotfiles when hidden? is false)
                ;; survive unless deleted with an ancestor.
                unshown-kept (into {} (for [[p [dir? _]] before
                                            :when (not (shown-paths p))
                                            :when (not= :delete (fate p))]
                                        [(relocate p) dir?]))
                want (merge bt unshown-kept)
                got (into {} (for [[p [dir? _]] after] [p dir?]))
                ;; Per-path content conservation: every non-deleted original file keeps its exact text at (relocate p).
                per-path-ok? (every? (fn [[p [dir? txt]]]
                                       (if (or dir? (= :delete (fate p)))
                                         true
                                         (= [false txt] (get after (relocate p)))))
                                     before)
                texts (fn [m] (frequencies (keep (fn [[_ [dir? t]]] (when (and (not dir?) (seq t)) t)) m)))
                trashed (if (fs/exists? (str trash "/files")) (walk (str trash "/files")) {})
                kept-texts (merge-with + (texts after) (texts trashed))
                _ (tfs/undo! journal)
                restored (walk root)]
            (swap! stats update (if error :rolled-back :applied) (fnil inc 0))
            (when (seq ops) (swap! stats update :ops (fnil + 0) (count ops)))
            (when (not hidden?) (swap! stats update :hidden-off (fnil inc 0)))
            (and (nil? error)
                 (= want got)
                 per-path-ok?
                 (= (texts before) kept-texts)
                 (= before restored)))))
      (finally (fs/delete-tree d)))))

(def prop-tree
  (prop/for-all [tree gen-tree
                 open-bits (gen/choose 0 (dec (bit-shift-left 1 30)))
                 hidden? gen/boolean
                 edits (gen/vector gen-edit 1 6)]
    (trial tree open-bits hidden? edits)))

;; Dedicated reject-direction property: invalid edits MUST be refused with empty ops.
(def prop-reject
  (prop/for-all [bad-kind (gen/elements [:dot :dotdot :nul :dup :dir-into-self :file-to-dir-nested :dir-to-file :root-gone :root-changed :under-file :unindented])
                 nm (gen/elements ["a" "file.txt" "dir1" "café"])]
    (let [[es edited]
          (case bad-kind
            :dot [[{:path "" :dir? true}] ["proj/" "  ."]]
            :dotdot [[{:path "" :dir? true}] ["proj/" "  .."]]
            :nul [[{:path "" :dir? true}] ["proj/" (str "  " nm "\u0000x")]]
            :dup [[{:path "" :dir? true} {:path nm :dir? false}] ["proj/" (str "  " nm) (str "  " nm)]]
            :dir-into-self [[{:path "" :dir? true} {:path "d" :dir? true}]
                            ["proj/" "  d/sub/" "    d/"]]
            :file-to-dir-nested [[{:path "" :dir? true} {:path nm :dir? false}]
                                 ["proj/" (str "  " nm "/x/leaf")]]
            :dir-to-file [[{:path "" :dir? true} {:path nm :dir? true}]
                          ["proj/" (str "  " nm)]]
            :root-gone [[{:path "" :dir? true} {:path nm :dir? false}] []]
            :root-changed [[{:path "" :dir? true} {:path nm :dir? false}] ["other/" (str "  " nm)]]
            :under-file [[{:path "" :dir? true} {:path nm :dir? false}]
                         ["proj/" (str "  " nm) "    child"]]
            :unindented [[{:path "" :dir? true} {:path nm :dir? false}]
                         ["proj/" (str "  " nm) "sibling"]])
          {:keys [ops errors]} (plan/plan "proj" es edited)]
      (and (seq errors) (empty? ops)))))

;; Pure diff-pairs property + scale probe near dp-cells-max (40000).
(def prop-diff-pairs
  (prop/for-all [a (gen/vector (gen/elements ["a" "b" "c" "d" "e" "f"]) 0 40)
                 b (gen/vector (gen/elements ["a" "b" "c" "d" "e" "f"]) 0 40)]
    (let [ps (plan/diff-pairs a b)
          same (plan/diff-pairs a a)]
      (and (every? (fn [[i j]] (and (< -1 i (count a)) (< -1 j (count b)) (= (a i) (b j)))) ps)
           (or (< (count ps) 2) (apply < (map first ps)))
           (or (< (count ps) 2) (apply < (map second ps)))
           (= (mapv vector (range (count a)) (range (count a))) same)))))

(defn check-diff-scale-probe! []
  ;; Above dp-cells-max (220 * 220 = 48400 > 40000) with no unique anchors: returns [] cleanly without blowing up.
  (let [a (vec (mapcat identity (repeat 110 ["x" "y"])))
        b (vec (mapcat identity (repeat 110 ["y" "x"])))
        ps (plan/diff-pairs a b)]
    (assert (vector? ps))
    (assert (every? (fn [[i j]] (= (a i) (b j))) ps)))
  ;; Just under dp-cells-max (160 * 160 = 25600 <= 40000) with repeated lines: finds valid rising equal pairs.
  (let [a (vec (mapcat identity (repeat 80 ["x" "y"])))
        b (vec (mapcat identity (repeat 80 ["y" "x"])))
        ps (plan/diff-pairs a b)]
    (assert (>= (count ps) 158) (str "expected near-optimal LCS, got " (count ps)))
    (assert (every? (fn [[i j]] (= (a i) (b j))) ps))
    (assert (apply < (map first ps)))
    (assert (apply < (map second ps)))))

(let [scale (or (some-> (System/getenv "TERN_PBT_SCALE") parse-long) 1)
      base-n (or (some-> (first *command-line-args*) parse-long) 300)
      n (* base-n (max 1 scale))
      seed (or (some-> (second *command-line-args*) parse-long)
               (some-> (System/getenv "PROP_SEED") parse-long)
               (some-> (System/getenv "TERN_TEST_SEED") parse-long)
               360)
      r-diff (tc/quick-check (* 200 (max 1 scale)) prop-diff-pairs :seed seed)
      r-rej (tc/quick-check (* 200 (max 1 scale)) prop-reject :seed seed)
      r (tc/quick-check n prop-tree :seed seed)]
  (check-diff-scale-probe!)
  (println "tree plan:" (pr-str (select-keys r [:pass? :num-tests :seed])) (pr-str @stats))
  (doseq [[label res] [["diff-pairs" r-diff] ["reject" r-rej] ["tree" r]]]
    (when-not (:pass? res)
      (println "FAIL" label "shrunk:" (pr-str (get-in res [:shrunk :smallest]))
               "replay:" (str "snabb -cp src/clj test/tree/plan_test.clj " base-n " " (:seed res)))
      (System/exit 1)))
  ;; Reach minimums so no branch can quietly turn vacuous.
  (when (>= n 50)
    (doseq [k [:applied :ops :refused :hidden-off]]
      (when-not (pos? (get @stats k 0))
        (println "FAIL: reach minimum not met for" k "stats:" (pr-str @stats))
        (System/exit 1)))))
