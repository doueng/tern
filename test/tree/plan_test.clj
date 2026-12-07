;; The file tree's planner and disk side, as properties (test.check) over
;; random trees on disk and random edits of the drawn buffer:
;;   1. apply, then read the disk again: it is the edited buffer (and what
;;      shut directories held moved with them);
;;   2. no file's text is lost: each one is on disk or in the Trash;
;;   3. undo puts back the tree as it was, every file's text with it;
;;   4. a plan with errors has no ops, and its check refuses nothing silently.
;;   bb -cp src/clj test/tree/plan_test.clj [trials]
(require '[clojure.string :as str]
         '[clojure.test.check :as tc]
         '[clojure.test.check.generators :as gen]
         '[clojure.test.check.properties :as prop]
         '[babashka.fs :as fs]
         '[tern.tree.plan :as plan]
         '[tern.tree.fs :as tfs])

(def names ["a" "b" "c" "d.txt" "e.md" "f g"])

;; A tree: {name {:dir children-map} | {:file n}}.
(def gen-tree
  (gen/recursive-gen
   (fn [inner] (gen/map (gen/elements names) (gen/one-of [inner (gen/return {})]) {:max-elements 4}))
   (gen/map (gen/elements names) (gen/return {}) {:max-elements 4})))

(defn write-tree!
  "Writes tree under dir: a map value is a directory, {} a file whose text
  is unique (its path)."
  [dir tree depth]
  (doseq [[n sub] tree]
    (let [p (str dir "/" n)]
      (if (and (seq sub) (< depth 4))
        (do (fs/create-dirs p) (write-tree! p sub (inc depth)))
        (if (odd? (count n)) (do (fs/create-dirs p)) (spit p (str "text of " p)))))))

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

(defn trial [tree open-bits edits]
  (let [d (str (fs/create-temp-dir {:prefix "tern-tree-prop-"}))
        root (str d "/proj")
        trash (str d "/Trash")]
    (try
      (fs/create-dirs root)
      (write-tree! root tree 0)
      (let [before (walk root)
            dirs (sort (map key (filter (comp first val) before)))
            open (into #{""} (keep-indexed (fn [k p] (when (bit-test open-bits (mod k 30)) p)) dirs))
            es (tfs/entries root open true)
            drawn (plan/render "proj" es)
            edited (reduce edit drawn edits)
            {:keys [ops errors]} (plan/plan "proj" es edited)]
        (cond
          (seq errors) (do (swap! stats update :refused (fnil inc 0)) (empty? ops))
          (seq (tfs/check root ops)) (do (swap! stats update :in-the-way (fnil inc 0)) true)
          :else
          (let [{:keys [journal error]} (tfs/apply! root ops trash)
                after (walk root)
                ;; What a shut directory held moves with it.
                shut (for [e es :when (and (:dir? e) (not (open (:path e))))] (:path e))
                new-of (into {} (for [{:keys [op from to]} ops :when (= :move op)] [from to]))
                relocate (fn [p] (or (some (fn [[from to]] (when (plan/under? p from) (str to (subs p (count from)))))
                                           (sort-by #(- (count (key %))) new-of))
                                     p))
                bt (buffer-tree edited)
                ;; A shut directory keeps what it held unless the nearest
                ;; of it and its directories with an op is deleted.
                fate (fn [s] (some (fn [p] (some #(when (and (#{:move :delete} (:op %)) (= p (or (:from %) (:path %)))) (:op %)) ops))
                                   (take-while #(not= "" %) (iterate plan/parent-path s))))
                hidden-kept (into {} (for [s shut
                                           :when (not= :delete (fate s))
                                           [p [dir? _]] before
                                           :when (and (not= p s) (plan/under? p s))]
                                       [(relocate p) dir?]))
                want (merge bt hidden-kept)
                got (into {} (for [[p [dir? _]] after] [p dir?]))
                texts (fn [m] (frequencies (keep (fn [[_ [dir? t]]] (when (and (not dir?) (seq t)) t)) m)))
                trashed (if (fs/exists? (str trash "/files")) (walk (str trash "/files")) {})
                kept-texts (merge-with + (texts after) (texts trashed))
                _ (tfs/undo! journal)
                restored (walk root)]
            (swap! stats update (if error :rolled-back :applied) (fnil inc 0))
            (when (seq ops) (swap! stats update :ops (fnil + 0) (count ops)))
            (and (or error (= want got))
                 (= (texts before) kept-texts)
                 (= before restored)))))
      (finally (fs/delete-tree d)))))

(def prop-tree
  (prop/for-all [tree gen-tree
                 open-bits (gen/choose 0 (dec (bit-shift-left 1 30)))
                 edits (gen/vector gen-edit 1 6)]
    (trial tree open-bits edits)))

(let [n (or (some-> (first *command-line-args*) parse-long) 300)
      seed (or (some-> (second *command-line-args*) parse-long) 360)
      r (tc/quick-check n prop-tree :seed seed)]
  (println "tree plan:" (pr-str (select-keys r [:pass? :num-tests :seed])) (pr-str @stats))
  (when-not (:pass? r)
    (println "shrunk:" (pr-str (get-in r [:shrunk :smallest])))
    (System/exit 1)))
