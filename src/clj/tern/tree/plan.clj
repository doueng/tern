;; The file tree's planner: the tree as it was drawn and the buffer as it
;; was edited in, the file operations that make the disk match out. Pure,
;; so it runs the same in Tern and in bb's property tests
;; (test/tree/plan_test.clj). The rules are oilfm's (plan.rs), for a tree
;; whose lines carry no hidden ids: a line's identity comes from the text.
(ns tern.tree.plan
  (:require [clojure.string :as str]))

;; A tree: entries in drawing order, the root first as {:path "" :dir? true};
;; a path is relative to the root, "src/a.clj". Each depth indents two
;; spaces and a directory's name ends in /.

(def indent-width 2)

(defn base-name [path] (subs path (inc (or (str/last-index-of path "/") -1))))

(defn parent-path [path] (if-let [i (str/last-index-of path "/")] (subs path 0 i) ""))

(defn depth [path] (if (= "" path) 0 (inc (count (filter #{\/} path)))))

(defn join-path [dir name] (if (= "" dir) name (str dir "/" name)))

(defn under?
  "Whether path is dir or inside it."
  [path dir]
  (or (= "" dir) (= path dir) (str/starts-with? path (str dir "/"))))

(defn line-of
  "An entry's line; root-name names the root line."
  [root-name {:keys [path dir?]}]
  (if (= "" path)
    (str root-name "/")
    (str (apply str (repeat (* indent-width (depth path)) \space)) (base-name path) (when dir? "/"))))

(defn render [root-name entries] (mapv #(line-of root-name %) entries))

(defn parse-line
  "A buffer line as {:indent :name :dir?}; nil for a blank one. A name
  ending in / is a directory; spaces around it do not count."
  [s]
  (let [s (str/trimr s)]
    (when-not (str/blank? s)
      (let [indent (- (count s) (count (str/triml s)))
            t (str/triml s)
            dir? (str/ends-with? t "/")]
        {:indent indent :name (if dir? (str/replace t #"/+$" "") t) :dir? dir?}))))

;; Line identity: which old line, if any, each new line is.

(defn- lcs-pairs
  "Index pairs [i j] of a longest common subsequence of a and b (equal
  strings), by dynamic programming: for the small middle of a diff."
  [a b]
  (let [n (count a) m (count b)
        ;; t[i][j]: the LCS length of a[i..] and b[j..].
        t (reduce (fn [t i]
                    (assoc t i (reduce (fn [row j]
                                         (assoc row j (if (= (a i) (b j))
                                                        (inc (get-in t [(inc i) (inc j)] 0))
                                                        (max (get-in t [(inc i) j] 0) (get row (inc j) 0)))))
                                       (vec (repeat (inc m) 0))
                                       (range (dec m) -1 -1))))
                  (vec (repeat (inc n) (vec (repeat (inc m) 0))))
                  (range (dec n) -1 -1))]
    (loop [i 0 j 0 acc []]
      (cond (or (= i n) (= j m)) acc
            (= (a i) (b j)) (recur (inc i) (inc j) (conj acc [i j]))
            (>= (get-in t [(inc i) j] 0) (get-in t [i (inc j)] 0)) (recur (inc i) j acc)
            :else (recur i (inc j) acc)))))

(defn- lis-by-second
  "The longest run of pairs, already sorted by first, whose seconds rise."
  [pairs]
  (let [pairs (vec pairs)
        n (count pairs)]
    (if (zero? n)
      []
      ;; Patience sorting: tails[k] the index ending the best run of k+1.
      (let [[tails prev]
            (reduce (fn [[tails prev] idx]
                      (let [y (second (pairs idx))
                            k (loop [lo 0 hi (count tails)]
                                (if (< lo hi)
                                  (let [mid (quot (+ lo hi) 2)]
                                    (if (< (second (pairs (tails mid))) y) (recur (inc mid) hi) (recur lo mid)))
                                  lo))]
                        [(assoc tails k idx) (assoc prev idx (when (pos? k) (tails (dec k))))]))
                    [[] {}]
                    (range n))]
        (loop [idx (peek tails) acc ()]
          (if (nil? idx) (vec acc) (recur (prev idx) (cons (pairs idx) acc))))))))

(def ^:private dp-cells-max 40000)

(defn diff-pairs
  "Index pairs [i j] of equal lines of a and b, in order: a patience diff
  (common ends, then lines unique to both as anchors, recursively), with a
  dynamic-programming LCS for a small middle."
  [a b]
  (let [a (vec a) b (vec b)]
    (letfn [(go [a0 a1 b0 b1]
              (let [pre (loop [k 0] (if (and (< (+ a0 k) a1) (< (+ b0 k) b1) (= (a (+ a0 k)) (b (+ b0 k)))) (recur (inc k)) k))
                    a0' (+ a0 pre) b0' (+ b0 pre)
                    suf (loop [k 0] (if (and (< a0' (- a1 k)) (< b0' (- b1 k)) (= (a (- a1 k 1)) (b (- b1 k 1)))) (recur (inc k)) k))
                    a1' (- a1 suf) b1' (- b1 suf)
                    head (for [k (range pre)] [(+ a0 k) (+ b0 k)])
                    tail (for [k (range suf)] [(+ a1' k) (+ b1' k)])
                    mid (cond
                          (or (= a0' a1') (= b0' b1')) []
                          :else
                          (let [count-in (fn [v lo hi] (frequencies (subvec v lo hi)))
                                ca (count-in a a0' a1') cb (count-in b b0' b1')
                                pos-b (into {} (for [j (range b0' b1') :when (= 1 (cb (b j)))] [(b j) j]))
                                anchors (lis-by-second (for [i (range a0' a1')
                                                             :let [s (a i)]
                                                             :when (and (= 1 (ca s)) (pos-b s))]
                                                         [i (pos-b s)]))]
                            (if (seq anchors)
                              (let [bounds (concat [[(dec a0') (dec b0')]] anchors [[a1' b1']])]
                                (vec (mapcat (fn [[[i0 j0] [i1 j1]] anchor]
                                               (concat (go (inc i0) i1 (inc j0) j1) (when anchor [anchor])))
                                             (partition 2 1 bounds)
                                             (concat anchors [nil]))))
                              (if (<= (* (- a1' a0') (- b1' b0')) dp-cells-max)
                                (mapv (fn [[i j]] [(+ a0' i) (+ b0' j)])
                                      (lcs-pairs (subvec a a0' a1') (subvec b b0' b1')))
                                []))))]
                (vec (concat head mid tail))))]
      (go 0 (count a) 0 (count b)))))

(defn line-paths
  "Each line's path from the root line by indent (a/b names kept whole),
  dirs ending in /; nil for a blank line. Only identity uses it: plan
  checks the indents."
  [parsed]
  (loop [ps (map-indexed vector parsed) stack [] acc []]
    (if-let [[_ p] (first ps)]
      (if (nil? p)
        (recur (rest ps) stack (conj acc nil))
        (let [stack (vec (take-while #(< (first %) (:indent p)) stack))
              path (if (empty? acc) "" (join-path (or (second (peek stack)) "") (:name p)))
              path (if (every? nil? acc) "" path)]
          (recur (rest ps) (conj stack [(:indent p) path]) (conj acc (str path (when (:dir? p) "/"))))))
      acc)))

(defn identify
  "For each new line, the index of the old line it is, or nil for a new
  entry. Lines with the same path in diff order first; then a gone line and a new line
  with the same name and kind anywhere (dd then p, or a changed indent:
  a move); then the rest, in order and of the same kind, within the stretch
  between two equal lines (cw on a name: a rename). Doubt keeps an entry,
  never deletes one."
  [old-lines old-kinds new-lines new-parsed]
  (let [pairs (diff-pairs (line-paths (mapv parse-line old-lines)) (line-paths new-parsed))
        ids (reduce (fn [m [i j]] (assoc m j i)) {} pairs)
        taken (set (vals ids))
        free-old (fn [taken] (remove taken (range (count old-lines))))
        key-of-old (fn [i] (let [p (parse-line (old-lines i))] [(:name p) (old-kinds i)]))
        key-of-new (fn [j] (let [p (new-parsed j)] [(:name p) (:dir? p)]))
        candidates (fn [ids] (remove #(or (contains? ids %) (nil? (new-parsed %))) (range (count new-lines))))
        ;; Same name and kind, anywhere.
        [ids taken] (let [pool (group-by key-of-old (free-old taken))]
                      (loop [js (candidates ids) pool pool ids ids taken taken]
                        (if-let [j (first js)]
                          (let [k (key-of-new j)]
                            (if-let [i (first (get pool k))]
                              (recur (rest js) (update pool k rest) (assoc ids j i) (conj taken i))
                              (recur (rest js) pool ids taken)))
                          [ids taken])))
        ;; Within a stretch: the equal pairs bound it.
        bounds (concat [[-1 -1]] pairs [[(count old-lines) (count new-lines)]])
        ids (reduce (fn [ids [[i0 j0] [i1 j1]]]
                      (let [olds (filter #(and (< i0 % i1) (not (taken %))) (range (inc i0) i1))
                            news (filter #(and (not (contains? ids %)) (new-parsed %)
                                               (not (str/includes? (:name (new-parsed %)) "/")))
                                         (range (inc j0) j1))]
                        (loop [os olds ns news ids ids]
                          (if (and (seq os) (seq ns))
                            (let [o (first os)
                                  n (first (filter #(= (old-kinds o) (:dir? (new-parsed %))) ns))]
                              (if n
                                (recur (rest os) (remove #{n} ns) (assoc ids n o))
                                (recur (rest os) ns ids)))
                            ids))))
                    ids
                    (partition 2 1 bounds))]
    (mapv #(get ids %) (range (count new-lines)))))

;; The plan.

(defn- bad-name [name]
  (cond (= "" name) "an empty name"
        (#{"." ".."} name) (str "'" name "' is not a usable name")
        (str/includes? name "\u0000") "a name with NUL"))

(defn plan
  "The operations that turn the tree of old entries, drawn with root-name,
  into the edited buffer's lines (strings):
  {:ops [{:op :move :from :to :dir?} {:op :delete :path :dir?}
         {:op :create :path :dir?}] :errors [{:line n :msg s}]}
  with paths relative to the root and n 1-based. With errors there are no
  ops. Deletes come first in the list, then moves, then creates; tern.tree.fs
  orders them for the disk."
  [root-name old-entries new-lines]
  (let [old-entries (vec old-entries)
        old-lines (render root-name old-entries)
        old-kinds (mapv :dir? old-entries)
        new-lines (vec new-lines)
        parsed (mapv parse-line new-lines)
        ids (identify old-lines old-kinds new-lines parsed)
        errors (volatile! [])
        err! (fn [j msg] (vswap! errors conj {:line (inc j) :msg msg}))
        live (filterv parsed (range (count new-lines)))
        root-j (first live)]
    (cond
      (nil? root-j) {:ops [] :errors [{:line 1 :msg "the root line is gone"}]}
      (not= 0 (ids root-j)) {:ops [] :errors [{:line (inc root-j) :msg (str "the first line must stay the root, " (old-lines 0))}]}
      :else
      (let [root-indent (:indent (parsed root-j))
            ;; Each line's parent line and final path, by indent.
            [paths parent-of]
            (loop [js (rest live) stack [[root-indent root-j]] paths {root-j ""} parent-of {}]
              (if-let [j (first js)]
                (let [{:keys [indent name]} (parsed j)
                      stack (vec (take-while (fn [[ind _]] (< ind indent)) stack))
                      [_ pj] (peek stack)]
                  (cond
                    (nil? pj) (do (err! j "every line goes under the root: indent it")
                                  (recur (rest js) [[root-indent root-j]] paths parent-of))
                    (not (:dir? (parsed pj))) (do (err! j (str "it is under a file, " (:name (parsed pj)) ", on line " (inc pj)))
                                                  (recur (rest js) (conj stack [indent j]) (assoc paths j (join-path (paths pj) name)) (assoc parent-of j pj)))
                    :else (recur (rest js) (conj stack [indent j]) (assoc paths j (join-path (paths pj) name)) (assoc parent-of j pj))))
                [paths parent-of]))]
        (doseq [j (rest live)
                :let [{:keys [name]} (parsed j)]]
          (if (ids j)
            (if (str/includes? name "/")
              (err! j (str "'" name "' has a / in it: move an entry by moving its line"))
              (when-let [m (bad-name name)] (err! j m)))
            (when-let [m (some bad-name (str/split name #"/" -1))] (err! j m))))
        (when (not= (new-lines root-j) (old-lines 0))
          (err! root-j "the root line cannot change"))
        ;; Each final path once; a directory a new a/b line makes may be shared.
        (let [claims (for [j (rest live)
                           :let [p (paths j) {:keys [dir? name]} (parsed j)
                                 parts (str/split name #"/")
                                 implied (when (and (nil? (ids j)) (> (count parts) 1))
                                           (for [k (range 1 (count parts))]
                                             (join-path (paths (parent-of j)) (str/join "/" (take k parts)))))]
                           c (concat [{:path p :dir? dir? :line j :shared? false}]
                                     (for [q implied] {:path q :dir? true :line j :shared? true}))]
                       c)]
          (doseq [[p cs] (group-by :path claims)
                  :when (> (count cs) 1)
                  :when (not (and (every? :dir? cs) (<= (count (remove :shared? cs)) 1)))]
            (err! (:line (second cs)) (str "'" p "' is also on line " (inc (:line (first cs)))))))
        (if (seq @errors)
          {:ops [] :errors (vec (sort-by :line (distinct @errors)))}
          (let [kept (into {} (for [j (rest live) :when (ids j)] [(ids j) j]))
                old-index (into {} (map-indexed (fn [k e] [(:path e) k]) old-entries))
                deleted (remove kept (range 1 (count old-entries)))
                deleted-set (set deleted)
                ;; A delete whose directory is deleted too goes with it (a
                ;; directory moved out of a deleted one takes its own).
                deletes (for [i deleted
                              :let [p (:path (old-entries i))]
                              :when (not (deleted-set (old-index (parent-path p))))]
                          {:op :delete :path p :dir? (:dir? (old-entries i))})
                moves (for [[i j] (sort kept)
                            :when (pos? i)
                            :let [e (old-entries i)
                                  pj (parent-of j)
                                  moved? (or (not= (base-name (:path e)) (:name (parsed j)))
                                             (not= (ids pj) (old-index (parent-path (:path e)))))]
                            :when moved?]
                        {:op :move :from (:path e) :to (paths j) :dir? (:dir? e)})
                creates (for [j (rest live) :when (nil? (ids j))]
                          {:op :create :path (paths j) :dir? (:dir? (parsed j))})
                deleted-kind (into {} (for [i deleted :let [e (old-entries i)]] [(:path e) (:dir? e)]))
                bad (concat
                     (for [{:keys [from to dir?]} moves
                           :when (and dir? (under? to from))]
                       {:line 0 :msg (str "cannot put '" from "' inside itself")})
                     ;; A file turned into a directory, or back, by a / at
                     ;; the end of its line or a nested create under it:
                     ;; never by deleting it in passing.
                     (for [j (rest live)
                           :when (nil? (ids j))
                           :let [p (paths j)
                                 ancs (rest (take-while #(not= "" %) (iterate parent-path p)))]
                           [q dir?] (cons [p (:dir? (parsed j))] (map (fn [a] [a true]) ancs))
                           :let [k (get deleted-kind q ::none)]
                           :when (and (not= ::none k) (not= k dir?))]
                       {:line (inc j) :msg (str "'" q "' cannot change between file and directory")}))]
            (if (seq bad)
              {:ops [] :errors (vec bad)}
              {:ops (vec (concat deletes moves creates)) :errors []})))))))

(defn op-line
  "An operation as the confirmation shows it."
  [{:keys [op path from to dir?]}]
  (let [d (when dir? "/")]
    (case op
      :delete (str "DELETE " path d)
      :move (if (= (parent-path from) (parent-path to))
              (str "RENAME " from d " -> " (base-name to) d)
              (str "MOVE   " from d " -> " to d))
      :create (str "CREATE " path d))))
