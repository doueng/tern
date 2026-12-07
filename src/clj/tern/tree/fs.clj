;; The file tree's disk side: listing a tree (.gitignore respected), checking
;; a plan against the disk, applying it with a journal, and undoing that
;; journal. Deletes go to the freedesktop Trash and are never rm; nothing is
;; ever overwritten; a failed step rolls back the ones before it.
(ns tern.tree.fs
  (:require [clojure.string :as str]
            [babashka.process :as process]
            [tern.tree.plan :as plan]))

(def entries-max
  "A tree draws at most this many lines; past it, open directories stay shut."
  20000)

(def ^:private no-follow (make-array java.nio.file.LinkOption 0))

(defn- file [root path] (if (= "" path) (java.io.File. (str root)) (java.io.File. (str root) (str path))))

(defn- link? [^java.io.File f] (java.nio.file.Files/isSymbolicLink (.toPath f)))

(defn there?
  "Whether anything is at f, a dangling link too."
  [^java.io.File f]
  (or (.exists f) (link? f)))

(defn directory?
  "Whether f is a directory; a link to one counts, as a file tree shows it."
  [^java.io.File f]
  (.isDirectory f))

(def always-hidden #{".git" ".jj"})

(defn ignored
  "The paths among paths (relative to root) git ignores; none outside a
  git repository or without git."
  [root paths]
  (if (empty? paths)
    #{}
    (try
      (let [{:keys [exit out]} @(process/process {:dir (str root) :out :string :err :string
                                                  :in (str (str/join "\u0000" paths) "\u0000")}
                                                 "git" "check-ignore" "-z" "--stdin")]
        (if (zero? exit) (set (remove str/blank? (str/split out #"\u0000"))) #{}))
      (catch Throwable _ #{}))))

(defn children
  "The entries in directory path, directories first, then by name: dot
  files only with hidden?, .git and .jj never."
  [root path hidden?]
  (let [names (sort-by str/lower-case (remove always-hidden (vec (or (.list (file root path)) []))))
        names (if hidden? names (remove #(str/starts-with? % ".") names))
        es (for [n names :let [p (plan/join-path path n)]] {:path p :dir? (directory? (file root p))})]
    (vec (concat (filter :dir? es) (remove :dir? es)))))

(defn entries
  "The tree as drawn: the root, then each entry, the children of each
  open directory (a set of paths, \"\" the root) under it. Without hidden?,
  what .gitignore ignores is left out (one git call for the whole tree)."
  [root open hidden?]
  (let [es (loop [stack (list {:path "" :dir? true}) acc []]
             (if-let [e (first stack)]
               (if (>= (count acc) entries-max)
                 acc
                 (recur (if (and (:dir? e) (contains? open (:path e)))
                          (concat (children root (:path e) hidden?) (rest stack))
                          (rest stack))
                        (conj acc e)))
               acc))
        skip (if hidden? #{} (ignored root (map :path (rest es))))]
    (if (empty? skip)
      es
      (filterv (fn [{:keys [path]}] (not (some #(plan/under? path %) skip))) es))))

(defn count-inside
  "How many entries are inside directory f, links not followed; at most limit."
  ([f] (count-inside f 10000))
  ([^java.io.File f limit]
   (loop [stack (list f) n -1]
     (if-let [d (first stack)]
       (if (>= n limit)
         n
         (recur (if (and (directory? d) (not (link? d))) (concat (vec (or (.listFiles d) [])) (rest stack)) (rest stack))
                (inc n)))
       n))))

;; Checking a plan against the disk: what the tree showed is still there,
;; and nothing is in the way.

(defn check
  "Errors ({:msg s}) that stop the plan's ops on the disk under root: what
  the tree showed has changed, or something (hidden, perhaps) is in the way."
  [root ops]
  (let [sources (vec (concat (keep :from ops) (keep #(when (= :delete (:op %)) (:path %)) ops)))
        moves (sort-by #(- (count (:to %))) (filter #(= :move (:op %)) ops))
        ;; Where target t is on the disk now, and the moved directory it is
        ;; inside, if any: what is there goes to t with that directory.
        origin (fn [t] (or (some (fn [{:keys [from to]}] (when (and (not= to t) (plan/under? t to)) [(str from (subs t (count to))) from]))
                                 moves)
                           [t nil]))
        ;; Whether the entry at o leaves before anything arrives: it or a
        ;; directory holding it (below the moved one) moves or goes.
        leaves? (fn [o base] (some #(and (plan/under? o %) (or (nil? base) (> (count %) (count base)))) sources))
        held? (fn [o base] (let [f (file root o)] (and (there? f) (not (leaves? o base)))))]
    (vec (concat
          (for [{:keys [op from path dir?]} ops
                :when (#{:move :delete} op)
                :let [p (or from path) f (file root p)]
                :when (or (not (there? f)) (not= (boolean dir?) (directory? f)))]
            {:msg (str "'" p "' changed on disk since the tree was drawn: gr draws it again")})
          (for [{:keys [op to path dir?]} ops
                :when (#{:move :create} op)
                :let [p (or to path)
                      [o base] (origin p)
                      blocker (first (filter #(and (held? % base) (not (directory? (file root %))))
                                             (take-while #(and (not= "" %) (not= base %)) (rest (iterate plan/parent-path o)))))]
                :when (or blocker
                          (and (held? o base)
                               ;; A directory a line asks for that is already there.
                               (not (and (= :create op) dir? (directory? (file root o))))))]
            {:msg (if blocker
                    (str "'" p "' would go under '" blocker "', a file")
                    (str "'" p "' already exists (it may be hidden): pick another name"))})))))

;; The Trash (freedesktop.org): files/NAME and info/NAME.trashinfo.

(defn trash-dir []
  (str (or (System/getenv "XDG_DATA_HOME") (str (System/getenv "HOME") "/.local/share")) "/Trash"))

(defn- url-path [s]
  (-> (java.net.URLEncoder/encode (str s) "UTF-8") (str/replace "+" "%20") (str/replace "%2F" "/")))

(defn- trash!
  "Moves f into the Trash at dir, recorded as from original (its path
  before this apply moved anything): [files-path info-path]. Throws when it
  cannot be renamed there (another filesystem): never a copy and rm."
  [^java.io.File f original dir]
  (let [files (java.io.File. (str dir "/files"))
        info (java.io.File. (str dir "/info"))
        _ (.mkdirs files)
        _ (.mkdirs info)
        name (.getName f)
        [tf ti] (some (fn [k]
                        (let [n (if (= 1 k) name (str name "." k))
                              tf (java.io.File. files n)
                              ti (java.io.File. info (str n ".trashinfo"))]
                          (when (and (not (there? tf)) (.createNewFile ti)) [tf ti])))
                      (range 1 10000))]
    (spit ti (str "[Trash Info]\nPath=" (url-path original)
                  "\nDeletionDate=" (subs (str (java.time.LocalDateTime/now)) 0 19) "\n"))
    (when-not (.renameTo f tf)
      (.delete ti)
      (throw (ex-info (str "cannot move " f " to the Trash at " dir " (another filesystem?)") {})))
    [(.getPath tf) (.getPath ti)]))

;; Applying: moves out to temporary names (deepest first), deletes to the
;; Trash, then every move in and create by depth (shallowest first), so a
;; directory is there before what goes in it and swaps need no order.

(defn- rename! [journal from to]
  (let [ff (java.io.File. (str from)) tf (java.io.File. (str to))]
    (when (there? tf) (throw (ex-info (str "'" to "' is in the way") {})))
    (when-not (.renameTo ff tf) (throw (ex-info (str "cannot move '" from "' to '" to "'") {})))
    (conj journal [:rename (str from) (str to)])))

(defn- resolve-path
  "Where absolute path p is now, after the journal's renames."
  [journal p]
  (reduce (fn [p [kind from to]]
            (if (and (= :rename kind) (plan/under? p from)) (str to (subs p (count from))) p))
          p journal))

(defn- ensure-dirs! [journal ^java.io.File d stop]
  (if (or (there? d) (= (.getPath d) stop))
    journal
    (let [j (ensure-dirs! journal (.getParentFile d) stop)]
      (when-not (.mkdir d) (throw (ex-info (str "cannot make directory '" d "'") {})))
      (conj j [:mkdir (.getPath d)]))))

(declare undo!)

(defn apply!
  "Runs ops (tern.tree.plan) under root: {:journal steps} when all ran, or
  {:error msg :journal []} after rolling back the steps that did. trash is
  the Trash directory."
  [root ops trash]
  (let [root (.getPath (java.io.File. (str root)))
        abs (fn [p] (.getPath (file root p)))
        nonce (str (System/currentTimeMillis) "-" (rand-int 100000))
        moves (map-indexed (fn [k m] (assoc m :tmp (str root "/.tern-tree-" nonce "-" k))) (filter #(= :move (:op %)) ops))
        deletes (filter #(= :delete (:op %)) ops)
        creates (filter #(= :create (:op %)) ops)
        j (volatile! [])]
    (try
      (doseq [{:keys [from tmp]} (sort-by #(- (plan/depth (:from %))) moves)]
        (vswap! j rename! (resolve-path @j (abs from)) tmp))
      (doseq [{:keys [path]} (sort-by #(- (plan/depth (:path %))) deletes)]
        (let [p (resolve-path @j (abs path))
              [tf ti] (trash! (java.io.File. p) (abs path) trash)]
          (vswap! j conj [:trash p tf ti])))
      (doseq [{:keys [op to tmp path dir?]} (sort-by #(plan/depth (or (:to %) (:path %))) (concat moves creates))]
        (let [f (file root (or to path))]
          (vswap! j ensure-dirs! (.getParentFile f) root)
          (cond (= :move op) (vswap! j rename! tmp (.getPath f))
                (and dir? (directory? f)) nil
                dir? (do (when-not (.mkdir f) (throw (ex-info (str "cannot make directory '" path "'") {})))
                         (vswap! j conj [:mkdir (.getPath f)]))
                :else (do (when-not (.createNewFile f) (throw (ex-info (str "'" path "' is in the way") {})))
                          (vswap! j conj [:touch (.getPath f)])))))
      {:journal @j}
      (catch Throwable e
        (let [{:keys [skipped]} (undo! @j)]
          {:error (str (ex-message e) (when (seq skipped) (str "; rollback left: " (str/join ", " skipped))))
           :journal []})))))

(defn undo!
  "Reverses a journal, last step first: moves back, Trash restored,
  created entries removed only while still empty. {:skipped [why ...]}."
  [journal]
  {:skipped
   (vec (keep (fn [[kind a b c]]
                (case kind
                  :rename (let [from (java.io.File. a) to (java.io.File. b)]
                            (cond (there? from) (str a " is back already")
                                  (not (.renameTo to from)) (str "cannot move " b " back to " a)))
                  :trash (let [p (java.io.File. a) tf (java.io.File. b)]
                           (cond (there? p) (str a " exists, so it stays in the Trash")
                                 (not (.renameTo tf p)) (str "cannot restore " a " from the Trash")
                                 :else (do (.delete (java.io.File. c)) nil)))
                  :mkdir (let [d (java.io.File. a)]
                           (when (and (there? d) (not (.delete d))) (str a " is not empty, so it stays")))
                  :touch (let [f (java.io.File. a)]
                           (cond (not (there? f)) nil
                                 (pos? (.length f)) (str a " has text now, so it stays")
                                 :else (do (.delete f) nil)))))
              (rseq (vec journal))))})
