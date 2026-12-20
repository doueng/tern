;; tern.lscolors against GNU ls itself: random directories of files,
;; executables, setuid and setgid files, directories (sticky, other-writable),
;; links (to files, to directories, orphans) and fifos, named with random
;; suffixes in random case, listed under a random LS_COLORS (GNU's default,
;; empty, or random kinds and suffixes, some differing only in case or
;; given twice). The property: for every name, the code tern.lscolors/code
;; gives the entry tern.lscolors/entry reads is the code `ls --color=always`
;; prints it in. test/screen.clj filecolor checks the shade each hue draws in.
;;   snabb -cp src/clj test/lscolors_test.clj [trials] [seed]
(require '[clojure.string :as str]
         '[clojure.test.check :as tc]
         '[clojure.test.check.generators :as gen]
         '[clojure.test.check.properties :as prop]
         '[babashka.fs :as fs]
         '[babashka.process :as process]
         '[tern.lscolors :as ls])

(def kinds [:file :exec :setuid :setgid :dir :sticky-dir :ow-dir :sticky-ow-dir :link-file :link-dir :orphan :fifo])

(def stems ["a" "b c" "x.y" "café" "tar" ""])
(def suffixes [".tar" ".TAR" ".tar.gz" ".gz" ".png" ".Png" "~" "#" ".c" ".md" ""])

;; Suffixes that interact: one ends another, or they differ only in case.
(def families [[".gz" ".tar.gz" ".tar" ""] [".png" ".Png" ".PNG" ""] ["~" "#" ".c" ".md" ""] suffixes])

(defn gen-entry [pool]
  (gen/let [stem (gen/elements stems)
            sfx (gen/elements pool)
            upper? gen/boolean
            kind (gen/elements kinds)]
    {:name (let [n (str stem sfx)] (if upper? (str/upper-case n) n)) :kind kind}))

(def gen-code
  (gen/one-of [(gen/elements ["01;34" "01;36" "00;90" "01;31" "40;31;01" "30;42" "00" "0" "38;5;208" "38;2;10;20;30" "1" "02"])
               (gen/fmap #(str/join ";" %) (gen/vector (gen/choose 0 97) 1 3))]))

(defn gen-ls-colors [pool]
  (gen/one-of
   [(gen/return nil)
    (gen/return "")
    (gen/let [ks (gen/vector (gen/tuple (gen/elements ["di" "ln" "or" "ex" "fi" "pi" "su" "sg" "st" "ow" "tw"]) gen-code) 0 8)
              ss (gen/vector (gen/tuple (gen/elements pool) gen-code) 0 8)]
      (str/join ":" (concat (for [[k c] ks] (str k "=" c))
                            (for [[s c] ss :when (seq s)] (str "*" s "=" c)))))]))

(def stats (atom {}))

(defn make! [dir {:keys [name kind]}]
  (let [p (str dir "/" name)
        sh (fn [& args] @(process/process (vec args) {:out :string :err :string}))]
    (case kind
      :file (spit p "")
      :exec (do (spit p "") (sh "chmod" "755" p))
      :setuid (do (spit p "") (sh "chmod" "4644" p))
      :setgid (do (spit p "") (sh "chmod" "2644" p))
      :dir (fs/create-dirs p)
      :sticky-dir (do (fs/create-dirs p) (sh "chmod" "1755" p))
      :ow-dir (do (fs/create-dirs p) (sh "chmod" "757" p))
      :sticky-ow-dir (do (fs/create-dirs p) (sh "chmod" "1777" p))
      :link-file (do (spit (str dir "/.target") "") (sh "ln" "-s" ".target" p))
      :link-dir (do (fs/create-dirs (str dir "/.tdir")) (sh "ln" "-s" ".tdir" p))
      :orphan (sh "ln" "-s" "no such target" p)
      :fifo (sh "mkfifo" p))))

(defn gnu-codes
  "name -> the SGR code GNU ls prints it in (nil for none), over dir."
  [dir ls-colors]
  ;; Unset or empty, tern.lscolors takes dircolors' database, not ls's
  ;; built-in table (no suffixes): GNU ls is asked with that database
  ;; spelled out.
  (let [env (assoc (into {} (System/getenv)) "LS_COLORS" (if (str/blank? ls-colors) ls/gnu-default ls-colors))
        {:keys [out]} @(process/process ["ls" "--color=always" "-1" "-U" "-A" "--quoting-style=literal"]
                                        {:dir dir :env env :out :string :err :string})]
    (into {} (for [line (str/split-lines (str/replace out #"\u001b\[K" ""))
                   :let [line (str/replace line #"^(\u001b\[0?m)+" "")
                         [_ code name] (re-matches #"\u001b\[([0-9;]*)m(.*)\u001b\[0?m" line)]]
               (if name
                 [name (when-not (re-matches #"0*" code) code)]
                 ;; A code of 0 prints as a reset, which the line lost above.
                 [(str/replace line #"\u001b\[0?m$" "") nil])))))

(def prop-gnu
  ;; Swarm: each trial draws names and LS_COLORS suffixes from a small pool
  ;; of its own, so names often end with suffixes the table names, and
  ;; two suffixes that overlap (.gz, .tar.gz) or differ only in case meet.
  (prop/for-all [[ls-colors entries] (gen/bind (gen/elements families)
                                               (fn [pool] (gen/tuple (gen-ls-colors pool) (gen/vector (gen-entry pool) 1 10))))]
    (let [dir (str (fs/create-temp-dir {:prefix "tern-lscolors"}))
          entries (vals (into {} (for [e entries :when (seq (:name e))] [(:name e) e])))]
      (try
        (doseq [e entries] (make! dir e))
        (let [gnu (gnu-codes dir ls-colors)
              tbl (ls/table ls-colors)
              ours (into {} (for [{:keys [name]} entries] [name (ls/code tbl (ls/entry (str dir "/" name) name))]))]
          (doseq [{:keys [kind]} entries] (swap! stats update kind (fnil inc 0)))
          (when (some some? (vals ours)) (swap! stats update :colored (fnil inc 0)))
          (when (some #(re-find #"[A-Z]" %) (keys ours)) (swap! stats update :upper (fnil inc 0)))
          ;; The suffix rules the oracle must have judged: two suffixes one
          ;; name ends with (the later wins), two differing only in case.
          (let [s (str ls-colors)]
            (when (and (str/includes? s "*.gz=") (str/includes? s "*.tar.gz=")
                       (some #(str/ends-with? (str/lower-case %) ".tar.gz") (keys ours)))
              (swap! stats update :overlap (fnil inc 0)))
            (when (and (str/includes? s "*.png=") (str/includes? s "*.Png="))
              (swap! stats update :case-pair (fnil inc 0))))
          (or (= (select-keys gnu (keys ours)) ours)
              (do (println "LS_COLORS" (pr-str ls-colors) "gnu" (pr-str (select-keys gnu (keys ours))) "ours" (pr-str ours)) false)))
        (finally (fs/delete-tree dir))))))

(let [n (or (some-> (first *command-line-args*) parse-long) 200)
      seed (or (some-> (second *command-line-args*) parse-long)
               (some-> (System/getenv "TERN_TEST_SEED") parse-long)
               643)
      r (tc/quick-check n prop-gnu :seed seed)]
  (println "lscolors vs GNU ls:" (pr-str (select-keys r [:pass? :num-tests :seed])) (pr-str @stats))
  (when-not (:pass? r)
    (println "FAIL shrunk:" (pr-str (get-in r [:shrunk :smallest]))
             "replay: snabb -cp src/clj test/lscolors_test.clj" n (:seed r))
    (System/exit 1))
  ;; Every kind and a coloured, upper-case listing must have been tried, so
  ;; no branch of the oracle comparison passes vacuously.
  (when (>= n 50)
    (doseq [k (concat kinds [:colored :upper :overlap :case-pair])]
      (when-not (pos? (get @stats k 0))
        (println "FAIL: reach minimum not met for" k (pr-str @stats))
        (System/exit 1))))
  (println "lscolors properties pass"))
