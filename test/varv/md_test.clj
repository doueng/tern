(ns md-test
  "tern.varv.md: Markdown drawn as Org. Plain snabb runs them:
  snabb -cp src/clj test/varv/md_test.clj"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing run-tests]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [tern.varv.md :as md]))

(defn- prop-seed [default]
  (or (some-> (System/getenv "PROP_SEED") parse-long)
      (some-> (System/getenv "TERN_TEST_SEED") parse-long)
      default))

(defn- prop-trials [n]
  (* n (max 1 (or (some-> (System/getenv "TERN_PBT_SCALE") parse-long) 1))))

(defn- holds? [n prop default-seed & [opts]]
  (let [s (prop-seed default-seed)
        r (tc/quick-check (prop-trials n) prop (merge {:seed s} opts))]
    (is (:pass? r)
        (str "seed=" (:seed r)
             " shrunk=" (pr-str (get-in r [:shrunk :smallest]))
             " replay: PROP_SEED=" (:seed r) " snabb -cp src/clj test/varv/md_test.clj"))))

;; The message that asked for this (T402), as W552 wrote it, with a link and
;; a path added: test/varv/w552.md, which the e2e shows in Tern too.
(def w552 (str/split-lines (slurp "test/varv/w552.md")))

(def inbox
  (into ["* QUIET T401 skal widths  done · 1h" "  W552 done" "** Last message from W552"]
        (map #(str "   " %) w552)))

(deftest the-message-that-asked
  (let [out (md/render inbox 80)]
    (testing "a bold-only paragraph is a heading one level down, its colon gone"
      (is (some #{"*** Speed, from skal's new bench (snabb ReleaseSafe, one P-core, 0 allocations in every hot case)"} out))
      (is (some #{"*** What changed"} out)))
    (testing "the table is aligned Org, no wider than the window, its rule |---+---|"
      (let [rows (filter #(str/starts-with? (str/triml %) "|") out)]
        (is (= 1 (count (filter #(re-matches #" *\|-[-+]*\|" %) rows))))
        (is (re-matches #" *\|(-+\+){3}-+\|" (some #(when (str/includes? % "-+-") %) rows)))
        (is (apply = (map md/width rows)))
        (is (every? #(<= (md/width %) 80) rows))))
    (testing "inline: bold, code, paths bare, links"
      (let [s (str/join "\n" (remove #(str/starts-with? % "*") out))]
        (is (str/includes? s "- *Width table:* ~test/ghostty_width.py~ asks"))
        (is (str/includes? s "[[https://example.com/bench][the bench]]"))
        (is (str/includes? s " /home/u/skal/docs/width.html "))
        (is (not (str/includes? s "**")))
        (is (not (str/includes? s "`")))))
    (testing "long items wrap under their text"
      (let [i (.indexOf out (some #(when (str/includes? % "Width table") %) out))]
        (is (str/starts-with? (nth out (inc i)) "      "))
        (is (every? #(<= (md/width %) 80) (remove #(str/starts-with? % "*") out)))))
    (is (= out (md/render out 80)) "drawing it again changes nothing")
    (is (= (take 3 out) (take 3 inbox)) "the outline's own lines stay")))

(deftest pieces
  (is (= "~a **b** c~ and *d*" (md/inline "`a **b** c` and **d**")))
  (is (= "=a~b=" (md/inline "`a~b`")))
  (is (= "https://x.org/a b" (md/inline "<https://x.org/a> b")))
  (is (= "see /a/b.png" (md/inline "see ![pic](/a/b.png)")))
  (is (= "+gone+" (md/inline "~~gone~~")))
  (is (= ["╭─ bash" "    ls -l" "╰─"] (md/convert "```bash\nls -l\n```" {:level 1})))
  (is (= ["╭─ bash" "    # comment" "╰─" "** Real Heading"]
         (md/convert "```bash\n# comment\n```\n## Real Heading" {:level 1}))
      "# headings inside fenced blocks must not poison top heading depth")
  (is (= ["╭─ code" "    never closed" "╰─"] (md/convert "```\nnever closed" {:level 1})) "an open fence runs to the end")
  (is (= ["** Top" "*** Sub" "    text"] (md/convert "## Top\n### Sub\ntext" {:level 1})))
  (is (= ["** Top" "*** Label"] (md/convert "# Top\n**Label:**" {:level 1})) "a label under a heading nests in it")
  (is (= ["  - a" "    - b" "  1. c"] (md/convert "* a\n  + b\n1. c" {:level 1})))
  (is (= ["  | not | a table"] (md/convert "| not | a table" {:level 1})) "no rule, no table")
  (is (= 2 (md/width "日")))
  (is (= 4 (md/width "[[https://x][docs]]"))))

;; Properties over Markdown as Workers write it, and as they get it wrong.

(def gen-word
  (gen/frequency [[6 (gen/fmap str/join (gen/vector gen/char-alphanumeric 1 8))]
                  [1 (gen/elements ["µs" "λ" "日本語" "👍" "/home/u/a.html" "https://x.org/p?q=1" "~/notes.org" "x:" "a|b" "(1)" "0.2-0.4" "foo\tbar"])]
                  [1 (gen/elements ["*" "**" "***" "`" "~" "~~~" "=" "_" "|" "[" "]" "(" ")" "#" "-" "\\" "<" ">" "!"])]]))

(def gen-text (gen/fmap #(str/join " " %) (gen/vector gen-word 1 12)))

(def gen-span
  (gen/one-of [gen-text
               (gen/fmap #(str "**" % "**") gen-text)
               (gen/fmap #(str "`" % "`") gen-text)
               (gen/fmap #(str "~~" % "~~") gen-text)
               (gen/fmap (fn [[t u]] (str "[" t "](" u ")")) (gen/tuple gen-text (gen/elements ["https://x.org/a" "/home/u/b.html" "rel/c"])))
               (gen/fmap (fn [[t u]] (str "![" t "](" u ")")) (gen/tuple (gen/elements ["" "pic" "shot"]) (gen/elements ["/a/img.png" "https://x.org/i.png"])))
               (gen/return "<https://x.org/auto>")]))

(def gen-line (gen/fmap #(str/join " " %) (gen/vector gen-span 1 4)))

(def gen-cell (gen/fmap #(str/replace % "|" "/") gen-line))

(def gen-block
  (gen/one-of
   [gen-line
    (gen/return "")
    (gen/fmap #(str "**" % ":**") gen-text)
    (gen/fmap (fn [[n t]] (str (apply str (repeat n "#")) " " t)) (gen/tuple (gen/choose 1 6) gen-text))
    (gen/fmap (fn [[ind b t]] (str (apply str (repeat ind " ")) b " " t)) (gen/tuple (gen/elements [0 2 4]) (gen/elements ["-" "*" "+" "1." "2)"]) gen-line))
    (gen/fmap (fn [[rows rule? n]]
                (let [row #(str "| " (str/join " | " %) " |")
                      rows (map #(take n %) rows)]
                  (str/join "\n" (cons (row (first rows)) (concat (when rule? [(row (repeat n "---"))]) (map row (rest rows)))))))
              (gen/tuple (gen/vector (gen/vector gen-cell 1 4) 1 4) gen/boolean (gen/choose 1 4)))
    (gen/fmap (fn [[marks lang body closed?]]
                (str marks lang "\n" (str/join "\n" body) (when closed? (str "\n" marks))))
              (gen/tuple (gen/elements ["```" "~~~"])
                         (gen/elements ["" "clojure" "bash" "result"])
                         (gen/vector (gen/one-of [gen-line (gen/return "# comment inside fence")]) 0 4)
                         gen/boolean))
    (gen/elements ["---" "***" "___"])
    (gen/fmap #(str "> " %) gen-line)]))

(def gen-message (gen/fmap #(str/join "\n" %) (gen/vector gen-block 1 10)))

;; Structured inbox: tracks exact non-worker lines so we verify EVERY non-worker line stays verbatim.
(def gen-inbox-data
  (gen/fmap (fn [msgs]
              (let [parts (map-indexed
                           (fn [i [m details]]
                             (let [non-worker [(str "* WORKING T" i " a thread")
                                               (str "** a" i " Do it?")
                                               "   1. Yes"
                                               "*** Details"]
                                   det-lines (mapv #(str "    " %) (str/split-lines details))
                                   mid-non-worker ["*** Answer"
                                                   (str "    **mine-" i "**, not converted")
                                                   (str "** Last message from W" i)]
                                   msg-lines (mapv #(str "   " %) (str/split-lines m))]
                               {:lines (vec (concat non-worker det-lines mid-non-worker msg-lines))
                                :non-worker (vec (concat non-worker mid-non-worker))}))
                           msgs)]
                {:lines (vec (mapcat :lines parts))
                 :non-worker (vec (mapcat :non-worker parts))}))
            (gen/vector (gen/tuple gen-message gen-message) 1 3)))

(def gen-cols (gen/elements [nil 12 20 30 60 100]))

(defn words [lines] (frequencies (mapcat #(re-seq #"[\p{L}\p{N}]+" %) lines)))

(defn- unbreakable-boundary?
  "True only when wrapping right before TOK with prefix CUR is forbidden by md/wrap's rules."
  [cur tok]
  (let [trimmed (str/trim cur)]
    (or (boolean (re-find #"^(?:#|\||```|~~~|>|╭|╰|[-*+]$|\d+[.)]$|\*\*|[-*_]{3,}$)" tok))
        (str/blank? trimmed)
        (boolean (re-matches #" {0,3}([-*_])(?:\s*\1){2,}\s*" trimmed))
        (boolean (re-matches #"\s*\|?\s*:?-+:?\s*(?:[|+]\s*:?-+:?\s*)*\|?\s*" trimmed))
        (boolean (re-matches #"( *)(`{3,}|~{3,})\s*(.*?)\s*" trimmed))
        (boolean (re-matches #" {0,3}\*\*([^*\s](?:.*?[^*\s])?)\*\*\s*:?\s*" trimmed))
        (boolean (re-matches #" {0,3}(#{1,6})\s+(.*?)(?:\s+#+)?\s*" trimmed))
        (str/starts-with? trimmed md/frame-open)
        (str/starts-with? trimmed md/frame-close))))

(defn- ok-width?
  "Tightened width oracle (no blanket glue escape hatch): if LINE exceeds COLS
  (and is not a heading, table row, or frame delimiter), every token that pushes
  the line past COLS must sit on an unbreakable boundary."
  [line cols]
  (or (<= (md/width line) cols)
      (re-find #"^\*|^ *\||^╭|^╰" line)
      (let [head (re-find #"^ *" line)
            toks (md/tokens (subs line (count head)))]
        (if (<= (count toks) 1)
          true
          (loop [[t & more] (rest toks) cur (str head (first toks)) cw (md/width cur)]
            (if (nil? t)
              true
              (let [tw (md/width t)
                    nw (+ cw 1 tw)]
                (if (and (> nw cols) (not (unbreakable-boundary? cur t)))
                  false
                  (recur more (str cur " " t) nw)))))))))

(defn- in-frame-indices [ls]
  (set (mapcat (fn [[a b]] (range a (inc b)))
               (partition 2 (keep-indexed #(when (or (str/starts-with? %2 "╭─ ") (= "╰─" %2)) %1) ls)))))

;; 1. Idempotence property: rendering twice produces identical output.
(def render-idempotence-prop
  (prop/for-all [{:keys [lines]} gen-inbox-data
                 cols gen-cols]
    (let [out (md/render lines cols)]
      (= out (md/render out cols)))))

;; 2. Non-worker preservation + exact word conservation (no words lost or invented).
;; Uses a clean message without image alt drops or synthetic empty-fence labels for exact =.
(def gen-clean-block
  (gen/one-of
   [(gen/fmap #(str/join " " %) (gen/vector (gen/fmap str/join (gen/vector gen/char-alphanumeric 1 8)) 1 10))
    (gen/fmap #(str "**" % ":**") (gen/fmap #(str/join " " %) (gen/vector (gen/fmap str/join (gen/vector gen/char-alphanumeric 1 6)) 1 5)))
    (gen/fmap (fn [[n w]] (str (apply str (repeat n "#")) " " w))
              (gen/tuple (gen/choose 1 6) (gen/fmap str/join (gen/vector gen/char-alphanumeric 1 8))))
    (gen/fmap (fn [[lang body]] (str "```" lang "\n" (str/join "\n" body) "\n```"))
              (gen/tuple (gen/elements ["clojure" "bash"])
                         (gen/vector (gen/fmap str/join (gen/vector gen/char-alphanumeric 1 8)) 1 3)))]))

(def gen-clean-inbox
  (gen/fmap (fn [blocks]
              (let [m (str/join "\n" blocks)
                    non-worker ["* WORKING T0 t" "** a0 Q?" "   1. Yes" "*** Answer" "    **mine**, not converted" "** Last message from W0"]]
                {:lines (into non-worker (map #(str "   " %) (str/split-lines m)))
                 :non-worker non-worker}))
            (gen/vector gen-clean-block 1 8)))

(def render-exact-words-and-non-worker-prop
  (prop/for-all [{:keys [lines non-worker]} gen-clean-inbox
                 cols gen-cols]
    (let [out (md/render lines cols)]
      (and ;; exact word multiplicity conservation (=, not >=)
           (= (words lines) (words out))
           ;; every non-worker line appears verbatim at the top before the worker body
           (= non-worker (vec (take (count non-worker) out)))))))

(def render-non-worker-lines-verbatim-prop
  (prop/for-all [{:keys [lines non-worker]} gen-inbox-data
                 cols gen-cols]
    (let [out (md/render lines cols)
          kept-in-order (loop [want non-worker rest-out out]
                          (cond (empty? want) true
                                (empty? rest-out) false
                                (= (first want) (first rest-out)) (recur (rest want) (rest rest-out))
                                :else (recur want (rest rest-out))))]
      kept-in-order)))

;; 3. Structural invariants + tightened width compliance (no blanket glue escape hatch).
(def render-structure-and-width-prop
  (prop/for-all [{:keys [lines non-worker]} gen-inbox-data
                 cols gen-cols]
    (let [out (md/render lines cols)
          frame-lines (in-frame-indices out)
          non-worker-set (set non-worker)]
      (and ;; no converted line reads as a heading unless made one
           (every? #(or (str/blank? %) (str/starts-with? % " ") (str/starts-with? % "*") (str/starts-with? % "╭─ ") (= % "╰─")) out)
           ;; inside a frame, every line is indented, so only ╰─ closes it
           (every? #(let [l (nth out %)] (or (str/starts-with? l "╭─ ") (= l "╰─") (str/blank? l) (str/starts-with? l "  "))) frame-lines)
           ;; tightened width compliance on converted worker lines
           (or (nil? cols)
               (every? #(let [l (nth out %)]
                          (or (frame-lines %) (non-worker-set l) (ok-width? l cols)))
                       (range (count out))))))))

;; 4. Fenced # headings never shift real headings' Org level.
(def fenced-hash-depth-prop
  (prop/for-all [fence-marks (gen/elements ["```" "~~~"])
                 real-depth (gen/choose 2 6)
                 fake-depth (gen/choose 1 2)
                 title (gen/not-empty gen/string-alphanumeric)]
    (let [src (str fence-marks "bash\n"
                   (apply str (repeat fake-depth "#")) " not a heading\n"
                   fence-marks "\n"
                   (apply str (repeat real-depth "#")) " " title)
          out (md/convert src {:level 1})]
      (= (str "** " title) (last out)))))

(deftest render-idempotence-property
  (holds? 250 render-idempotence-prop 402 {:max-size 35}))

(deftest render-words-and-non-worker-property
  (holds? 200 render-exact-words-and-non-worker-prop 403 {:max-size 35})
  (holds? 200 render-non-worker-lines-verbatim-prop 404 {:max-size 35}))

(deftest render-structure-and-width-property
  (holds? 250 render-structure-and-width-prop 405 {:max-size 35}))

(deftest fenced-hash-does-not-poison-heading-depth
  (holds? 100 fenced-hash-depth-prop 406))

(deftest long-messages-cached-consistently
  (let [msg (str/join "\n" (apply concat (repeat 40 w552)))
        lines (into ["* QUIET T1 x" "** Last message from W1"] (map #(str "   " %) (str/split-lines msg)))
        out1 (md/render lines 100)
        out2 (md/render lines 100)]
    (is (= out1 out2) "cached render returns identical lines")
    (is (= out1 (md/render out1 100)) "large message render is idempotent")))

(deftest memo-does-not-thrash-over-600-threads
  (let [lines (vec (mapcat (fn [i]
                             [(str "* QUIET T" i " thread " i)
                              "** Last message from W1"
                              (str "   Report **#" i "** with `code-" i "`")])
                           (range 600)))
        out1 (md/render lines 100)
        cache-after-1 (count @@#'md/memo)
        out2 (md/render lines 100)]
    (is (= out1 out2))
    (is (>= cache-after-1 600) "cache holds >512 bodies without wiping itself")))

(let [{:keys [fail error]} (run-tests 'md-test)]
  (when-not (System/getProperty "md-test.repl") (System/exit (if (zero? (+ fail error)) 0 1))))
