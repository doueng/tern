(ns md-test
  "tern.varv.md: Markdown drawn as Org. Plain bb runs them:
  bb -cp src/clj test/varv/md_test.clj"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing run-tests]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [tern.varv.md :as md]))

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
                  [1 (gen/elements ["µs" "λ" "日本語" "👍" "/home/u/a.html" "https://x.org/p?q=1" "~/notes.org" "x:" "a|b" "(1)" "0.2-0.4"])]
                  [1 (gen/elements ["*" "**" "`" "~" "=" "_" "|" "[" "]" "(" ")" "#" "-" "\\" "<" ">" "!"])]]))

(def gen-text (gen/fmap #(str/join " " %) (gen/vector gen-word 1 14)))

(def gen-span
  (gen/one-of [gen-text
               (gen/fmap #(str "**" % "**") gen-text)
               (gen/fmap #(str "`" % "`") gen-text)
               (gen/fmap #(str "~~" % "~~") gen-text)
               (gen/fmap (fn [[t u]] (str "[" t "](" u ")")) (gen/tuple gen-text (gen/elements ["https://x.org/a" "/home/u/b.html" "rel/c"])))
               (gen/return "<https://x.org/auto>")]))

(def gen-line (gen/fmap #(str/join " " %) (gen/vector gen-span 1 5)))

(def gen-cell (gen/fmap #(str/replace % "|" "/") gen-line))

(def gen-block
  (gen/one-of
   [gen-line
    (gen/return "")
    (gen/fmap #(str "**" % ":**") gen-text)
    (gen/fmap (fn [[n t]] (str (apply str (repeat n "#")) " " t)) (gen/tuple (gen/choose 1 4) gen-text))
    (gen/fmap (fn [[ind b t]] (str (apply str (repeat ind " ")) b " " t)) (gen/tuple (gen/elements [0 2 4]) (gen/elements ["-" "*" "+" "1." "2)"]) gen-line))
    (gen/fmap (fn [[rows rule? n]]
                (let [row #(str "| " (str/join " | " %) " |")
                      rows (map #(take n %) rows)]
                  (str/join "\n" (cons (row (first rows)) (concat (when rule? [(row (repeat n "---"))]) (map row (rest rows)))))))
              (gen/tuple (gen/vector (gen/vector gen-cell 1 5) 1 5) gen/boolean (gen/choose 1 5)))
    (gen/fmap (fn [[lang body closed?]] (str "```" lang "\n" (str/join "\n" body) (when closed? "\n```")))
              (gen/tuple (gen/elements ["" "clojure" "bash" "result"]) (gen/vector gen-line 0 4) gen/boolean))
    (gen/return "---")
    (gen/fmap #(str "> " %) gen-line)]))

(def gen-message (gen/fmap #(str/join "\n" %) (gen/vector gen-block 1 12)))

(def gen-inbox
  (gen/fmap (fn [msgs]
              (vec (mapcat (fn [i [m details]]
                             (concat [(str "* WORKING T" i " a thread") (str "** a" i " Do it?") "   1. Yes" "*** Details"]
                                     (map #(str "    " %) (str/split-lines details))
                                     ["*** Answer" "    **mine**, not converted" (str "** Last message from W" i)]
                                     (map #(str "   " %) (str/split-lines m))))
                           (range) msgs)))
            (gen/vector (gen/tuple gen-message gen-message) 1 3)))

(defn words [lines] (frequencies (mapcat #(re-seq #"[\p{L}\p{N}]+" %) lines)))

(defn- ok-width?
  "Whether LINE fits COLS, or is a line wrap may leave wide: a heading, a
  frame's line, a table row, or one word or link too wide to break."
  [line cols]
  (or (<= (md/width line) cols)
      (re-find #"^\*|^ *\||^╭|^╰" line)
      (let [toks (md/tokens (str/triml line))]
        (or (= 1 (count toks))
            (some #(re-find #"^(?:#|\||```|~~~|>|╭|╰|[-*+]$|\d+[.)]$|\*\*)" %) (rest toks))))))

(def render-properties
  (prop/for-all [lines gen-inbox
                 cols (gen/elements [nil 30 60 100])]
    (let [out (md/render lines cols)
          in-frame (fn [ls] (set (mapcat (fn [[a b]] (range a (inc b)))
                                         (partition 2 (keep-indexed #(when (or (str/starts-with? %2 "╭─ ") (= "╰─" %2)) %1) ls)))))
          frame-lines (in-frame out)]
      (and ;; no word is lost
           (every? (fn [[w n]] (>= (get (words out) w 0) n)) (words lines))
           ;; drawing again changes nothing
           (= out (md/render out cols))
           ;; the outline's own headings stay, in order
           (= (filter #(re-matches #"\*+ (WORKING|a\d|Details|Answer|Last message).*" %) lines)
              (filter #(some #{%} lines) (filter #(re-matches #"\*+ (WORKING|a\d|Details|Answer|Last message).*" %) out)))
           ;; the person's answer is as written
           (some #{"    **mine**, not converted"} out)
           ;; no converted line reads as a heading unless made one
           (every? #(or (str/blank? %) (str/starts-with? % " ") (str/starts-with? % "*") (str/starts-with? % "╭─ ") (= % "╰─")) out)
           ;; inside a frame, every line is indented, so only ╰─ closes it
           (every? #(let [l (nth out %)] (or (str/starts-with? l "╭─ ") (= l "╰─") (str/blank? l) (str/starts-with? l "  "))) frame-lines)
           ;; lines fit the window but for what cannot break
           (or (nil? cols) (every? #(or (frame-lines %) (ok-width? (nth out %) cols)) (range (count out))))))))

(deftest render-property
  (let [r (tc/quick-check 300 render-properties {:seed 402 :max-size 40})]
    (is (:pass? r) (pr-str (-> r :shrunk :smallest)))))

(deftest long-messages-are-fast
  (let [msg (str/join "\n" (apply concat (repeat 40 w552)))
        lines (into ["* QUIET T1 x" "** Last message from W1"] (map #(str "   " %) (str/split-lines msg)))
        t0 (System/nanoTime)
        _ (md/render lines 100)
        ms (/ (- (System/nanoTime) t0) 1e6)
        t1 (System/nanoTime)
        _ (md/render lines 100)
        again (/ (- (System/nanoTime) t1) 1e6)]
    (println (format "render of %d lines: %.1f ms, again (cached) %.2f ms" (count lines) ms again))
    (is (< ms 1500))
    (is (< again 20))))

(let [{:keys [fail error]} (run-tests 'md-test)]
  (when-not (System/getProperty "md-test.repl") (System/exit (if (zero? (+ fail error)) 0 1))))
