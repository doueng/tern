;; Markdown, as Workers write it, drawn as Org: Tern's Org colouring, folds
;; and tables then read it (src/syntax/org.zig). Display only: varv keeps
;; the message as it was written. Plain functions of text, so plain bb tests
;; them (test/varv/md_test.clj).
;;
;; What changes:
;;   a line that is only **bold**   a heading one level below its section,
;;                                  its trailing colon dropped
;;   # Heading                      a heading, the shallowest one level down
;;   **bold** ~~strike~~            *bold* +strike+
;;   `code`                         ~code~ (=code= when it holds a ~), and a
;;                                  bare path or URL, which opens whole
;;   [text](url) <url> ![a](p.png)  [[url][text]], url, p.png
;;   pipe tables                    aligned Org tables, cells wrapped to fit
;;   ``` fences                     a frame (╭─ lang … ╰─), no #+begin_ line
;;   - and * lists                  - lists, long items wrapped under their text
;; Its own output comes back unchanged, so drawing it again is safe.
(ns tern.varv.md
  (:require [clojure.string :as str]))

;; Widths, in cells, as Tern draws them: a link shows only its description.

(defn- char-width [^long cp]
  (cond (or (<= 0x300 cp 0x36f) (<= 0x200b cp 0x200f) (<= 0xfe00 cp 0xfe0f) (<= 0x1f3fb cp 0x1f3ff)) 0
        (or (<= 0x1100 cp 0x115f) (<= 0x2e80 cp 0x303e) (<= 0x3041 cp 0xa4cf) (<= 0xac00 cp 0xd7a3)
            (<= 0xf900 cp 0xfaff) (<= 0xfe30 cp 0xfe4f) (<= 0xff00 cp 0xff60) (<= 0xffe0 cp 0xffe6)
            (<= 0x1f300 cp 0x1f64f) (<= 0x1f900 cp 0x1f9ff) (<= 0x20000 cp 0x3fffd)) 2
        :else 1))

(defn width
  "The cells S takes as drawn, an Org link as its description."
  [s]
  (let [s (str s)
        s (if (str/includes? s "[[")
            (-> s (str/replace #"\[\[([^\]]*)\]\[([^\]]*)\]\]" "$2") (str/replace #"\[\[([^\]]*)\]\]" "$1"))
            s)]
    (if-not (re-find #"[^\x00-\x7f]" s)
      (count s)
      (loop [i 0 w 0]
       (if (>= i (count s))
         w
         (let [cp (.codePointAt ^String s (int i))]
           (recur (+ i (Character/charCount cp)) (+ w (char-width cp)))))))))

(defn- spaces [n] (apply str (repeat n \space)))

(defn- lead [s] (count (re-find #"^ *" s)))

;; Inline: code spans, Org verbatim and links are kept from the rest.

(def ^:private pre-chars " \t-('\"{")
(def ^:private post-chars " \t-.,;:!?')}[\"\\")

(defn- boundary? [chars s i]
  (or (neg? i) (>= i (count s)) (str/includes? chars (str (.charAt ^String s i)))))

(def ^:private span-re
  ;; 1-2 a code span; Org ~code~ or =verbatim= (allowing the other delimiter inside); an Org link.
  #"(?<!`)(`+)(?!`)(.+?)(?<!`)\1(?!`)|(?<=^|[\s\-('\"{])(?:~(?:[^\s~/|]|[^\s~/|][^|~]*?[^\s|~])~|=(?:[^\s=/|]|[^\s=/|][^|=]*?[^\s|=])=)(?=$|[\s\-.,;:!?')}\[\"\\])|\[\[[^\]]*\](?:\[[^\]]*\])?\]")

(defn- code-span
  "Code span C (its content) found at [A Z) of S, as Org."
  [s a z raw c cell?]
  (let [c (if (re-matches #" .*\S.* " c) (subs c 1 (dec (count c))) c)]
    (cond (re-matches #"(?:/|~/|https?://)\S+" c) c
          (or (str/blank? c) (re-find #"^[\s/]|\s$|\|" c)
              (not (boundary? pre-chars s (dec a))) (not (boundary? post-chars s z)))
          raw
          (not (str/includes? c "~")) (str "~" c "~")
          (not (str/includes? c "=")) (str "=" c "=")
          :else raw)))

(defn- links-and-emphasis [s]
  (-> s
      (str/replace #"!\[([^\]\n]*)\]\(<?([^)\s>]+)>?(?:\s+\"[^\"]*\")?\)" "$2")
      (str/replace #"\[([^\]\n]*)\]\(<?([^)\s>\]]+)>?(?:\s+\"[^\"]*\")?\)"
                   (fn [[_ text url]] (if (or (str/blank? text) (= text url)) url (str "[[" url "][" text "]]"))))
      (str/replace #"<(https?://[^>\s]+)>" "$1")
      (str/replace #"\*\*(?=[^\s*])(.*?[^\s*])\*\*" "*$1*")
      (str/replace #"~~(?=\S)(.+?)(?<=\S)~~" "+$1+")))

(defn inline
  "Line S's Markdown spans as Org. CELL?: S is a table cell, where a code
  span holding | keeps its backticks, so the row still splits there."
  ([s] (inline s false))
  ([s cell?]
   (let [s (str/replace (str s) "\u0000" "")
         m (re-matcher span-re s)
         [text kept] (loop [at 0 out (StringBuilder.) kept []]
                       (if (.find m)
                         (let [a (.start m) z (.end m)
                               raw (.group m)
                               org (if (.group m 1) (code-span s a z raw (.group m 2) cell?) raw)]
                           (.append out (subs s at a))
                           (.append out (str "\u0000" (count kept) "\u0000"))
                           (recur z out (conj kept org)))
                         [(str (.append out (subs s at))) kept]))]
     (str/replace (links-and-emphasis text) #"\u0000(\d+)\u0000" (fn [[_ k]] (kept (parse-long k)))))))

;; Wrapping a line to COLS: never inside a word or a link, and never so a
;; new line starts with what would read as a heading, item, table or fence.

(defn- span-test
  "A test of whether index I of S lies inside a span inline keeps."
  [s]
  (let [m (re-matcher span-re s)
        spans (loop [out []] (if (.find m) (recur (conj out [(.start m) (.end m)])) out))]
    (if (empty? spans) (constantly false) (fn [i] (some (fn [[a z]] (< a i z)) spans)))))

(defn tokens
  "S's words, split at blanks outside code spans, verbatim and links."
  [s]
  (if-not (re-find span-re s)
    (vec (re-seq #"\S+" s))
    (let [inside (span-test s)]
     (loop [i 0 start nil out []]
      (cond (>= i (count s)) (if start (conj out (subs s start)) out)
            (and (Character/isWhitespace (.charAt ^String s i)) (not (inside i)))
            (recur (inc i) nil (if start (conj out (subs s start i)) out))
            :else (recur (inc i) (or start i) out))))))

(declare rule-re md-heading bold-line hrule? fence frame-open frame-close)

(defn- glue? [tok]
  (boolean (re-find #"^(?:#|\||```|~~~|>|╭|╰|[-*+]$|\d+[.)]$|\*\*|[-*_]{3,}$)" tok)))

(defn- block-prefix? [s]
  (let [t (str/trim s)]
    (or (str/blank? t)
        (hrule? t)
        (boolean (re-matches rule-re t))
        (boolean (fence t))
        (boolean (bold-line t))
        (boolean (md-heading t))
        (str/starts-with? t frame-open)
        (str/starts-with? t frame-close))))

(defn wrap
  "LINE as lines no wider than COLS, the rest under HANG cells."
  [line hang cols]
  (if (or (nil? cols) (<= (width line) cols))
    [line]
    (let [head (re-find #"^ *" line)
          toks (tokens (subs line (count head)))
          pad (spaces hang)]
      (loop [[t & more] (rest toks) cur (str head (first toks)) cw (width cur) out []]
        (if (nil? t)
          (conj out cur)
          (let [tw (width t)]
            (if (or (glue? t) (<= (+ cw 1 tw) cols) (block-prefix? cur))
              (recur more (str cur " " t) (+ cw 1 tw) out)
              (recur more (str pad t) (+ hang tw) (conj out cur)))))))))

;; Tables.

(def ^:private rule-re #"\s*\|?\s*:?-+:?\s*(?:[|+]\s*:?-+:?\s*)*\|?\s*")

(defn- row-cells
  "The cells of table row S, trimmed: | splits outside the spans inline
  keeps (code, verbatim, links) and after no backslash, so a cell's spans
  are the ones inline sees."
  [s]
  (let [s (str/trim s)
        s (if (str/starts-with? s "|") (subs s 1) s)
        s (if (and (str/ends-with? s "|") (not (str/ends-with? s "\\|"))) (subs s 0 (dec (count s))) s)
        inside (span-test s)]
    (loop [i 0 start 0 out []]
      (cond (>= i (count s)) (conj out (str/trim (subs s start)))
            (and (= \| (.charAt ^String s i)) (not (inside i)) (not (and (pos? i) (= \\ (.charAt ^String s (dec i))))))
            (recur (inc i) (inc i) (conj out (str/trim (subs s start i))))
            :else (recur (inc i) start out)))))

(defn- fit
  "Column widths for natural widths WS (at least MINS) so a table of them
  takes at most AVAIL cells: the widest columns give way first."
  [ws mins avail]
  (let [over (+ 1 (* 3 (count ws)))
        total #(+ over (reduce + %))]
    (if (or (nil? avail) (<= (total ws) avail) (> (total mins) avail))
      (if (and avail (> (total mins) avail) (> (total ws) avail)) (vec mins) (vec ws))
      (let [capped (fn [c] (mapv #(max %2 (min %1 c)) ws mins))]
        (loop [c (apply max ws)]
          (if (or (<= (total (capped c)) avail) (<= c 1)) (capped c) (recur (dec c))))))))

(defn- cell-lines [s w]
  (if (str/blank? s) [""] (mapv str/triml (wrap s 0 w))))

(defn table
  "Table ROWS (Markdown or Org, each a line) as aligned Org rows at INDENT,
  COLS cells wide at most when it can be: a cell too wide wraps onto more
  rows, its other cells blank, as Org writes a long cell."
  [rows indent cols]
  (let [parsed (mapv #(if (re-matches rule-re %) :rule (mapv (fn [c] (inline c true)) (row-cells %))) rows)
        n (apply max 1 (map count (remove #{:rule} parsed)))
        cells (mapv #(if (= :rule %) % (vec (take n (concat % (repeat ""))))) parsed)
        data (remove #{:rule} cells)
        nat (mapv (fn [k] (apply max 1 (map #(width (% k)) data))) (range n))
        mins (mapv (fn [k] (apply max 1 (for [r data t (tokens (r k))] (width t)))) (range n))
        caps (fit nat mins (some-> cols (- indent)))
        split (mapv #(if (= :rule %) % (let [ls (mapv cell-lines % caps) h (apply max (map count ls))]
                                         (vec (for [i (range h)] (mapv (fn [l] (get l i "")) ls)))))
                    cells)
        ws (mapv (fn [k] (apply max 1 (for [r split :when (not= :rule r) line r] (width (line k))))) (range n))
        pad (spaces indent)]
    (vec (mapcat (fn [r]
                   (if (= :rule r)
                     [(str pad "|" (str/join "+" (map #(apply str (repeat (+ 2 %) \-)) ws)) "|")]
                     (for [line r]
                       (str pad "| " (str/join " | " (map #(str %1 (spaces (- %2 (width %1)))) line ws)) " |"))))
                 split))))

;; Blocks.

(def frame-open
  "A frame's first line, then its label: fenced code, drawn as Tern's
  transcripts draw a tool call (tern.varv.view/frame, src/syntax/org.zig)."
  "╭─ ")
(def frame-close "The line that closes a frame." "╰─")

(defn- md-heading [s] (re-matches #" {0,3}(#{1,6})\s+(.*?)(?:\s+#+)?\s*" s))

(defn- bold-line
  "The title of S when it is only bold text, its trailing colon dropped."
  [s]
  (when-let [[_ t] (re-matches #" {0,3}\*\*([^*\s](?:.*?[^*\s])?)\*\*\s*:?\s*" s)]
    (when-not (str/includes? t "**")
      (let [t (str/trim (str/replace t #":\s*$" ""))] (when (seq t) t)))))

(defn- hrule? [s] (boolean (re-matches #" {0,3}([-*_])(?:\s*\1){2,}\s*" s)))

(defn- fence [s] (re-matches #"( *)(`{3,}|~{3,})\s*(.*?)\s*" s))

(defn- item [s] (re-matches #"( *)([-*+]|\d{1,9}[.)])(\s+)(.*)" s))

(defn- top-heading-depth
  "Minimum Markdown heading depth outside fenced code blocks and frames."
  [lines]
  (loop [i 0 best nil]
    (if (>= i (count lines))
      best
      (let [s (lines i)]
        (cond
          (str/starts-with? s frame-open)
          (let [end (or (some #(when (str/starts-with? (lines %) frame-close) %) (range (inc i) (count lines))) (count lines))]
            (recur (min (count lines) (inc end)) best))

          (fence s)
          (let [[_ _ marks _] (fence s)
                close? #(re-matches (re-pattern (str " *" (subs marks 0 1) "{" (count marks) ",}\\s*")) %)
                end (or (some #(when (close? (lines %)) %) (range (inc i) (count lines))) (count lines))]
            (recur (min (count lines) (inc end)) best))

          :else
          (if-let [[_ hashes _] (md-heading s)]
            (let [d (count hashes)]
              (recur (inc i) (if best (min best d) d)))
            (recur (inc i) best)))))))

(defn convert-items
  "Markdown TEXT (a string, or its lines) under a heading of LEVEL, as
  structured items [{:lines [org-lines...] :kind :code|:blank|:section|:prose ...}]
  so a doc view builds both its plain-text Org lines (wrapped to COLS when
  given) and its doc blocks in one pass without reparsing Org."
  [text {:keys [level cols] :or {level 1}}]
  (let [lines (vec (if (string? text) (str/split-lines text) text))
        top (top-heading-depth lines)]
    (loop [i 0 cur level md nil out []]
      (if (>= i (count lines))
        out
        (let [s (lines i)
              ind (spaces (inc cur))]
          (cond
            ;; A frame, ours: as it is.
            (str/starts-with? s frame-open)
            (let [end (or (some #(when (str/starts-with? (lines %) frame-close) %) (range (inc i) (count lines))) (count lines))
                  body (subvec lines (inc i) end)
                  out-lines (-> [s]
                                (into (map #(if (str/blank? %) "" (str ind (if (str/starts-with? % "  ") % (str "  " (str/triml %))))) body))
                                (conj frame-close))
                  raw-body (mapv #(if (str/starts-with? % "  ") (subs % 2) (str/triml %)) body)]
              (recur (min (count lines) (inc end)) cur md
                     (conj out {:lines out-lines :kind :code :s [(subs s (count frame-open)) (str/join "\n" raw-body)]})))

            (fence s)
            (let [[_ fi marks lang] (fence s)
                  close? #(re-matches (re-pattern (str " *" (subs marks 0 1) "{" (count marks) ",}\\s*")) %)
                  end (or (some #(when (close? (lines %)) %) (range (inc i) (count lines))) (count lines))
                  body (subvec lines (inc i) end)
                  drop-ind #(let [k (min (lead %) (count fi))] (subs % k))
                  label (case lang "" "code" "result" "code result" lang)
                  raw-body (mapv drop-ind body)
                  out-lines (-> [(str frame-open label)]
                                (into (map #(if (str/blank? %) "" (str ind "  " %)) raw-body))
                                (conj frame-close))]
              (recur (min (count lines) (inc end)) cur md
                     (conj out {:lines out-lines :kind :code :s [label (str/join "\n" raw-body)]})))

            (str/blank? s)
            (recur (inc i) cur md (conj out {:lines [""] :kind :blank}))

            (md-heading s)
            (let [[_ hashes title] (md-heading s)
                  lv (+ level 1 (- (count hashes) top))
                  t (inline title)]
              (recur (inc i) lv lv (conj out {:lines [(str (apply str (repeat lv \*)) " " t)]
                                              :kind :section :level lv :s [t ""]})))

            (bold-line s)
            (let [lv (if md (inc md) (inc level))
                  t (inline (bold-line s))]
              (recur (inc i) lv md (conj out {:lines [(str (apply str (repeat lv \*)) " " t)]
                                              :kind :section :level lv :s [t ""]})))

            (hrule? s)
            (recur (inc i) cur md (conj out {:lines [(str ind "-----")] :kind :prose :indent 0 :s ["-----" ""]}))

            (str/starts-with? (str/triml s) "|")
            (let [end (or (some #(when-not (str/starts-with? (str/triml (lines %)) "|") %) (range i (count lines))) (count lines))
                  rows (subvec lines i end)]
              (if (some #(re-matches rule-re %) rows)
                (let [trows (table rows (inc cur) cols)]
                  (recur end cur md (into out (map (fn [r] {:lines [r] :kind :prose :indent 0 :s [(str/trim r) ""]}) trows))))
                (recur end cur md
                       (into out (map (fn [r]
                                        (let [t (inline r)
                                              ls (wrap (str ind t) (+ (inc cur) (lead r)) cols)]
                                          {:lines ls :kind :prose :indent (lead r) :s [(str/trim t) ""]}))
                                      rows)))))

            (item s)
            (let [[_ sp bullet _ body] (item s)
                  bullet (if (#{"*" "+"} bullet) "-" bullet)
                  b (inline body)
                  line (str ind sp bullet " " b)
                  ls (wrap line (+ (inc cur) (count sp) (count bullet) 1) cols)]
              (recur (inc i) cur md (conj out {:lines ls :kind :prose :indent (count sp) :s [b (str bullet " ")]})))

            :else
            (let [t (inline s)
                  ls (wrap (str ind t) (+ (inc cur) (lead s)) cols)
                  sp (lead s)
                  trimmed (str/trim t)
                  prev (peek out)
                  joins (and prev (= :prose (:kind prev)) (= "" (second (:s prev)))
                             (= sp (:indent prev))
                             (not (str/starts-with? trimmed "|"))
                             (not (str/starts-with? (first (:s prev)) "|")))]
              (if joins
                (recur (inc i) cur md
                       (conj (pop out) (-> prev (update :lines into ls) (update-in [:s 0] #(str % " " trimmed)))))
                (recur (inc i) cur md (conj out {:lines ls :kind :prose :indent sp :s [trimmed ""]}))))))))))

(defn convert
  "Markdown TEXT (a string, or its lines) under a heading of LEVEL, as Org
  lines: its body indented LEVEL+1, under a subheading one more; lines
  wrapped to COLS cells when given."
  [text opts]
  (vec (mapcat :lines (convert-items text opts))))

;; The Inbox: the bodies under some headings, and every heading under those.

(defn heading [line] (when-let [[_ stars title] (re-matches #"(\*+) (.*)" line)] [(count stars) title]))

(defn worker-text?
  "Whether a heading titled TITLE holds a Worker's Markdown: a Last
  message, or an ask's Details."
  [title]
  (or (str/starts-with? title "Last message") (= "Details" title)))

(defn- frame-line? [s] (or (str/starts-with? s frame-open) (str/starts-with? s frame-close)))

(defn- dedent
  "BODY, lines under a heading, less the indent K varv gave them (and
  convert gives them back)."
  [body k]
  (mapv #(if (frame-line? %) % (subs % (min k (lead %)))) body))

(def ^:private memo-limit 4096)

(defonce ^:private memo (atom {}))

(defn- convert-body [body level cols]
  (let [k [body level cols]]
    (or (@memo k)
        (let [v (convert (dedent body (inc level)) {:level level :cols cols})]
          (swap! memo (fn [m]
                        (let [m (if (>= (count m) memo-limit)
                                  (let [same-width (into {} (filter #(= cols (nth (key %) 2))) m)]
                                    (if (< (count same-width) memo-limit)
                                      same-width
                                      (into {} (drop (quot memo-limit 2) m))))
                                  m)]
                          (assoc m k v))))
          v))))

(defn render
  "Inbox LINES (varv's Org outline) with the text under the headings
  WORKER-TEXT? picks as Org (convert), lines wrapped to COLS cells when
  given. Each body converts once per width."
  ([lines] (render lines nil))
  ([lines cols]
   (let [lines (vec lines)
         n (count lines)]
     (loop [i 0 root nil out (transient [])]
       (if (>= i n)
         (persistent! out)
         (let [[lv title :as h] (heading (lines i))
               root (cond (nil? h) root
                          (and root (> lv root)) root
                          (worker-text? title) lv
                          :else nil)
               end (or (some #(when (heading (lines %)) %) (range (inc i) n)) n)
               out (conj! out (lines i))]
           (if (and h root (> end (inc i)))
             (recur end root (reduce conj! out (convert-body (subvec lines (inc i) end) lv cols)))
             (recur (inc i) root out))))))))
