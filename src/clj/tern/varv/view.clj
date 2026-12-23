;; The varv frontend's views as data: plain functions of text and maps, with
;; no editor in them, so plain bb tests them and Tern draws what they return
;; (test/varv/view_test.clj).
(ns tern.varv.view
  (:require [clojure.string :as str]
            [tern.varv.md :as md]))

;; Org outlines: varv's Inbox text, folded by heading.

(defn heading
  "The level and title of an org heading line, or nil."
  [line]
  (when-let [[_ stars title] (re-matches #"(\*+) (.*)" line)]
    [(count stars) title]))

(defn heading-name
  "The part of a heading that names it in its parent: a thread's or ask's
  or follow-up's id, else its words (Details, Answer, Last message, History)."
  [level title]
  (let [words (str/split title #" ")]
    (cond (and (= 1 level) (re-matches #"[A-Z-]+" (first words)) (second words)) (second words)
          (re-matches #"[af]\d+" (first words)) (first words)
          (str/starts-with? title "Last message") "Last message"
          (= 2 level) (first (str/split title #" {2,}"))
          :else title)))

(defn- outline*
  [lines]
  (let [lines (vec lines)
        hs (loop [i 0 stack [] out []]
             (if (= i (count lines))
               out
               (if-let [[level title] (heading (lines i))]
                 (let [stack (conj (vec (take-while #(< (:level %) level) stack))
                                   {:level level :name (heading-name level title)})]
                   (recur (inc i) stack (conj out {:line i :level level :key (str/join "/" (map :name stack))})))
                 (recur (inc i) stack out))))]
    (vec (for [[k h] (map-indexed vector hs)]
           (assoc h :end (or (some #(when (<= (:level %) (:level h)) (:line %)) (subvec hs (inc k)))
                             (count lines)))))))

(def ^:private outlines
  ;; The last few outlines used, by the identity of their lines: the Inbox's
  ;; 10,000 lines take tens of ms to outline, and subtree, key-at,
  ;; fold-view and default-folds ask for the same ones on each key and tick.
  (atom []))

(defn outline
  "Each heading of LINES as {:line :level :key :end}: KEY is the path of
  names from the top (\"T12/a3/Details\"), END the line after its subtree."
  [lines]
  (let [o (or (some (fn [[ls o]] (when (identical? ls lines) o)) @outlines) (outline* lines))]
    ;; Most recently used first, so the Inbox's own stays while each
    ;; thread drawn brings a small one.
    (swap! outlines (fn [os] (into [[lines o]] (take 7) (remove #(identical? lines (first %)) os))))
    o))

(defn fold-view
  "LINES with the subtrees of the headings whose keys are in FOLDED hidden:
  {:lines the visible lines, :src the source line of each}. A folded
  heading ends in \" …\" when it hides anything."
  [lines folded]
  (let [lines (vec lines)
        by-line (into {} (map (juxt :line identity)) (outline lines))]
    (loop [i 0 out [] src []]
      (if (>= i (count lines))
        {:lines out :src src}
        (let [h (by-line i)]
          (if (and h (contains? folded (:key h)) (> (:end h) (inc i)))
            (recur (:end h) (conj out (str (lines i) " …")) (conj src i))
            (recur (inc i) (conj out (lines i)) (conj src i))))))))

(defn default-folds
  "The headings the Emacs Inbox folds when it first sees them: Details, a
  thread's History and Worker, and outside the split view a thread's Last message, archived threads and
  threads with no ask."
  [lines split?]
  (set (for [{:keys [key level line]} (outline lines)
             :let [title (second (heading (nth lines line)))]
             :when (cond (str/ends-with? key "/Details") true
                         (re-matches #"[^/]+/(?:History|Worker)" key) true
                         (str/ends-with? key "/Last message") (not split?)
                         (= 1 level) (and (not split?)
                                          (or (str/starts-with? title "ARCHIVED ")
                                              (not-any? #(and (re-find #"/[af]\d+$" (:key %)) (str/starts-with? (:key %) (str key "/")) (= 2 (:level %)))
                                                        (outline lines))))
                         :else false)]
         key)))

(defn key-at
  "The key of the heading at or above source line I."
  [lines i]
  (:key (last (filter #(<= (:line %) i) (outline lines)))))

(defn thread-at [lines i] (some-> (key-at lines i) (str/split #"/") first))

(defn ask-at
  "The ask id whose subtree holds source line I, or nil."
  [lines i]
  (some->> (some-> (key-at lines i) (str/split #"/")) second (re-matches #"a\d+")))

(defn followup-at
  "The follow-up id whose subtree holds source line I, or nil."
  [lines i]
  (some->> (some-> (key-at lines i) (str/split #"/")) second (re-matches #"f\d+")))

(defn option-at
  "The 1-based option number of an ask's option line, or nil."
  [line]
  (some-> (re-matches #"\s+(\d+)\. .*" (str line)) second parse-long))

(defn subtree
  "Thread ID's subtree in the outline LINES, or nil."
  [lines id]
  (when-let [h (some #(when (= id (:key %)) %) (outline lines))]
    (subvec (vec lines) (:line h) (:end h))))

;; One thread's page, top to bottom: what it needs from you, how it ended or
;; where it is, the keys that act on it; what its Worker last said; the open
;; asks and follow-ups; then the history and the Workers, folded.

(defn- one-line [s] (str/trim (str/replace (str s) #"\s+" " ")))

(defn needs
  "What the thread of ROW, in SECTION, needs from you."
  [{:keys [asks followups status]} section]
  (let [n (fn [k word] (when (pos? k) (str k " " word (when (not= 1 k) "s"))))
        by (frequencies (map #(if (#{:review :action} (:kind %)) (:kind %) :question) asks))
        open (remove nil? [(n (by :question 0) "question") (n (by :review 0) "review") (n (by :action 0) "action")
                           (n (count followups) "follow-up")])]
    (cond (seq open) (str (str/join ", " open) (when (= :stopped (keyword section)) "; its Worker waits for the answer"))
          (= :needs-attention (keyword section)) (if (= :stuck (keyword status)) "a look: its Worker is stuck" "a look")
          :else "nothing")))

(defn summary-rows
  "A thread's summary LINE as [label text] rows. varv writes a finished
  Worker's as \"W9 done, landed abc: reason. Last note: ...\": who and how
  the page says elsewhere, and the note too once its last message shows
  (SAID?). Any other line is the latest news."
  [line said?]
  (let [line (one-line line)]
    (if-let [[_ landed reason note] (re-matches #"W\d+ (?:done|failed|cancelled)(?:, landed (\w+))?(?:: (.*?))?(?:\. Last note: (.*))?" line)]
      (cond-> []
        landed (conj ["Landed" landed])
        reason (conj ["Reason" reason])
        (and note (not said?)) (conj ["Last note" note]))
      (if (= "" line) [] [["Latest" line]]))))

(defn- card-page
  "An ask's or follow-up's lines as the page shows them: the keys that act
  on it in one row above its Details, who filed it by its id, no empty Answer."
  [[head & body]]
  (let [followup? (re-find #"^\*\* f\d" head)
        by (when followup? (some #(second (re-find #"^   Why: .*  \(from (\S+)\)" %)) body))
        head (if by (str/replace head #"\]$" (str " · " by "]")) head)
        review? (str/includes? head "  [review]")
        body (map #(str/replace % #"(?:  \(from \S+\))?  (?:a accept  d defer  x dismiss|A approve)$" "") body)
        [top subs] (split-with #(not (str/starts-with? % "*** ")) body)
        options (count (filter #(re-find #"^   \d+\. " %) top))
        answer (drop-while #(not= "*** Answer" %) subs)
        subs (if (every? str/blank? (rest answer)) (take (- (count subs) (count answer)) subs) subs)
        hints (cond followup? ["a accept" "d defer" "x dismiss"]
                    review? ["A approve" "i answer" "s send"]
                    :else (concat (when (pos? options) [(if (= 1 options) "1 pick" (str "1-" options " pick"))])
                                  (when (some #(re-find #"  \(recommended\)" %) top) [". recommended"])
                                  ["i answer" "s send"]))]
    (concat [head] (remove str/blank? top) [(str "   Keys: " (str/join "  " hints))] subs)))

(defn thread-page
  "The page of one thread from varv's SUBTREE of it (heading, asks, follow-ups,
  last message; its draft note is ROW's), its ROW and SECTION, its PROGRESS lines (nil while they load)
  and LATEST, its newest Worker."
  [subtree {:keys [row section progress latest]}]
  (let [[[heading & body] & parts] (reduce (fn [out l] (if (str/starts-with? l "** ") (conj out [l]) (conj (pop out) (conj (peek out) l))))
                                           [[]] subtree)
        note (remove str/blank? (str/split-lines (str (get-in row [:draft :note]))))
        message? #(str/starts-with? (first %) "** Last message")
        {:keys [line asks followups worker history]} row
        waits? (or (seq asks) (seq followups))
        said? (boolean (some message? parts))
        trim-end (fn [ls] (reverse (drop-while str/blank? (reverse ls))))
        earlier (remove #{latest} history)]
    (concat
     [heading]
     (if (nil? row)
       body
       (concat [(str "  Needs you: " (needs row section))]
               ;; An ask's text is its thread's line too: the card says it.
               (for [[k v] (summary-rows (when-not (seq asks) line) said?)
                     :when (not (and waits? (= "Latest" k)))]
                 (str "  " k ": " v))
               (when (seq note) (cons (str "  Your note: " (first note)) (map #(str "             " (str/trim %)) (rest note))))
               (when-not (seq asks)
                 [(str "  Keys: " (str/join "  " (concat (when latest ["RET transcript"]) ["n note"]
                                                         (when (= :needs-attention (keyword section)) ["u resume"])
                                                         (if worker ["x cancel"] ["a archive"]) ["g? all keys"])))])))
     (mapcat #(cons "" (trim-end %)) (filter message? parts))
     (mapcat #(cons "" (trim-end (card-page %))) (remove message? parts))
     ["" (str "** History" (cond (nil? progress) "  loading"
                               (seq progress) (str "  " (count progress) (if (= 1 (count progress)) " event" " events"))))]
     (cond (nil? progress) ["   …"] (empty? progress) ["   nothing yet"] :else progress)
     ["" (str "** Worker" (when latest (str "  " latest)))
      (str "   " (if latest (str latest "'s transcript") "its Worker's transcript"))]
     (when (seq earlier) [(str "   Before it: " (str/join ", " earlier))]))))

;; The thread pane's rows, wrapped to the window: Tern draws a line past the
;; window's edge cut off, and its own soft wrap starts again at the left
;; margin, under the timestamp or the stars. Each row wraps under its
;; own text instead, and a trailing tag (an ask's [kind], a thread's age, an
;; option's (recommended)) stays on the first row, beside the text it tags.

(def progress-hang
  "Where a progress row's text starts, `   MM-dd HH:mm  kind      text`: its
  wrapped rest goes there when the window is wide."
  26)

(def narrow-progress-hang
  "Where a progress row's wrapped rest goes in a window narrower than
  wide-cols, a phone's: under the text column it would get a few words a
  row, so it starts under the kind instead, right of the timestamp."
  16)

(def wide-cols
  "From how many columns a progress row's rest hangs under its text."
  64)

(def head-hang
  "How far a wrapped heading's rest is indented: past a thread's summary line
  (2) and an ask's meta row (3), so it reads as neither."
  8)

(defn- cut-token
  "TOK in pieces no wider than N cells, for a word (a path, a URL) wider than
  a whole row. A span with blanks in it (~code~, a link) stays whole: cut,
  its marks no longer pair and show as text."
  [tok n]
  (if (or (<= (md/width tok) n) (str/includes? tok " "))
    [tok]
    (loop [i 0 out [] cur "" w 0]
      (if (>= i (count tok))
        (conj out cur)
        (let [k (Character/charCount (.codePointAt ^String tok (int i)))
              ch (subs tok i (+ i k))
              cw (md/width ch)]
          (if (and (pos? w) (> (+ w cw) n))
            (recur i (conj out cur) "" 0)
            (recur (+ i k) out (str cur ch) (+ w cw))))))))

(defn hang-wrap
  "PRE, then BODY's words, then TAG, as rows no wider than COLS cells: the
  first starts with PRE and ends with TAG, the rest start HANG blanks in."
  [pre body tag hang cols]
  (let [first-w (max 1 (- cols (md/width pre) (md/width tag)))
        rest-w (max 1 (- cols hang))
        toks (mapcat #(cut-token % rest-w) (md/tokens body))
        rows (loop [[t & more :as ts] toks budget first-w cur nil out []]
               (cond (nil? t) (conj out (or cur ""))
                     (nil? cur) (if (or (<= (md/width t) budget) (= budget rest-w))
                                  (recur more budget t out)
                                  (recur ts rest-w nil (conj out "")))
                     (<= (+ (md/width cur) 1 (md/width t)) budget) (recur more budget (str cur " " t) out)
                     :else (recur ts rest-w nil (conj out cur))))
        pad (apply str (repeat hang \space))]
    (into [(str/trimr (str pre (first rows) tag))] (map #(str pad %)) (rest rows))))

(defn- hang-parts
  "LINE's [PRE BODY TAG HANG] for hang-wrap, or nil for a line that keeps its
  width (a table, a frame)."
  [line cols]
  (let [tagged (fn [s] (if-let [[_ b t] (re-matches #"(.*?\S)(  \S.*)" s)] [b t] [s ""]))]
    (cond
      (str/blank? line) nil
      (re-find #"^\s*[|╭╰│]" line) nil
      :else
      (if-let [[_ stars text] (re-matches #"(\*+ )(.*)" line)]
        (let [[b t] (tagged text)] [stars b t head-hang])
        (if-let [[_ pre text] (re-matches #"(   \d\d-\d\d \d\d:\d\d  \S+ +)(.*)" line)]
          [pre text "" (if (< cols wide-cols) narrow-progress-hang (max progress-hang (md/width pre)))]
          (if-let [[_ pre text] (re-matches #"( +\d+\. )(.*)" line)]
            (let [[b t] (tagged text)] [pre b t (count pre)])
            (let [[_ pre text] (re-matches #"( *(?:[-+] )?)(.*)" line)]
              [pre text "" (count pre)])))))))

(defn- card-heading? [l] (boolean (re-matches #"\*\* [af]\d+ .*" l)))

(defn wrap-thread
  "The thread pane's LINES with each row wider than COLS wrapped under its
  own text (hang-wrap), and a blank row above an ask's or follow-up's
  heading that follows text, so its card does not touch the title above
  it; a frame's body keeps its lines. The rows' :origins metadata has the
  whole line each row starts, nil for a row that goes on with one: what
  tern.doc/org-blocks lays out wraps itself."
  [lines cols]
  (loop [[l & more :as ls] (seq lines) framed false text-above false out (transient []) from (transient [])]
    (if (empty? ls)
      (with-meta (persistent! out) {:origins (persistent! from)})
      (let [opens (str/starts-with? l md/frame-open)
            closes (str/starts-with? l md/frame-close)
            parts (when-not (or framed opens closes (<= (md/width l) cols)) (hang-parts l cols))
            spaced (and text-above (not framed) (card-heading? l))
            out (if spaced (conj! out "") out)
            from (if spaced (conj! from "") from)
            rows (if parts (apply hang-wrap (conj parts cols)) [l])]
        (recur more (and (not closes) (or opens framed)) (not (str/blank? l))
               (reduce conj! out rows)
               (reduce conj! (conj! from l) (repeat (dec (count rows)) nil)))))))

(def ^:private thread-status-tones
  {:on-you :on-you :waiting :on-you :working :working :stuck :stuck :failed :stuck
   :done :done :archived :archived :quiet :quiet :snoozed :snoozed})

(def ^:private thread-section-tones
  {:waiting :on-you :stopped :on-you :followups :on-you :needs-decision :on-you
   :archived :archived :snoozed :snoozed :stuck :stuck})

(defn- wrap-item-line
  "Wrap one plain-text line L for a cell grid COLS wide (using hang-wrap),
  keeping the structured doc item whole across all wrapped lines."
  [l cols]
  (if (or (nil? cols) (<= (md/width l) cols))
    [l]
    (if-let [parts (hang-parts l cols)]
      (apply hang-wrap (conj parts cols))
      [l])))

(defn- md-doc-items
  "Markdown TEXT under LEVEL as structured doc items at DEPTH, wrapped to COLS
  for the plain-text buffer, trailing blank items trimmed."
  [text level depth cols]
  (let [raw (md/convert-items text {:level level :cols cols})
        trimmed (loop [xs raw]
                  (if (and (seq xs) (= :blank (:kind (peek xs))))
                    (recur (pop xs))
                    xs))]
    (mapv (fn [{:keys [kind level lines] :as it}]
            (let [it (assoc it :depth depth)]
              (if (= :section kind)
                (assoc it
                       :indent (max 0 (- level 2))
                       :lines (vec (mapcat #(wrap-item-line % cols) lines)))
                it)))
          trimmed)))

(defn- progress-item
  "One progress entry P ({:time :kind :text} map or formatted string) as a
  structured doc item."
  [p cols]
  (if (map? p)
    (let [{:keys [time kind text]} p
          t (str time)
          k (str kind)
          txt (str text)
          l (format "   %s  %-9s %s" t k txt)]
      {:lines (wrap-item-line l cols) :kind :progress :depth 0 :s [t k txt]})
    (let [s (str p)]
      (if-let [[_ t k txt] (re-matches #"\s*(\S+(?: \d\d:\d\d)?)  (\S+) +(.*)" s)]
        {:lines (wrap-item-line s cols) :kind :progress :depth 0 :s [t k txt]}
        {:lines (wrap-item-line s cols) :kind :prose :depth 0 :indent 0 :s [(str/trim s) ""]}))))

(defn thread-doc-page
  "Direct structured thread page from ROW, SECTION, PROGRESS (seq of
  {:time :kind :text} maps or formatted strings, nil while loading), LATEST
  worker, AGE string, and COLS for plain-text wrapping. Returns
  {:lines [...] :items [...]} where :lines is the plain-text Org buffer and
  each item carries its source line range [:start :end) and doc block data,
  avoiding Org serialization + wrap/unwrap + regex reparsing."
  [{:keys [section row progress latest age]} cols]
  (let [{:keys [id title came-back model execution asks followups line draft
                worker history final final-from final-preview status]} row
        sec-kw (keyword (or section :quiet))
        exec-kw (when-not (contains? #{nil :none} execution) (keyword execution))
        tail (str/join " · " (remove str/blank? [(when exec-kw (name exec-kw)) age]))
        head-title (str id " " title
                        (when came-back " (came back)")
                        (when model (str " [" model "]")))
        head-line (str "* " (str/upper-case (name sec-kw)) " " head-title
                       (when-not (str/blank? tail) (str "  " tail)))
        tone (or (thread-status-tones exec-kw)
                 (thread-section-tones sec-kw)
                 (when status (thread-status-tones (keyword status)))
                 :quiet)
        waits? (boolean (or (seq asks) (seq followups)))
        said? (boolean (and final-from (or final final-preview)))
        needs-text (needs row sec-kw)
        note (remove str/blank? (str/split-lines (str (get-in row [:draft :note]))))
        earlier (remove #{latest} history)
        blank0 {:lines [""] :kind :blank :depth 0}
        items (transient [])]
    (conj! items {:lines (wrap-item-line head-line cols)
                  :kind :heading :depth 0 :tone tone
                  :s [head-title tail ""]})
    (conj! items {:lines (wrap-item-line (str "  Needs you: " needs-text) cols)
                  :kind :kv :depth 0 :tone (if (= "nothing" needs-text) :quiet :on-you)
                  :s ["Needs you" needs-text]})
    (doseq [[k v] (summary-rows (when-not (seq asks) line) said?)
            :when (not (and waits? (= "Latest" k)))]
      (conj! items {:lines (wrap-item-line (str "  " k ": " v) cols)
                    :kind :kv :depth 0 :s [k v]}))
    (when (seq note)
      (let [note-lines (vec (mapcat #(wrap-item-line % cols)
                                    (cons (str "  Your note: " (first note))
                                          (map #(str "             " (str/trim %)) (rest note)))))]
        (conj! items {:lines note-lines :kind :kv :depth 0
                      :s ["Your note" (str/join " " (map str/trim note))]})))
    (when-not (seq asks)
      (let [hints (str/join "  " (concat (when latest ["RET transcript"]) ["n note"]
                                         (when (= :needs-attention sec-kw) ["u resume"])
                                         (if worker ["x cancel"] ["a archive"]) ["g? all keys"]))]
        (conj! items {:lines (wrap-item-line (str "  Keys: " hints) cols)
                      :kind :legend :depth 0 :s [hints]})))
    (when said?
      (conj! items blank0)
      (conj! items {:lines (wrap-item-line (str "** Last message from " final-from) cols)
                    :kind :section :depth 0 :indent 0
                    :s [(if (= :done tone) "Outcome" "Last message") (str final-from)]})
      (if (= :loading final)
        (conj! items {:lines ["   …"] :kind :prose :depth 0 :indent 0 :s ["…" ""]})
        (doseq [it (md-doc-items (or final final-preview) 2 0 cols)]
          (conj! items it))))
    (doseq [{aid :id :keys [text options recommended kind revision evidence-sha details evidence]} asks
            :let [ask-kind (or (some-> kind keyword) :question)
                  picked (get-in draft [:picks aid])
                  answer (get-in draft [:answers aid])
                  review? (= :review ask-kind)
                  head-l (str "** " aid " " text
                              (when (not= :question ask-kind) (str "  [" (name ask-kind) "]")))]]
      (conj! items blank0)
      (conj! items {:lines (wrap-item-line head-l cols)
                    :kind :card :depth 1 :tone ask-kind
                    :s [(str aid) (str text)]})
      (when review?
        (let [rev-text (str "revision " revision "  evidence " (subs (str evidence-sha "        ") 0 8))]
          (conj! items {:lines (wrap-item-line (str "   " rev-text) cols)
                        :kind :prose :depth 1 :indent 0 :s [rev-text ""]})))
      (doseq [[i {oid :id label :label}] (map-indexed vector options)
              :let [rec? (and (some? recommended) (= oid recommended))
                    pick? (and (some? picked) (= oid picked))
                    num (str (inc i) ".")
                    opt-l (str "   " num " " label
                               (when rec? "  (recommended)")
                               (when pick? "  <- picked"))]]
        (conj! items {:lines (wrap-item-line opt-l cols)
                      :kind :option :depth 1 :recommended rec? :picked pick?
                      :s [num (str label)]}))
      (let [hints (str/join "  " (if review?
                                   ["A approve" "i answer" "s send"]
                                   (concat (when (seq options)
                                             [(if (= 1 (count options)) "1 pick" (str "1-" (count options) " pick"))])
                                           (when (some #(and (some? recommended) (= (:id %) recommended)) options)
                                             [". recommended"])
                                           ["i answer" "s send"])))]
        (conj! items {:lines (wrap-item-line (str "   Keys: " hints) cols)
                      :kind :legend :depth 1 :s [hints]}))
      (when (or details evidence)
        (conj! items {:lines ["*** Details"] :kind :section :depth 1 :indent 1 :s ["Details" ""]})
        (when details
          (doseq [it (md-doc-items details 3 1 cols)]
            (conj! items it)))
        (when evidence
          (let [ev (if (str/starts-with? evidence "/") (str "[[file:" evidence "][" evidence "]]") evidence)]
            (conj! items {:lines (wrap-item-line (str "    " ev) cols)
                          :kind :prose :depth 1 :indent 0 :s [ev ""]}))))
      (when-not (str/blank? answer)
        (conj! items {:lines ["*** Answer"] :kind :section :depth 1 :indent 1 :s ["Answer" ""]})
        (doseq [al (str/split-lines (str answer))]
          (conj! items {:lines (wrap-item-line (str "    " al) cols)
                        :kind :prose :depth 1 :indent 0 :s [(str/trim al) ""]}))))
    (doseq [{fid :id ftitle :title :keys [severity why brief evidence due by imported]} followups
            :let [sev (if severity (name severity) "normal")
                  note-parts (remove nil? [sev (when due "due again") (when imported "imported") by])
                  note-str (str/join " · " note-parts)
                  card-id (str fid " · " note-str)
                  head-l (str "** " fid " " ftitle "  [follow-up · " note-str "]")
                  why-line (first (str/split-lines (str why)))]]
      (conj! items blank0)
      (conj! items {:lines (wrap-item-line head-l cols)
                    :kind :card :depth 1 :tone :followup
                    :s [card-id (str ftitle)]})
      (conj! items {:lines (wrap-item-line (str "   Why: " why-line) cols)
                    :kind :kv :depth 1 :s ["Why" why-line]})
      (conj! items {:lines (wrap-item-line "   Keys: a accept  d defer  x dismiss" cols)
                    :kind :legend :depth 1 :s ["a accept  d defer  x dismiss"]})
      (conj! items {:lines ["*** Details"] :kind :section :depth 1 :indent 1 :s ["Details" ""]})
      (when-not (str/blank? brief)
        (doseq [it (md-doc-items brief 3 1 cols)]
          (conj! items it)))
      (when evidence
        (let [ev (if (str/starts-with? evidence "/") (str "[[file:" evidence "][" evidence "]]") evidence)]
          (conj! items {:lines (wrap-item-line (str "    " ev) cols)
                        :kind :prose :depth 1 :indent 0 :s [ev ""]}))))
    (conj! items blank0)
    (let [hnote (cond (nil? progress) "loading"
                      (seq progress) (str (count progress) (if (= 1 (count progress)) " event" " events"))
                      :else "")]
      (conj! items {:lines (wrap-item-line (str "** History" (when (seq hnote) (str "  " hnote))) cols)
                    :kind :section :depth 0 :indent 0 :s ["History" hnote]}))
    (cond
      (nil? progress) (conj! items {:lines ["   …"] :kind :prose :depth 0 :indent 0 :s ["…" ""]})
      (empty? progress) (conj! items {:lines ["   nothing yet"] :kind :prose :depth 0 :indent 0 :s ["nothing yet" ""]})
      :else (doseq [p progress] (conj! items (progress-item p cols))))
    (conj! items blank0)
    (conj! items {:lines (wrap-item-line (str "** Worker" (when latest (str "  " latest))) cols)
                  :kind :section :depth 0 :indent 0 :s ["Worker" (or latest "")]})
    (let [wt (if latest (str latest "'s transcript") "its Worker's transcript")]
      (conj! items {:lines (wrap-item-line (str "   " wt) cols)
                    :kind :prose :depth 0 :indent 0 :s [wt ""]}))
    (when (seq earlier)
      (let [et (str "Before it: " (str/join ", " earlier))]
        (conj! items {:lines (wrap-item-line (str "   " et) cols)
                      :kind :prose :depth 0 :indent 0 :s [et ""]})))
    (loop [[it & more] (persistent! items) i 0 ls (transient []) out (transient [])]
      (if (nil? it)
        {:lines (persistent! ls) :items (persistent! out)}
        (let [n (count (:lines it))]
          (recur more (+ i n)
                 (reduce conj! ls (:lines it))
                 (conj! out (assoc (dissoc it :lines) :start i :end (+ i n)))))))))

(defn split-header [text]
  (let [[header & more] (str/split-lines (str text))] [header (vec more)]))

;; The thread list, as the Emacs split view draws it.

(def glyphs
  "Each status's mark, as varv's website draws it: a cancelled or quiet
  thread is ·, not ✓ (T395)."
  {:on-you "●" :stuck "✖" :working "◐" :done "✓" :archived "▪" :quiet "·"})

(defn row-right
  "Row T's right column: open asks (2?), follow-ups to triage (1f), age."
  [{:keys [asks followups age]}]
  (let [n (count asks)
        f (count followups)]
    (str/trim (str (if (pos? n) (str n "?") "") (if (pos? f) (str " " f "f") "") " " age))))

(defn row-doc
  "Row T as the list doc row the line row-line draws stands for (tern.doc/list-blocks)."
  [{:keys [id title status unseen] :as row}]
  {:id (str id) :title title :right (row-right row) :status status :unseen unseen})

(defn row-line
  "Thread T, a row of the controller's sections, as one list line of WIDTH
  columns: unseen mark, status, id, title, open asks (2?), follow-ups to
  triage (1f) and age."
  [{:keys [id title status unseen] :as row} width]
  (let [right (row-right row)
        tw (max 8 (- width 9 (max 6 (count right))))
        title (let [t (str/replace (str title) #"\s+" " ")] (if (> (count t) tw) (str (subs t 0 (dec tw)) "…") t))]
    (str (if unseen "•" " ") (get glyphs status "·") " " (format "%-4s" id) " "
         (format (str "%-" tw "s") title) " " (format (str "%" (max 6 (count right)) "s") right))))

(def needs-you-sections
  "The sections whose threads wait on you (varv.super.model/needs-you-sections)."
  #{:stopped :waiting :followups})

(defn group
  "Which group of the thread list a row in SECTION falls in: :you (waits on
  you), :progress (working, stuck, new or sent) or :fyi (quiet)."
  [section]
  (let [s (keyword section)]
    (cond (needs-you-sections s) :you (= :quiet s) :fyi :else :progress)))

(defn list-lines
  "The thread list of ROWS, archived ones as one row unless SHOW-ARCHIVED:
  {:lines :ids}, IDS the thread on each line (or :archived, or nil). Rows
  keep the controller's section order, so what waits on you (●) comes first,
  then what is in progress, then the quiet ones; a blank line, not a heading,
  parts the groups (T495)."
  [rows width show-archived]
  (let [archived (filter #(= :archived (:section %)) rows)
        live (remove #(= :archived (:section %)) rows)
        groups (partition-by (comp group :section) live)
        row (fn [r] [(row-line r width) (:id r) (row-doc r)])
        legend "● you  ◐ working  ✖ stuck  ✓ done  · quiet  • new"
        shown (concat (apply concat (interpose [["" nil nil]] (for [g groups] (map row g))))
                      (when (seq archived)
                        (cons [(str "  " (if show-archived "▾" "▸") " " (count archived) " archived") :archived [:archived (count archived) show-archived]]
                              (when show-archived (map row archived))))
                      [["" nil nil] [legend nil [:legend legend]]])]
    {:lines (mapv first shown) :ids (mapv second shown) :doc (mapv #(nth % 2) shown)}))

(defn choose
  "The thread to select once the list shows NOW (ids in order), when
  SELECTED was picked among BEFORE: itself while shown, else the first row
  after it in BEFORE that is still shown, else the last; with nothing
  selected, the first thread WAITING? on you, else the first. As the Emacs
  Inbox's eng/varv-inbox--choose."
  [selected before now waiting?]
  (let [shown (set now)
        at (when selected (first (keep-indexed #(when (= %2 selected) %1) before)))]
    (cond (shown selected) selected
          (and at (seq now)) (or (some shown (drop (inc at) before)) (last now))
          :else (or (first (filter waiting? now)) (first now)))))

;; Transcripts: a conversation's messages.jsonl as org text.

(defn- content-text [c]
  (cond (string? c) c
        (sequential? c) (str/join "\n" (keep #(case (:type %) "text" (:text %) ("image" "image_url") "[image]" nil) c))
        :else (str c)))

(defn indent [prefix s]
  (str/join "\n" (map #(if (str/blank? %) "" (str prefix %)) (str/split-lines (str s)))))

(def result-lines
  "How many lines of a tool result show until TAB opens it."
  4)

(def frame-open
  "The line that opens a tool call's or result's frame, then its label:
  Tern's org colouring (src/syntax/org.zig) reads it as a block's start, so
  no #+begin_ line shows. Fenced code in Workers' Markdown is framed
  the same way (tern.varv.md)."
  md/frame-open)

(def frame-close "The line that closes a frame, for #+end_." md/frame-close)

(defn frame
  "BODY, lines, framed under LABEL and indented, so none reads as a heading
  or a frame line."
  [label body]
  (concat [(str frame-open label)] (map #(if (str/blank? %) "" (str "  " %)) body) [frame-close]))

(defn message-lines
  "Message M of a transcript as lines of org: a prompt is a heading, a reply
  is its Markdown as Org under it (tern.varv.md, wrapped to COLS columns
  when given; only its own subheadings start a line with a star), a tool
  call and its result are frames (clojure and result), the result cut to
  result-lines unless its call id is in OPEN."
  ([m open] (message-lines m open nil))
  ([m open cols]
   (case (:role m)
     "user" (let [[first-line & more] (str/split-lines (str/trim (content-text (:content m))))]
              (into [(str "* " (or first-line ""))] (when (seq more) (str/split-lines (indent "  " (str/join "\n" more))))))
     "assistant" (into (let [t (str/trim (content-text (:content m)))] (if (str/blank? t) [] (md/convert t {:level 1 :cols cols})))
                       (mapcat (fn [{:keys [function]}]
                                 (let [args (:arguments function)
                                       code (or (when (string? args)
                                                  (try (:code ((requiring-resolve 'cheshire.core/parse-string) args true))
                                                       (catch Exception _ nil)))
                                                (:code args)
                                                args)]
                                   (frame "clojure" (str/split-lines (str code)))))
                               (:tool_calls m)))
     "tool" (let [ls (str/split-lines (str (content-text (:content m))))
                  id (:tool_call_id m)
                  cut (and (not (contains? open id)) (> (count ls) result-lines))]
              (frame "result" (concat (if cut (take result-lines ls) ls)
                                      (when cut [(str "… " (- (count ls) result-lines) " more lines, TAB shows them")]))))
     [])))

(def ^:private result-open (str frame-open "result"))

(defn result-at
  "Which result frame of LINES, counted from 0, holds line I, or nil.
  Frame lines start at column 0 and every line in a frame is indented, so
  a result quoting a transcript cannot be taken for one."
  [lines i]
  (let [lines (vec lines)]
    (loop [j (min i (dec (count lines)))]
      (when (>= j 0)
        (let [l (lines j)]
          (cond (= l result-open) (count (filter #(= result-open %) (subvec lines 0 j)))
                (and (= l frame-close) (< j i)) nil
                (str/starts-with? l frame-open) nil
                :else (recur (dec j))))))))

(defn result-id
  "The tool call id of result frame K (result-at) of the transcript of MSGS."
  [msgs k]
  (when k (nth (keep #(when (= "tool" (:role %)) (:tool_call_id %)) msgs) k nil)))

;; Reading a growing JSON-lines file: only the bytes added since last time.

(defn split-complete
  "S, text read from a JSON-lines file, as [complete-lines rest]: REST is a
  last line not yet ended by a newline, which the next read completes."
  [s]
  (let [i (str/last-index-of s "\n")]
    (if (nil? i) [[] s] [(vec (remove str/blank? (str/split (subs s 0 i) #"\n"))) (subs s (inc i))])))

;; Kitty images: Unicode placeholders, so a picture is text (varv-image.el).

(def placeholder (String. (Character/toChars 0x10EEEE)))

(defn image-id
  "A 24-bit image id for KEY (a path and its mtime), never 0: ids are the
  terminal's, shared by every pane, so they come from a hash."
  [key]
  (let [h (reduce (fn [h c] (bit-and (* (bit-xor h (long c)) 16777619) 0xffffffff)) 2166136261 (str key))]
    (inc (mod h 0xfffffe))))

(defn image-size
  "[cols rows] for a picture of PX [w h] pixels at most WIDTH columns wide;
  RATIO is a cell's width over its height."
  [[pw ph] width ratio]
  (let [cols (max 1 (min width 128))
        rows (Math/round (double (* cols (/ (double ph) (max 1 pw)) ratio)))]
    [cols (max 1 (min rows 128))]))

(defn image-command
  "The Kitty graphics command that loads PATH as image ID with a virtual
  placement of COLS x ROWS cells; t=f: the terminal reads the file itself."
  [path id cols rows]
  (str "\u001b_Ga=T,U=1,q=2,f=100,t=f,i=" id ",c=" cols ",r=" rows ";"
       (.encodeToString (java.util.Base64/getEncoder) (.getBytes (str path) "UTF-8")) "\u001b\\"))

(defn image-lines [cols rows] (vec (repeat rows (apply str (repeat cols placeholder)))))

(defn png-paths
  "The absolute .png paths LINE names, set off by spaces."
  [line]
  (vec (re-seq #"(?<=^|\s)(?:/|~/)[^\s]+\.png(?=$|\s)" (str line))))

;; Paths and URLs under the cursor: the Router writes them set off by spaces.

(defn- target [t]
  (let [t (str/replace t #"^file:" "")]
    (cond (re-matches #"https?://\S+" t) {:url t}
          (re-matches #"(/|~/).+" t) {:path t})))

(defn thing-at
  "The path or URL around column COL of LINE, or nil: an Org link's target
  anywhere on it (its description may hold spaces), else the word there,
  less the punctuation a sentence puts after it."
  [line col]
  (let [line (str line)
        col (max 0 (min col (dec (count line))))
        m (re-matcher #"\[\[([^\]]+)\](?:\[[^\]]*\])?\]" line)
        link (loop [] (when (.find m) (if (<= (.start m) col (dec (.end m))) (.group m 1) (recur))))]
    (if link
      (target link)
      (when (and (seq line) (not (Character/isWhitespace (.charAt line col))))
       (let [a (loop [i col] (if (and (pos? i) (not (Character/isWhitespace (.charAt line (dec i))))) (recur (dec i)) i))
             z (loop [i col] (if (and (< i (count line)) (not (Character/isWhitespace (.charAt line i)))) (recur (inc i)) i))
             w (str/replace (subs line a z) #"^[(\"'<]+|[.,;:!?)\"'>]+$" "")]
         (target w))))))

(defn ask-heading?
  "Whether view line L is ASK's heading."
  [l ask]
  (boolean (re-find (re-pattern (str "^\\*\\* " (java.util.regex.Pattern/quote ask) "(\\s|$)")) l)))

(defn jump-index
  "Where a notification's click puts the cursor in view lines VL: on ASK's
  heading, else, in the OUTLINE (every thread), on THREAD's; in the
  OUTLINE only an ask of THREAD counts. Nil when neither shows."
  [vl thread ask outline]
  (let [idx (map-indexed vector vl)
        thread-heading? #(re-find #"^\* " %)
        start (if outline
                (some (fn [[i l]] (when (re-find (re-pattern (str "^\\* \\S+ " (java.util.regex.Pattern/quote thread) "(\\s|$)")) l) i)) idx)
                0)]
    (when start
      (or (when ask
            (some (fn [[i l]] (when (ask-heading? l ask) i))
                  (if outline
                    (take-while (fn [[_ l]] (not (thread-heading? l))) (drop (inc start) idx))
                    idx)))
          (when outline start)))))


;; A thread's Workers: the one a transcript opens on, and the order [w and ]w walk.

(defn worker-number [id] (some-> (re-find #"\d+" (str id)) parse-long))

(defn workers-in-order
  "WORKERS (varv's :thread :workers) in the order they started: by id, as
  varv numbers Workers as it creates them, so W9 comes before W10."
  [workers]
  (vec (sort-by (comp worker-number :id) workers)))

(defn- transcribed
  "WORKERS in order that have a transcript: not one queued, or cancelled
  before it ran."
  [workers]
  (filterv :conversation (workers-in-order workers)))

(defn latest-worker
  "The Worker a thread's transcript opens on: the thread's current Worker
  (:worker, while one runs), else the last to start that has a transcript."
  [{:keys [worker workers]}]
  (let [ws (transcribed workers)]
    (or (some #(when (= worker (:id %)) %) ws) (last ws))))

(defn worker-beside
  "The Worker with a transcript STEP places from Worker ID in WORKERS' order
  (-1 the one before, 1 the one after), or nil past either end."
  [workers id step]
  (let [ws (transcribed workers)
        i (first (keep-indexed #(when (= id (:id %2)) %1) ws))]
    (when i (get ws (+ i step)))))

(defn- day [ms]
  (when ms
    (.format (java.time.format.DateTimeFormatter/ofPattern "MMM d" java.util.Locale/ENGLISH)
             (.atZone (java.time.Instant/ofEpochMilli ms) (java.time.ZoneId/systemDefault)))))

(defn workers-line
  "A transcript's line naming its thread's WORKERS in order with their state
  and start day, the one it shows, ID, in brackets."
  [workers id]
  (str "Workers  "
       (str/join " · " (for [{wid :id :keys [state started-at]} (workers-in-order workers)]
                          (str/join " " (remove nil? [(if (= id wid) (str "[" wid "]") wid)
                                                      (some-> state name) (day started-at)]))))))
