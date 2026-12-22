(ns view-test
  "tern.varv.view, unit and property tests; plain snabb runs them:
  snabb -cp src/clj test/varv/view_test.clj"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing run-tests]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [tern.varv.view :as v]))

(defn- prop-seed [default]
  (or (some-> (System/getenv "PROP_SEED") parse-long)
      (some-> (System/getenv "TERN_TEST_SEED") parse-long)
      default))

(defn- prop-trials [n]
  (* n (max 1 (or (some-> (System/getenv "TERN_PBT_SCALE") parse-long) 1))))

(defn- holds? [n prop default-seed]
  (let [s (prop-seed default-seed)
        r (tc/quick-check (prop-trials n) prop {:seed s})]
    (is (:pass? r)
        (str "seed=" (:seed r)
             " shrunk=" (pr-str (get-in r [:shrunk :smallest]))
             " replay: PROP_SEED=" (:seed r) " snabb -cp src/clj test/varv/view_test.clj"))))

(def inbox
  ["* WAITING T258 Use Tern  working · now"
   "** a225 Keep the host?"
   "   1. Yes  (recommended)"
   "   2. No"
   "*** Details"
   "    why"
   "*** Answer"
   ""
   "* QUIET T257 make switch fails  done · 11h"
   "  W353 done"
   "** Last message from W353"
   "   I fixed it: /home/user/docs/x.html"
   "* ARCHIVED T1 old  done · 9d"
   "  gone"])

(deftest outline-keys
  (is (= ["T258" "T258/a225" "T258/a225/Details" "T258/a225/Answer" "T257" "T257/Last message" "T1"]
         (map :key (v/outline inbox))))
  (is (= 8 (:end (first (v/outline inbox)))))
  (is (= "T258" (v/thread-at inbox 3)))
  (is (= "a225" (v/ask-at inbox 5)))
  (is (nil? (v/ask-at inbox 9)))
  (is (= 2 (v/option-at "   2. No"))))

(deftest folding
  (let [{:keys [lines src]} (v/fold-view inbox #{"T258/a225/Details" "T257"})]
    (is (= "*** Details …" (nth lines 4)))
    (is (some #{"* QUIET T257 make switch fails  done · 11h …"} lines))
    (is (not-any? #{"    why" "  W353 done"} lines))
    (is (= (count lines) (count src))))
  (testing "Emacs's defaults"
    (is (= #{"T258/a225/Details" "T257/Last message" "T257" "T1"} (v/default-folds inbox false)))
    (is (= #{"T258/a225/Details"} (v/default-folds inbox true)))))

(def gen-outline
  (gen/vector (gen/one-of [(gen/fmap (fn [[n s]] (str (apply str (repeat (inc n) "*")) " " s))
                                     (gen/tuple (gen/choose 0 3) gen/string-alphanumeric))
                           (gen/fmap #(str "  " %) gen/string-alphanumeric)])
              0 40))

(defn- expected-fold-view
  "Independent reference model of fold-view: exact visible :lines (with \" …\"
  on folded headings that hide at least one line) and exact :src indices."
  [lines folded]
  (let [hs (v/outline lines)
        by-line (into {} (map (juxt :line identity)) hs)
        hidden? (fn [idx]
                  (some #(and (contains? folded (:key %))
                              (< (:line %) idx (:end %)))
                        hs))
        src (vec (remove hidden? (range (count lines))))
        vis (mapv (fn [idx]
                    (let [h (by-line idx)]
                      (if (and h (contains? folded (:key h)) (> (:end h) (inc idx)))
                        (str (nth lines idx) " …")
                        (nth lines idx))))
                  src)]
    {:lines vis :src src}))

(def fold-view-exact
  (prop/for-all [lines gen-outline
                 pick (gen/vector gen/boolean 40)]
    (let [keys (map :key (v/outline lines))
          folded (set (keep-indexed (fn [i k] (when (nth pick i false) k)) keys))]
      (= (expected-fold-view lines folded)
         (v/fold-view lines folded)))))

(def fold-view-empty-identity
  (prop/for-all [lines gen-outline]
    (= {:lines (vec lines) :src (vec (range (count lines)))}
       (v/fold-view lines #{}))))

(deftest fold-property
  (holds? 300 fold-view-exact 258)
  (holds? 150 fold-view-empty-identity 259))

(deftest transcript
  (is (= ["* [Mail 1-o1] o1 [tern] hi" "  more"] (v/message-lines {:role "user" :content "[Mail 1-o1] o1 [tern] hi\nmore"} #{})))
  (testing "a reply is its Markdown as Org, indented, so only its own subheadings read as headings"
    (is (= ["  - not a heading" "  see /a/b.html line 3"] (v/message-lines {:role "assistant" :content "* not a heading\nsee /a/b.html line 3"} #{})))
    (is (= ["** Done" "   - *ok:* ~x~" "╭─ bash" "     ls" "╰─"]
           (v/message-lines {:role "assistant" :content "**Done:**\n- **ok:** `x`\n```bash\nls\n```"} #{})))
    (is (= ["  one two" "  three"] (v/message-lines {:role "assistant" :content "one two three"} #{} 9)) "wrapped to the window"))
  (testing "a call and its result are frames, with no org block line"
    (is (= ["╭─ clojure" "  (+ 1 2)" "" "  :x" "╰─"]
           (v/message-lines {:role "assistant" :content "" :tool_calls [{:id "t1" :function {:name "clojure" :arguments "{\"code\":\"(+ 1 2)\\n\\n:x\"}"}}]} #{})))
    (let [m {:role "tool" :tool_call_id "t1" :content "1\n2\n3\n4\n5\n6"}]
      (is (= ["╭─ result" "  1" "  2" "  3" "  4" "  … 2 more lines, TAB shows them" "╰─"] (v/message-lines m #{})))
      (is (= 8 (count (v/message-lines m #{"t1"}))))
      (is (= 0 (v/result-at (vec (v/message-lines m #{})) 3)))
      (is (= "t1" (v/result-id [{:role "user"} m] 0)))))
  (testing "a result quoting org or a transcript stays inside its frame"
    (let [msgs [{:role "tool" :tool_call_id "a" :content "#+begin_src clojure\n* heading\n╭─ result\n╰─\n#+end_src"}
                {:role "tool" :tool_call_id "b" :content "x"}]
          ls (vec (mapcat #(v/message-lines % #{"a"}) msgs))]
      (is (not-any? #(re-find #"^(#\+(begin|end)_|\* )" %) ls))
      (is (= ["a" "a" "b"] (map #(v/result-id msgs (v/result-at ls %)) [1 6 8])))
      (is (nil? (v/result-at (conj ls "  after") 10))))))

(def lines-survive-any-n-way-split
  (prop/for-all [ls (gen/vector (gen/fmap #(str "{" % "}") gen/string-alphanumeric) 0 25)
                 raw-cuts (gen/vector gen/nat 0 8)]
    (let [s (apply str (map #(str % "\n") ls))
          n (count s)
          cuts (concat [0] (sort (map #(min % n) raw-cuts)) [n])
          chunks (map (fn [[a b]] (subs s a b)) (partition 2 1 cuts))
          [got rem] (reduce (fn [[acc r] chunk]
                              (let [[done r'] (v/split-complete (str r chunk))]
                                [(into acc done) r']))
                            [[] ""]
                            chunks)]
      (and (= ls got) (= "" rem)))))

(deftest jsonl-tail
  (is (= [["{a}"] "{b"] (v/split-complete "{a}\n{b")))
  (holds? 300 lines-survive-any-n-way-split 258))

(deftest things-at-point
  (let [l "  see /home/user/docs/a.html line 3 and https://e.com/q then"]
    (is (= {:path "/home/user/docs/a.html"} (v/thing-at l 10)))
    (is (= {:url "https://e.com/q"} (v/thing-at l 52)))
    (is (nil? (v/thing-at l 1)))
    (is (nil? (v/thing-at l 3))))
  (testing "an Org link opens its target from anywhere on it; a sentence's punctuation is not the path's"
    (let [l "   see [[/home/u/the doc.html][the full doc]] or https://e.com/q."]
      (is (= {:path "/home/u/the doc.html"} (v/thing-at l 32)))
      (is (= {:path "/home/u/the doc.html"} (v/thing-at l 7)))
      (is (= {:url "https://e.com/q"} (v/thing-at l 55))))
    (is (= {:url "https://x.org"} (v/thing-at "[[https://x.org][x]]" 3)))))

(def gen-path-seg (gen/not-empty gen/string-alphanumeric))

(def paths-and-urls-whole
  ;; Paths (/..., ~/...), URLs (http/https), wrapped in sentence punctuation,
  ;; and Org links [[target][desc]] are found whole from any column inside them.
  (prop/for-all [pre (gen/fmap #(str/replace % #"\S" "x") gen/string-ascii)
                 segs (gen/vector gen-path-seg 1 4)
                 kind (gen/elements [:abs :home :http :https :org-path :org-url])
                 lp (gen/elements ["" "(" "\"" "'" "<"])
                 rp (gen/elements ["" "." "," ";" ":" "!" "?" ")" "\"" "'" ">"])
                 desc (gen/fmap #(str/join " " %) (gen/vector gen-path-seg 1 3))
                 post gen/string-alphanumeric
                 k gen/nat]
    (let [body (str/join "/" segs)
          [token want]
          (case kind
            :abs [(str lp "/" body rp) {:path (str "/" body)}]
            :home [(str lp "~/" body rp) {:path (str "~/" body)}]
            :http [(str lp "http://e.com/" body rp) {:url (str "http://e.com/" body)}]
            :https [(str lp "https://e.com/" body rp) {:url (str "https://e.com/" body)}]
            :org-path [(str "[[/" body "][" desc "]]") {:path (str "/" body)}]
            :org-url [(str "[[https://e.com/" body "][" desc "]]") {:url (str "https://e.com/" body)}])
          line (str pre " " token " " post)
          start (inc (count pre))
          col (+ start (mod k (count token)))]
      (= want (v/thing-at line col)))))

(def thing-at-rejects-plain-words
  ;; Plain alphanumeric words and whitespace never parse as a path or URL.
  (prop/for-all [words (gen/vector gen/string-alphanumeric 1 8)
                 k gen/nat]
    (let [line (str "  " (str/join " " words) "  ")
          col (mod k (max 1 (count line)))]
      (nil? (v/thing-at line col)))))

(deftest path-property
  (holds? 300 paths-and-urls-whole 258)
  (holds? 200 thing-at-rejects-plain-words 260))

(deftest images
  (is (= [48 22] (v/image-size [1024 1024] 48 0.45)))
  (is (<= 1 (v/image-id "/a.png 1") 0xfffffe))
  (is (= "\u001b_Ga=T,U=1,q=2,f=100,t=f,i=7,c=2,r=1;L2EucG5n\u001b\\" (v/image-command "/a.png" 7 2 1)))
  (is (= 2 (count (v/image-lines 3 2))))
  (is (= 3 (count (re-seq #"(?s)." (first (v/image-lines 3 2)))))) ; code points: bb 1.13 has no String.codePointCount
  (is (= ["/x/y.png"] (v/png-paths "saved /x/y.png and /x/z.jpg"))))

(deftest thread-list
  (let [{:keys [lines ids]} (v/list-lines [{:id "T2" :title "Two" :status :on-you :asks [{}] :age "now" :unseen true :section :waiting}
                                           {:id "T1" :title "One" :status :done :asks [] :age "1d" :section :archived}]
                                          40 false)]
    (is (= ["T2" :archived nil nil] ids) "no heading line: the list opens on the first thread (T495)")
    (is (str/starts-with? (first lines) "•● T2   Two"))
    (is (= 40 (count (first lines))))
    (is (= "  ▸ 1 archived" (second lines))))
  (testing "a thread with follow-ups to triage counts them on its row"
    (let [{:keys [lines ids]} (v/list-lines [{:id "T3" :title "Three" :status :on-you :asks [] :followups [{} {}] :age "2h" :section :followups}
                                             {:id "T1" :title "One" :status :working :asks [] :age "1m" :section :working}]
                                            40 false)]
      (is (str/ends-with? (first lines) "2f 2h"))))
  (testing "the groups (on you, in progress, quiet) keep their order, parted by blank lines and no headings (T495)"
    (let [{:keys [lines ids]} (v/list-lines [{:id "T5" :title "Five" :status :on-you :asks [{}] :age "now" :section :stopped}
                                             {:id "T4" :title "Four" :status :on-you :asks [] :followups [{}] :age "1h" :section :followups}
                                             {:id "T3" :title "Three" :status :stuck :asks [] :age "1h" :section :needs-attention}
                                             {:id "T2" :title "Two" :status :working :asks [] :age "1m" :section :working}
                                             {:id "T1" :title "One" :status :done :asks [] :age "1d" :section :quiet}]
                                            40 false)]
      (is (= ["T5" "T4" nil "T3" "T2" nil "T1" nil nil] ids))
      (is (= "" (nth lines 2) (nth lines 5)))
      (is (not-any? #(re-find #"(?i)needs you|in progress|fyi" %) lines)))))

(deftest a-follow-up-is-found-at-point
  ;; varv.super.pane/org-followup writes "** f12 title  [follow-up · high]" under its thread (T495).
  (let [ls ["* FOLLOWUPS T5 Fix things  done · 1h"
            "** a3 Keep?"
            "** f12 Bombadil flake  [follow-up · high]"
            "   Why: fails 1 in 20  (from W9)  a accept  d defer  x dismiss"
            "*** Details"
            "    make it deterministic"
            "** f13 Fuzz the socket  [follow-up · low]"]]
    (is (nil? (v/followup-at ls 0)))
    (is (nil? (v/followup-at ls 1)) "an ask is not a follow-up")
    (is (= "f12" (v/followup-at ls 2)))
    (is (= "f12" (v/followup-at ls 5)) "its Details are its own")
    (is (= "f13" (v/followup-at ls 6)))
    (is (= "T5/f12/Details" (v/key-at ls 4)))
    (is (not (contains? (v/default-folds ls false) "T5")) "a thread with follow-ups stays open, as one with asks")))

(deftest each-status-has-the-websites-mark
  ;; varv's statuses (varv.super.model/status) and the marks its website draws (app.cljs glyphs), T395
  (is (= {:on-you "●" :working "◐" :stuck "✖" :done "✓" :archived "▪" :quiet "·"}
         (into {} (for [s [:on-you :working :stuck :done :archived :quiet]]
                    [s (subs (v/row-line {:id "T1" :title "t" :status s :asks []} 40) 1 2)]))))
  (is (str/starts-with? (v/row-line {:id "T1" :title "t" :status :quiet :asks []} 40) " · T1")
      "a cancelled thread is quiet, not done"))

(deftest a-click-lands-on-the-ask
  (testing "the outline: the ask under its thread, else the thread"
    (is (= 1 (v/jump-index inbox "T258" "a225" true)))
    (is (= 8 (v/jump-index inbox "T257" nil true)))
    (is (= 8 (v/jump-index inbox "T257" "a225" true)) "an ask of another thread does not count")
    (is (= 8 (v/jump-index inbox "T257" "a9" true)) "an ask that is gone leaves the thread")
    (is (nil? (v/jump-index inbox "T25" nil true)) "T25 is not T258"))
  (testing "the thread pane: its ask, else nil"
    (let [pane (subvec inbox 0 8)]
      (is (= 1 (v/jump-index pane "T258" "a225" false)))
      (is (nil? (v/jump-index pane "T258" "a22" false)) "a22 is not a225")
      (is (nil? (v/jump-index pane "T258" nil false))))))

(deftest choose-keeps-or-replaces-the-selection
  (testing "a shown selection stays"
    (is (= "T2" (v/choose "T2" ["T1" "T2"] ["T1" "T2" "T3"] (constantly false)))))
  (testing "a selection that left gives way to the row after it"
    (is (= "T3" (v/choose "T2" ["T1" "T2" "T3"] ["T1" "T3"] (constantly false))))
    (is (= "T1" (v/choose "T3" ["T1" "T2" "T3"] ["T1"] (constantly false)))))
  (testing "nothing selected: the first waiting thread, else the first"
    (is (= "T2" (v/choose nil [] ["T1" "T2"] #{"T2"})))
    (is (= "T1" (v/choose nil [] ["T1" "T2"] #{})))
    (is (nil? (v/choose nil [] [] #{})))))

(def choose-exact-property
  ;; Pins exact expected selection across all 4 cases, including selected=nil with non-empty before.
  (prop/for-all [before (gen/vector-distinct (gen/elements (map #(str "T" %) (range 12))))
                 now (gen/vector-distinct (gen/elements (map #(str "T" %) (range 12))))
                 sel-mode (gen/elements [:nil :from-before :unknown])
                 pick gen/nat
                 waiting (gen/set (gen/elements (map #(str "T" %) (range 12))))]
    (let [selected (case sel-mode
                     :nil nil
                     :unknown "T99"
                     :from-before (when (seq before) (nth before (mod pick (count before)))))
          shown (set now)
          idx (when selected (first (keep-indexed #(when (= %2 selected) %1) before)))
          want (cond
                 (empty? now) nil
                 (shown selected) selected
                 idx (or (first (filter shown (drop (inc idx) before))) (last now))
                 :else (or (first (filter waiting now)) (first now)))]
      (= want (v/choose selected before now waiting)))))

(deftest choose-always-picks-a-shown-thread
  (holds? 400 choose-exact-property 258))

(def workers-walk-property
  ;; Any Workers (including empty ws and queued/cancelled Workers with nil :conversation),
  ;; listed in any order: latest-worker picks running transcribed one else newest transcribed,
  ;; and ]w / [w walk all transcribed Workers in exact numeric id order.
  (prop/for-all [[ns listed has-conv pick]
                 (gen/let [ns (gen/vector-distinct (gen/choose 1 999) {:max-elements 15})
                           listed (gen/shuffle ns)
                           has-conv (gen/vector gen/boolean (count ns))
                           pick (if (seq ns)
                                  (gen/one-of [(gen/return nil) (gen/elements ns)])
                                  (gen/return nil))]
                   [ns listed has-conv pick])]
    (let [ws (mapv (fn [n conv?]
                     (cond-> {:id (str "W" n) :generation 1}
                       conv? (assoc :conversation (str "super-W" n))))
                   listed has-conv)
          conv-by-id (into {} (map (juxt :id :conversation) ws))
          transcribed-ids (mapv #(str "W" %) (filter #(conv-by-id (str "W" %)) (sort ns)))
          cur (some->> pick (str "W"))
          want-latest (if (and cur (conv-by-id cur)) cur (last transcribed-ids))
          walk (fn [start step]
                 (map :id (take-while some? (iterate #(v/worker-beside ws (:id %) step) {:id start}))))]
      (and (= want-latest (:id (v/latest-worker {:worker cur :workers ws})))
           (if (empty? transcribed-ids)
             (nil? (v/worker-beside ws (or cur "W1") 1))
             (and (= transcribed-ids (walk (first transcribed-ids) 1))
                  (= (reverse transcribed-ids) (walk (last transcribed-ids) -1))))))))

(deftest workers
  (let [ws [{:id "W10" :state :working :started-at 0 :conversation "c10"} {:id "W9" :state :done :conversation "c9"}]]
    (is (= "W10" (:id (v/latest-worker {:workers ws}))) "W10 started after W9, though the string sorts first")
    (is (= "W9" (:id (v/latest-worker {:worker "W9" :workers ws}))) "the running Worker wins")
    (is (nil? (v/latest-worker {:workers []})))
    (is (nil? (v/worker-beside ws "W10" 1)))
    (let [ws (conj ws {:id "W11" :state :queued} {:id "W8" :state :cancelled} {:id "W7" :state :done :conversation "c7"})]
      (is (= "W10" (:id (v/latest-worker {:workers ws}))) "a queued Worker has no transcript to open")
      (is (= "W7" (:id (v/worker-beside ws "W9" -1))) "[w passes over one cancelled before it ran"))
    (is (re-find #"^Workers  W9 done · \[W10\] working \w+ \d+$" (v/workers-line ws "W10"))))
  (holds? 300 workers-walk-property 409))

;; The thread pane's wrap: rows of every kind the pane shows, with
;; words, long paths and code spans with blanks, at widths from a phone's
;; to a wide window's.

(def ^:private gen-word
  (gen/frequency [[8 (gen/elements ["a" "make" "segel" "restart" "T697" "·" "→" "ok," "(sudo)."])]
                  [2 (gen/fmap #(apply str "/home/u/" (repeat % "dir/")) (gen/choose 1 30))]
                  [1 (gen/fmap #(str "~make " % " home~") (gen/elements ["x" "system"]))]]))

(def ^:private gen-text (gen/fmap #(str/join " " %) (gen/vector gen-word 1 30)))

(def ^:private gen-pane-line
  (gen/one-of
   [(gen/fmap #(str "* STOPPED T697 " % "  waiting · 24m") gen-text)
    (gen/fmap (fn [[n t tag]] (str "** a" n " " t tag)) (gen/tuple (gen/choose 1 999) gen-text (gen/elements ["" "  [action]" "  [review]"])))
    (gen/fmap #(str "*** " %) (gen/elements ["Details" "Answer" "Last message from W9"]))
    (gen/fmap (fn [[k t]] (format "   12-21 03:32  %-9s %s" k t)) (gen/tuple (gen/elements ["note" "asked" "milestone" "finished"]) gen-text))
    (gen/fmap (fn [[n t tag]] (str "   " n ". " t tag)) (gen/tuple (gen/choose 1 12) gen-text (gen/elements ["" "  (recommended)" "  <- picked"])))
    (gen/fmap (fn [[i t]] (str (apply str (repeat i \space)) "- " t)) (gen/tuple (gen/choose 0 6) gen-text))
    (gen/fmap #(str "   " %) gen-text)
    (gen/return "")
    (gen/return "| a | b |")
    (gen/fmap (fn [body] (str/join "\n" (concat ["╭─ sh"] (map #(str "  " %) body) ["╰─"]))) (gen/vector gen-text 1 3))]))

(def ^:private gen-pane
  (gen/fmap #(vec (mapcat str/split-lines %)) (gen/vector gen-pane-line 1 25)))

;; The spec's own number, not v/wide-cols: a pane from 64 columns is a
;; desktop's, where a progress row's rest belongs under its text.
(def ^:private desktop-cols 64)

(defn- hang-at
  "Where the rest of a row like LINE starts in a pane COLS wide: under its
  own text, so a wide pane keeps a progress row's text column, except a
  narrow pane's progress row, under its kind."
  [line cols]
  (cond (re-find #"^\*" line) v/head-hang
        (re-find #"^   \d\d-\d\d " line) (if (< cols desktop-cols)
                                             v/narrow-progress-hang
                                             (count (re-find #"^   \d\d-\d\d \d\d:\d\d  \S+ +" line)))
        :else (count (re-find #"^ *(?:[-+] |\d+\. )?" line))))

(defn- chars-of [rows] (frequencies (remove #(Character/isWhitespace (char %)) (apply str rows))))

(def wrap-thread-property
  ;; Oracle, per row of the pane wrapped alone: the same characters in the
  ;; same row's group; no row past COLS unless it is one unbroken span; the
  ;; rest of a row hangs under its own text (hang-at) and starts no
  ;; heading. The whole pane is those groups, with a blank
  ;; before an ask's heading that follows text; a pane that fits is itself.
  (prop/for-all [lines gen-pane
                 ;; From 30 columns: a progress row's timestamp and kind take 26.
                 ;; Half the draws sit at desktop-cols' edge, where the hang moves.
                 cols (gen/one-of [(gen/choose 30 120) (gen/choose (dec desktop-cols) (inc desktop-cols))])]
    (let [framed (loop [[l & more] lines in false out []]
                   (if (nil? l) out (recur more (and (not (str/starts-with? l "╰─")) (or in (str/starts-with? l "╭─")))
                                           (conj out (or in (str/starts-with? l "╭─") (str/starts-with? l "╰─"))))))
          groups (map-indexed (fn [i l] (if (nth framed i) [l] (v/wrap-thread [l] cols))) lines)
          whole (v/wrap-thread lines cols)
          card? #(re-matches #"\*\* [af]\d+ .*" %)
          expected (vec (mapcat (fn [i l g] (concat (when (and (card? l) (pos? i) (not (str/blank? (nth lines (dec i))))) [""]) g))
                                (range) lines groups))]
      (and (= expected whole)
           (every? true?
                   (map (fn [l g fr]
                          (and (= (chars-of [l]) (chars-of g))
                               (or fr (str/starts-with? l "|") (= [l] g)
                                   (every? (fn [row] (or (<= (tern.varv.md/width row) cols)
                                                         (some #(and (str/includes? % " ") (> (tern.varv.md/width %) (- cols (hang-at l cols)))) (tern.varv.md/tokens row))))
                                           g))
                               (every? (fn [row] (and (= (count (re-find #"^ *" row)) (hang-at l cols))
                                                      (not (re-find #"^\*" row))))
                                       (rest g))))
                        lines groups framed))
           (let [fits (every? #(<= (tern.varv.md/width %) cols) lines)]
             ;; Only a pane that fits, with no blank row or card heading to
             ;; add a spacer around, must come back as it went in.
             (or (not fits) (some str/blank? lines) (some card? lines) (= lines whole)))))))

(def gen-page
  "A thread as varv sends it, each text in it a word of its own."
  (gen/let [section (gen/elements [:waiting :stopped :needs-attention :working :quiet])
            asks (gen/vector (gen/hash-map :kind (gen/elements [:question :review :action]) :options (gen/choose 0 3) :answer gen/boolean) 0 3)
            followups (gen/vector (gen/hash-map :evidence gen/boolean) 0 3)
            final (gen/one-of [(gen/return 0) (gen/choose 1 4)])
            [landed reason noted worker loading] (gen/vector gen/boolean 5)
            draft (gen/choose 0 3)
            events (gen/choose 0 4)
            finished (gen/elements ["done" "failed" "cancelled" nil])]
    {:section section :asks (map-indexed #(assoc %2 :id (str "a" %1)) asks) :followups (map-indexed #(assoc %2 :id (str "f" %1)) followups)
     :final final :landed landed :reason reason :noted noted :draft draft :worker worker :events (when-not loading events) :finished finished}))

(defn- page-input
  "Thread T as thread-page takes it: varv's subtree (varv.super.pane/org-thread) and the row it comes from."
  [{:keys [section asks followups final landed reason noted draft worker events finished]}]
  (let [line (if finished
               (str "W9 " finished (when landed ", landed abc123") (when reason ": thereason") (when noted ". Last note: thenote"))
               "thenews")]
    [(concat [(str "* " (str/upper-case (name section)) " T5 thetitle  working · 3h")]
             (if (or (seq asks) (seq followups))
               (concat
                (mapcat (fn [{:keys [id kind options answer]}]
                          (concat [(str "** " id " text-" id (when (not= :question kind) (str "  [" (name kind) "]")))]
                                  (when (= :review kind) [(str "   revision rev-" id "  evidence 12345678  A approve")])
                                  (for [i (range options)] (str "   " (inc i) ". option-" id "-" i (when (zero? i) "  (recommended)")))
                                  ["*** Details" (str "    details-" id) "*** Answer" (if answer (str "    answer-" id) "")]))
                        asks)
                (mapcat (fn [{:keys [id evidence]}]
                          (concat [(str "** " id " text-" id "  [follow-up · low]")
                                   (str "   Why: why-" id "  (from by-" id ")  a accept  d defer  x dismiss")
                                   "*** Details" (str "    details-" id)]
                                  (when evidence [(str "    evidence-" id)])))
                        followups))
               [(str "  " line)])
             (when (pos? final) (cons "** Last message from W9" (map #(str "   final-" %) (range final)))))
     {:row {:id "T5" :line line :asks asks :followups followups :worker (when worker "W9") :history ["W8" "W9"]
            :draft {:note (str/join "\n\n" (map #(str "draft-" %) (range draft)))}}
      :section section :latest "W9" :progress (when events (vec (for [i (range events)] (str "   12-22 06:09  note      event-" i))))}]))

(def thread-page-property
  (prop/for-all [t gen-page]
    (let [{:keys [section asks followups final landed reason noted draft events finished]} t
          lines (vec (apply v/thread-page (page-input t)))
          heads (v/outline lines)
          waits? (boolean (or (seq asks) (seq followups)))
          needs (some #(second (re-matches #"  Needs you: (.*)" %)) lines)
          times (fn [w] (count (re-seq (re-pattern (str "(?<![\\w-])" w "(?![\\w-])")) (str/join "\n" lines))))
          said? (pos? final)]
      (and
       ;; What it needs is the first row, and it counts what is open.
       (str/starts-with? (nth lines 1) "  Needs you: ")
       (= (+ (count asks) (count followups)) (reduce + 0 (map parse-long (re-seq #"\d+" needs))))
       (= (= "nothing" needs) (not (or waits? (= :needs-attention section))))
       ;; Your note, every line of it, is in that first part, so never folded.
       (= (map #(str "draft-" %) (range draft))
          (vec (re-seq #"draft-\d+" (str/join "\n" (take-while #(not (str/starts-with? % "** ")) lines)))))
       ;; Then the last message, the open cards, and the history last, folded.
       (= (concat ["T5"] (when said? ["Last message"]) (map :id asks) (map :id followups) ["History" "Worker"])
          (map #(last (str/split (:key %) #"/")) (remove #(> (:level %) 2) heads)))
       (every? (v/default-folds lines true) ["T5/History" "T5/Worker"])
       (= (+ (count asks) (count followups) (if (seq asks) 0 1)) (count (filter #(re-find #"^ +Keys: " %) lines)))
       ;; Each thing the thread says is on the page once.
       (every? #(= 1 (times %))
               (concat ["thetitle"] (for [i (range draft)] (str "draft-" i))
                       (for [i (range final)] (str "final-" i))
                       (for [i (range (or events 0))] (str "event-" i))
                       (for [{:keys [id]} (concat asks followups) w ["text-" "details-"]] (str w id))
                       (for [{:keys [id answer]} asks :when answer] (str "answer-" id))
                       (for [{:keys [id kind]} asks :when (= :review kind)] (str "rev-" id))
                       (for [{:keys [id options]} asks i (range options)] (str "option-" id "-" i))
                       (for [{:keys [id]} followups w ["why-" "by-"]] (str w id))
                       (for [{:keys [id evidence]} followups :when evidence] (str "evidence-" id))
                       (when (and finished (empty? asks)) (concat (when landed ["abc123"]) (when reason ["thereason"])))
                       (when (and finished noted (empty? asks) (not said?)) ["thenote"])
                       (when-not (or finished waits?) ["thenews"])))
       ;; The last message says what the Worker's last note said.
       (or (not said?) (zero? (times "thenote")))))))

(deftest thread-page-says-each-thing-once
  (holds? 400 thread-page-property 741))

(deftest wrap-thread-wraps-under-its-own-text
  (holds? 300 wrap-thread-property 706))

(let [{:keys [fail error]} (run-tests 'view-test)]
  (System/exit (if (zero? (+ fail error)) 0 1)))
