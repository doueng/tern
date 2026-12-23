;; Utkik's inbox as data: plain functions of utkik serve's maps, with no
;; editor in them, so plain snabb tests them (test/utkik/view_test.clj) and
;; tern.mod.utkik draws what they return. A thread comes from any source
;; (varv, agy, local, ...); its open decision cards are the level-2 headings.
(ns tern.utkik.view
  (:require [clojure.string :as str]
            [tern.varv.md :as md]
            [tern.varv.view :as vv]))

;; Threads and cards.

(def glyphs
  "Each status's mark in the list (utkik.core's :status)."
  {:on-you "●" :stuck "✖" :working "◐" :done "✓" :snoozed "◷" :quiet "·" :archived "▪"})

(def card-kinds #{:choice :approval :triage :draft})

(def filters
  "The source filter f cycles through: every source, then one each."
  [nil :ticket :varv :agy :obs :local])

(defn next-filter
  "The filter after F in `filters`; one not in it goes back to all."
  [f]
  (let [i (.indexOf ^java.util.List filters f)]
    (if (neg? i) nil (get filters (mod (inc i) (count filters))))))

(defn- kw [x] (when (some? x) (keyword (name x))))

(defn source-tag
  "The compact tag of SOURCE: [varv], [agy], [local], or the first five
  letters of another source's name. A thread T with :meta :ticket shows
  [NEON] or [OPUS] for its active executor."
  ([source]
   (let [n (if (some? source) (name source) "?")]
     (str "[" (subs n 0 (min 5 (count n))) "]")))
  ([source meta]
   (if-let [exec (get-in meta [:ticket :executor])]
     (case (kw exec)
       :agy "[NEON]"
       :varv "[OPUS]"
       (source-tag source))
     (source-tag source))))

(defn handle-of
  "Thread T's short display handle: :handle, else the external id, else what
  follows the source in its id."
  [t]
  (str (or (not-empty (str (:handle t "")))
           (not-empty (str (:external-id t "")))
           (second (str/split (str (:id t)) #":" 2))
           "?")))

(declare title-line heading-name)

(defn thread-key
  "The name of thread T's heading in an outline, tag:handle (varv:T12),
  read back from its title line so it matches what `outline` finds there."
  [t]
  (heading-name 1 (subs (title-line t 0) 2)))

(defn key-index
  "{thread-key id} of THREADS, so a heading leads back to its thread."
  [threads]
  (into {} (map (juxt thread-key :id)) threads))

(def live-states #{:open :drafted :deferred})

(defn live-card? [c] (contains? live-states (or (kw (:state c)) :open)))

(defn- card-order [c] [(or (some-> (:short-id c) str parse-long) Long/MAX_VALUE) (str (:short-id c))])

(defn open-cards
  "Thread T's live cards in short-id order."
  [t]
  (vec (sort-by card-order (filter live-card? (:cards t)))))

(defn card-by-id [t short-id] (some #(when (= (str short-id) (str (:short-id %))) %) (:cards t)))

(defn counts
  "[decisions triage]: thread T's open choice, approval and draft cards, and
  its open triage cards."
  [t]
  (let [cs (open-cards t)
        tri (count (filter #(= :triage (kw (:kind %))) cs))]
    [(- (count cs) tri) tri]))

(defn- epoch-ms [iso]
  (cond (nil? iso) nil
        (number? iso) (long iso)
        :else (try (.toEpochMilli (java.time.Instant/parse (str iso))) (catch Exception _ nil))))

(defn age
  "How long ago ISO was at NOW-MS: now, 5m, 3h, 2d; \"\" without a time."
  [iso now-ms]
  (if-let [t (epoch-ms iso)]
    (let [s (max 0 (quot (- now-ms t) 1000))]
      (cond (< s 60) "now" (< s 3600) (str (quot s 60) "m") (< s 86400) (str (quot s 3600) "h") :else (str (quot s 86400) "d")))
    ""))

(defn- one-line [s] (str/trim (str/replace (str s) #"\s+" " ")))

(defn- cut [s n] (let [s (str s)] (if (> (count s) n) (str (subs s 0 (max 0 (dec n))) "…") s)))

;; The thread list.

(defn row-right
  "Thread T's right column at NOW-MS: open cards (2? decisions, 1t triage), age."
  [t now-ms]
  (let [[n f] (counts t)]
    (str/trim (str (if (pos? n) (str n "?") "") (if (pos? f) (str " " f "t") "") " " (age (:updated-at t) now-ms)))))

(defn row-doc
  "Thread T at NOW-MS as the list doc row row-line's line stands for (tern.doc/list-blocks)."
  [t now-ms]
  {:id (handle-of t) :title (one-line (:title t)) :right (row-right t now-ms)
   :source (some-> (:source t) name) :status (kw (:status t)) :unseen (:unread t)})

(defn row-line
  "Thread T as one list line of WIDTH columns at NOW-MS: unseen dot, status,
  source/executor tag, handle, title, open cards (2? decisions, 1t triage) and age."
  [t width now-ms]
  (let [right (row-right t now-ms)
        rw (max 4 (count right))
        prefix (str (if (:unread t) "•" " ") (get glyphs (kw (:status t)) "·") " "
                    (format "%-7s" (source-tag (:source t) (:meta t))) " " (format "%-8s" (cut (handle-of t) 8)) " ")
        tw (max 8 (- width (count prefix) 1 rw))]
    (str prefix (format (str "%-" tw "s") (cut (one-line (:title t)) tw)) " " (format (str "%" rw "s") right))))

(defn group
  "The list group of a thread in BUCKET: :decide, :active, :snoozed, :quiet
  or :archived."
  [bucket]
  (case (kw bucket)
    :needs-decision :decide
    :snoozed :snoozed
    :quiet :quiet
    :archived :archived
    :active))

(def group-order {:decide 0 :active 1 :snoozed 2 :quiet 3 :archived 4})

(defn rows
  "The threads of DATA (utkik's :sections read) in list order, each with
  its :bucket: grouped (needs a decision, active, snoozed, quiet, archived),
  utkik's order kept within a group."
  [data]
  (->> (for [{:keys [bucket threads]} (:sections data) t threads] (assoc t :bucket (or (kw (:bucket t)) (kw bucket))))
       (map-indexed vector)
       (sort-by (fn [[i t]] [(group-order (group (:bucket t))) i]))
       (mapv second)))

(defn filter-source
  "DATA with only SOURCE's threads (all when SOURCE is nil); sections left
  empty go."
  [data source]
  (if (nil? source)
    data
    (let [s (kw source)]
      (assoc data :sections (vec (for [sec (:sections data)
                                       :let [ts (filterv #(= s (kw (:source %))) (:threads sec))]
                                       :when (seq ts)]
                                   (assoc sec :threads ts)))))))

(def legend "● you  ◐ working  ✖ stuck  ✓ done  ◷ snoozed  · quiet  • new")

(defn list-lines
  "The thread list of DATA at WIDTH and NOW-MS, archived ones as one row
  unless SHOW-ARCHIVED: {:lines :ids :doc}, IDS the thread id on each line
  (or :archived, or nil). A blank line parts the groups. Optional POLICY
  appends the inferred accept-mode to the legend."
  ([data width now-ms show-archived] (list-lines data width now-ms show-archived nil))
  ([data width now-ms show-archived policy]
   (let [rs (rows data)
         archived (filter #(= :archived (group (:bucket %))) rs)
         live (remove #(= :archived (group (:bucket %))) rs)
         line (fn [t] [(row-line t width now-ms) (:id t) (row-doc t now-ms)])
         mode (some-> (:accept-mode policy) name)
         leg (if mode (str legend "   mode:" mode) legend)
         shown (concat (apply concat (interpose [["" nil nil]] (for [g (partition-by (comp group :bucket) live)] (map line g))))
                       (when (seq archived)
                         (cons [(str "  " (if show-archived "▾" "▸") " " (count archived) " archived") :archived [:archived (count archived) show-archived]]
                               (when show-archived (map line archived))))
                       [["" nil nil] [leg nil [:legend leg]]])]
     {:lines (mapv first shown) :ids (mapv second shown) :doc (mapv #(nth % 2) shown)})))

(defn shown-ids
  "The thread ids the list of DATA shows, in order."
  [data show-archived]
  (vec (for [t (rows data) :when (or show-archived (not= :archived (group (:bucket t))))] (:id t))))

(defn waiting-ids
  "The threads of DATA that wait on a decision, in list order."
  [data]
  (vec (for [t (rows data) :when (or (= :needs-decision (:bucket t)) (= :on-you (kw (:status t))) (pos? (first (counts t))))] (:id t))))

(def choose
  "The thread to select after a reload (tern.varv.view/choose)."
  vv/choose)

;; A thread as an Org outline.

(defn- time-of [iso]
  (when-let [ms (epoch-ms iso)]
    (.format (java.time.format.DateTimeFormatter/ofPattern "MM-dd HH:mm")
             (.atZone (java.time.Instant/ofEpochMilli ms) (java.time.ZoneId/systemDefault)))))

(defn- option-label [o] (one-line (if (map? o) (or (:label o) (:text o) (pr-str o)) o)))

(defn recommended-index
  "The 1-based option CARD recommends, or nil."
  [card]
  (let [r (:recommended card)
        opts (vec (:options card))]
    (cond (integer? r) (when (<= 1 r (count opts)) r)
          (some? r) (some (fn [i] (when (= (one-line r) (option-label (opts (dec i)))) i)) (range 1 (inc (count opts))))
          :else nil)))

(defn- body-lines
  "Markdown TEXT under a heading of LEVEL, as Org lines wrapped to COLS."
  [text level cols]
  (if (str/blank? (str text)) [] (md/convert (str text) {:level level :cols cols})))

(defn card-lines
  "Open CARD as a level-2 subtree: its heading, options, meta, Details and
  Answer."
  [card cols]
  (let [kind (or (kw (:kind card)) :choice)
        [first-line & more] (str/split-lines (str (:text card)))
        details (str/join "\n" (remove str/blank? [(str/join "\n" more) (str (:details card ""))]))
        draft (:draft card)
        rec (recommended-index card)
        picked (:option draft)
        meta (case kind
               :approval (let [sm (:stale-meta card)
                               rev (or (:revision sm) (:rev sm) (:sha sm) (:revision card))
                               ev (or (:evidence card) (:evidence-sha sm))]
                           [(str "   " (str/join "  " (remove nil? [(when rev (str "revision " rev)) (when ev (str "evidence " ev)) "A approve"])))])
               :triage [(str "   Why: " (if (str/blank? (str (:why card))) "—" (one-line (:why card)))
                             (when-let [s (:severity card)] (str "  severity " (name s)))
                             (when-let [d (or (:due card) (some-> (:due-at card) (#(when (number? %) (subs (str (java.time.Instant/ofEpochMilli %)) 0 10)))))]
                               (str " · due " d))
                             "  a accept  d defer  x dismiss")]
               [])]
    (vec (concat [(str "** " (:short-id card) " " (one-line first-line) "  [" (name kind) "]")]
                 (for [[i o] (map-indexed vector (:options card))
                       :let [n (inc i)]]
                   (str "   " n ". " (option-label o) (when (= n rec) "  (recommended)") (when (= n picked) "  <- picked")))
                 meta
                 (when-not (str/blank? details) (cons "*** Details" (body-lines details 3 cols)))
                 (when (not= :triage kind)
                   (cons "*** Answer" (when-let [x (:text draft)] (map #(str "    " %) (str/split-lines x)))))))))

(defn- tokens [n] (if (>= n 1000) (format "%.1fk" (/ n 1000.0)) (str n)))

(defn agy-tag
  "The compact tag of thread T's :meta :agy, or nil: who drives it (acp,
  kaj, detached), its model-effort and mode, and its last turn's tokens."
  [t]
  (when-let [{:keys [owner model effort mode usage]} (get-in t [:meta :agy])]
    (let [{:keys [inputTokens outputTokens totalTokens]} usage
          tok (if (number? totalTokens) totalTokens
                  (when (some number? [inputTokens outputTokens])
                    (reduce + (filter number? [inputTokens outputTokens]))))
          s (str/join " " (remove str/blank? [(some-> owner name)
                                              (str/join "-" (remove str/blank? [(one-line model) (one-line effort)]))
                                              (some-> mode name one-line)
                                              (when tok (str (tokens tok) " tok"))]))]
      (when-not (str/blank? s) (cut s 40)))))

(defn ticket-tag
  "Compact tag of thread T's :meta :ticket, or nil: executor (NEON/OPUS),
  phase, parent link, and short spec SHA."
  [t]
  (when-let [{:keys [phase executor parent spec-sha]} (get-in t [:meta :ticket])]
    (let [who (case (kw executor) :agy "NEON" :varv "OPUS" nil)
          s (str/join " " (remove str/blank? [who
                                              (some-> phase name)
                                              (when parent (str "<-" parent))
                                              (when (and spec-sha (pos? (count (str spec-sha))))
                                                (str "spec:" (subs (str spec-sha) 0 (min 8 (count (str spec-sha))))))]))]
      (when-not (str/blank? s) (cut s 44)))))

(defn title-line
  "Thread T's level-1 heading at NOW-MS: bucket, source, handle, title,
  then status, ticket/agy tag, project and age."
  [t now-ms]
  (let [bucket (str/upper-case (name (or (kw (:bucket t)) :quiet)))
        tail (str/join " · " (remove str/blank? [(some-> (:status t) name) (ticket-tag t) (agy-tag t) (cut (one-line (:project t)) 16) (age (:updated-at t) now-ms)]))]
    (str "* " bucket " " (source-tag (:source t) (:meta t)) " " (handle-of t) " " (one-line (:title t)) (when-not (str/blank? tail) (str "  " tail)))))

(defn last-message
  "[from text] of thread T's latest word: its :final, else its last message,
  else its preview."
  [t]
  (let [m (last (:messages t))]
    (cond (not (str/blank? (str (:final t)))) [(:final-from t) (:final t)]
          m [nil (:text m)]
          (not (str/blank? (str (:preview t)))) [nil (:preview t)])))

(defn progress-lines
  "The last N of thread T's messages as timeline lines, or nil when T came
  without its messages."
  [t n]
  (when (contains? t :messages)
    (let [ms (take-last n (:messages t))]
      (if (empty? ms)
        ["   nothing yet"]
        (vec (for [{:keys [from text at]} ms]
               (format "   %s  %-9s %s" (or (time-of at) "--") (name (or from :them)) (cut (one-line text) 120))))))))

(defn thread-lines
  "Thread T as an Org outline at NOW-MS, Markdown wrapped to COLS: its
  heading, trouble, open cards, draft note, last message and progress."
  [t {:keys [now cols progress] :or {progress 8}}]
  (let [[from text] (last-message t)
        note (get-in t [:draft :text])]
    (vec (concat [(title-line t now)]
                 (when-let [tr (:trouble t)] [(str "  trouble: " (one-line tr))])
                 (mapcat #(card-lines % cols) (open-cards t))
                 (when-not (str/blank? (str note)) (cons "** Draft note" (map #(str "   " %) (str/split-lines note))))
                 (when-not (str/blank? (str text))
                   (cons (str "** Last message" (when-not (str/blank? (str from)) (str " from " from))) (body-lines text 2 cols)))
                 ["** Progress"]
                 (or (progress-lines t progress) ["   …"])))))

(defn outline-lines
  "Every thread of DATA, in list order, as one outline (gv)."
  [data opts show-archived]
  (vec (mapcat #(thread-lines % opts)
               (filter #(or show-archived (not= :archived (group (:bucket %)))) (rows data)))))

;; RET: where a thread's :jump leads.

(defn agy-dirs
  "Where a new agy thread may start, likeliest first: HERE, then the
  directories DATA's threads ran in, most recently updated first, each once."
  [data here]
  (->> (rows data)
       (sort-by #(str (:updated-at %)) #(compare %2 %1))
       (keep #(get-in % [:jump :cwd]))
       (cons here)
       (map #(str/trim (str %)))
       (filter #(str/starts-with? % "/"))
       distinct
       vec))

(defn sh-quote [s] (str "'" (str/replace (str s) "'" "'\\''") "'"))

(defn- tab-slot
  "The 1-based slot of the Kaj tab in TABS (kaj ctl status's :tabs) whose
  id (or paired pane) is PANE, else whose title holds NEEDLE."
  [tabs pane needle]
  (let [ix (map-indexed vector tabs)]
    (or (when-not (str/blank? (str pane))
          (some (fn [[i t]] (when (some #(= (str pane) (str %)) [(:id t) (:pair_id t)]) (inc i))) ix))
        (when-not (str/blank? (str needle))
          (some (fn [[i t]] (when (str/includes? (str (:title t)) (str needle)) (inc i))) ix)))))

(defn jump-action
  "What opening a thread does with its JUMP: [:varv thread] (its Worker in
  tern.mod.varv, when VARV?), [:kaj-select slot] (a live Kaj tab), [:kaj-new
  cwd command] (a new Kaj tab), [:url url] or [:message text]. TABS is kaj
  ctl status's :tabs; EXT is the thread's external id."
  [jump {:keys [tabs varv? ext]}]
  (let [kind (kw (:kind jump))]
    (case kind
      (:varv-thread :varv-worker :varv)
      (let [th (or (:thread jump) (:id jump) ext)]
        (if varv? [:varv (str th)] [:message (str th ": tern.mod.varv is not loaded, so its Worker cannot open here")]))

      :agy
      (let [conv (str (or (:conversation jump) (:conversation-id jump) (:id jump) ext))
            short (subs conv 0 (min 8 (count conv)))]
        ;; :kaj-pane is the pane utkik-agy-hook saw the agy in, so it names
        ;; a bare agy too, whose tab title has no conversation id.
        (if-let [slot (or (tab-slot tabs (:kaj-pane jump) nil) (tab-slot tabs (:pane jump) short))]
          [:kaj-select slot]
          [:kaj-new (:cwd jump) (str "agy --conversation " (sh-quote conv))]))

      :kaj-pane
      (if-let [slot (tab-slot tabs (:pane jump) nil)]
        [:kaj-select slot]
        [:message (str "Kaj pane " (:pane jump) " is gone")])

      :cmd
      (let [cmd (or (:cmd jump) (some->> (:argv jump) seq (map sh-quote) (str/join " ")))]
        (if (str/blank? (str cmd)) [:message "nothing to run"] [:kaj-new (:cwd jump) (str cmd)]))

      :url
      (if (str/blank? (str (:url jump))) [:message "no URL"] [:url (str (:url jump))])

      [:message (if (nil? jump) "nothing to open" (str "cannot open a " (pr-str (:kind jump)) " jump"))])))

;; Outlines: headings, keys, folds and where the cursor is.

(def heading vv/heading)

(def option-at
  "The 1-based option number of a card's option line, or nil."
  vv/option-at)

(defn card-heading
  "[short-id kind] of a level-2 heading TITLE that is a card, or nil."
  [title]
  (when-let [[_ sid kind] (re-matches #"(\S+) .*  \[(choice|approval|triage|draft)\](?: …)?" (str title))]
    [sid (keyword kind)]))

(defn heading-name
  "The part of a heading that names it under its parent: a thread's
  source:handle, a card's short id, else its words."
  [level title]
  (let [title (str/replace (str title) #" …$" "")]
    (cond (= 1 level) (if-let [[_ src h] (re-find #"^[A-Z-]+ \[([^\]]+)\] (\S+)" title)] (str src ":" h) title)
          (and (= 2 level) (card-heading title)) (first (card-heading title))
          (str/starts-with? title "Last message") "Last message"
          :else title)))

(defn outline
  "Each heading of LINES as {:line :level :key :end :card}: KEY is the path
  of names from the top (\"varv:T12/3/Details\"), END the line after its
  subtree, CARD [short-id kind] on a card heading."
  [lines]
  (let [lines (vec lines)
        hs (loop [i 0 stack [] out []]
             (if (= i (count lines))
               out
               (if-let [[level title] (heading (lines i))]
                 (let [stack (conj (vec (take-while #(< (:level %) level) stack)) {:level level :name (heading-name level title)})]
                   (recur (inc i) stack (conj out {:line i :level level :key (str/join "/" (map :name stack))
                                                   :card (when (= 2 level) (card-heading title))})))
                 (recur (inc i) stack out))))]
    (vec (for [[k h] (map-indexed vector hs)]
           (assoc h :end (or (some #(when (<= (:level %) (:level h)) (:line %)) (subvec hs (inc k))) (count lines)))))))

(defn fold-view
  "LINES with the subtrees of the headings whose keys are in FOLDED hidden:
  {:lines the visible lines, :src the source line of each}. A folded heading
  that hides anything ends in \" …\"."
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
  "The headings folded when first seen: every Details; outside the split
  view also each Last message and Progress, archived threads and threads
  with no open card."
  [lines split?]
  (let [o (outline lines)
        carded (set (keep #(when (:card %) (first (str/split (:key %) #"/"))) o))]
    (set (for [{:keys [key level line]} o
               :let [title (second (heading (nth lines line)))]
               :when (cond (str/ends-with? key "/Details") true
                           (or (str/ends-with? key "/Last message") (str/ends-with? key "/Progress")) (not split?)
                           (= 1 level) (and (not split?) (or (str/starts-with? title "ARCHIVED ") (not (carded key))))
                           :else false)]
           key))))

(defn key-at
  "The key of the heading at or above source line I."
  [lines i]
  (:key (last (filter #(<= (:line %) i) (outline lines)))))

(defn thread-at
  "The thread key (source:handle) whose subtree holds source line I."
  [lines i]
  (some-> (key-at lines i) (str/split #"/") first))

(defn card-at
  "[short-id kind] of the card whose subtree holds source line I, or nil."
  [lines i]
  (:card (last (filter #(and (= 2 (:level %)) (<= (:line %) i) (< i (:end %))) (outline lines)))))

(defn subtree
  "The subtree of the heading KEY in LINES, or nil."
  [lines key]
  (when-let [h (some #(when (= key (:key %)) %) (outline lines))]
    (subvec (vec lines) (:line h) (:end h))))

(defn first-card-line
  "The index of the first card heading among view lines VL, or nil."
  [vl]
  (some (fn [[i l]] (when (and (str/starts-with? l "** ") (card-heading (subs l 3))) i)) (map-indexed vector vl)))
