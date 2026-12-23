(ns doc-test
  "tern.doc, property tests: the blocks SGTG v2 lays out say what each line
  of the Inbox's views is. Plain snabb runs them:
  snabb -cp src/clj test/doc_test.clj [trials] (PROP_SEED replays,
  TERN_PBT_SCALE multiplies the trials)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [tern.doc :as doc]
            [tern.utkik.view :as uv]
            [tern.varv.view :as vv]))

(def trials (or (some-> *command-line-args* first parse-long) 200))

(defn- holds? [n p default-seed]
  (let [seed (or (some-> (System/getenv "PROP_SEED") parse-long) default-seed)
        n (* n (max 1 (or (some-> (System/getenv "TERN_PBT_SCALE") parse-long) 1)))
        r (tc/quick-check n p {:seed seed})]
    (is (:pass? r)
        (str "seed=" (:seed r) " shrunk=" (pr-str (get-in r [:shrunk :smallest]))
             " replay: PROP_SEED=" (:seed r) " snabb -cp src/clj test/doc_test.clj"))
    r))

(defn- covers?
  "Blocks BS stand for lines [0, N) once each, in order: what set-doc!
  needs to map a cursor line to its block (doc.zig's Doc.finish)."
  [bs n]
  (and (= (map #(nth % 1) bs) (reductions + 0 (map #(nth % 2) (butlast bs))))
       (= n (reduce + (map #(nth % 2) bs)))
       (every? #(pos? (nth % 2)) bs)))

;; Round trip: an outline as items, written as the views write them, read
;; back as the same items. Swarm: each case draws which kinds it has.

(def gen-word (gen/fmap str/join (gen/vector (gen/elements (conj (mapv str "abcdefxyzABC019漢字é/:._") "🎉")) 1 10)))
(def gen-text (gen/fmap #(str/join " " %) (gen/vector gen-word 1 8)))

(def gen-mark
  "Org text and what it reads as, to follow an item's own text."
  (gen/let [w (gen/fmap #(str "b" % "e") gen-text) m (gen/elements ["*" "~" "=" :link nil]) after (gen/elements ["" "," " x"])]
    (case m nil ["" ""] :link [(str " [[https://x.org/a][" w "]]" after) (str " " w after)] [(str " " m w m after) (str " " w after)])))

(def kinds [:heading :card :option :kv :section :progress :prose :bullet :code :blank])

(defn- gen-item [kind]
  (case kind
    :heading (gen/hash-map :kind (gen/return :heading)
                           :bucket (gen/elements ["WAITING" "QUIET" "ARCHIVED" "NEEDS-DECISION" "WORKING"])
                           :src (gen/elements [nil "varv" "agy" "local"])
                           :id (gen/fmap #(str "T" %) gen/nat) :title gen-text
                           :tail (gen/elements ["" "working · now" "done · 9d" "stuck · acp · 3h"])
                           :folded gen/boolean)
    :card (gen/hash-map :kind (gen/return :card) :level (gen/choose 2 4)
                        :id (gen/one-of [(gen/fmap #(str "a" %) gen/nat) (gen/fmap #(str "f" %) gen/nat) (gen/fmap str gen/nat)])
                        :type (gen/elements [nil "choice" "approval" "triage" "draft"])
                        :text gen-text :folded gen/boolean)
    :option (gen/hash-map :kind (gen/return :option) :n (gen/choose 1 9) :text gen-text :rec gen/boolean :pick gen/boolean)
    :kv (gen/hash-map :mark gen-mark :kind (gen/return :kv) :k (gen/elements ["Why" "trouble" "Due"]) :v gen-text)
    :section (gen/hash-map :kind (gen/return :section) :level (gen/choose 2 4)
                           :title (gen/elements ["Details" "Answer" "Progress" "Last message from W1" "Worker" "History  3 events"]) :folded gen/boolean)
    :progress (gen/hash-map :mark gen-mark :kind (gen/return :progress) :time (gen/elements ["12-21 13:04" "13:04" "--"])
                            :who (gen/elements ["W1" "you" "them"]) :text gen-text)
    :prose (gen/hash-map :mark gen-mark :kind (gen/return :prose) :rows (gen/vector gen-text 1 3))
    ;; A row such as "3. x" under a bullet is a list inside it, not its text;
    ;; one such as "Note: x" is its text, not a key and value.
    :bullet (gen/hash-map :mark gen-mark :kind (gen/return :bullet)
                          :subs (gen/one-of [(gen/return []) (gen/vector gen-text 1 2)])
                          :rows (gen/fmap (fn [[r & more]] (into [r] (map #(if (re-find #"^\d+[.)] " %) (str "(" %) %)) more))
                                          (gen/vector (gen/one-of [gen-text (gen/fmap #(str "Note: " %) gen-text)]) 1 3)))
    :code (gen/hash-map :kind (gen/return :code) :lang (gen/elements ["clojure" "result" "sh"])
                        :body (gen/vector gen-text 0 3))
    :blank (gen/return {:kind :blank})))

(def gen-items
  (gen/let [ks (gen/not-empty (gen/set (gen/elements kinds)))
            ks (gen/return (conj (vec ks) :heading))
            items (gen/vector (gen/bind (gen/elements ks) gen-item) 1 30)]
    (into [{:kind :heading :bucket "WAITING" :src nil :id "T1" :title "t" :tail "" :folded false}] items)))

(defn- write-items
  "ITEMS as the views write them: each item's lines, and the item as the
  reader is to read it back (its context decides an option, kv or progress
  row; elsewhere such a line is prose)."
  [items]
  (loop [[it & more] items ctx nil level 1 cards [] out []]
    (if (nil? it)
      out
      (let [ind (apply str (repeat (inc level) " "))
            [org reads] (:mark it)
            marked (fn [rows] (update (vec rows) (dec (count rows)) str org))
            fold (fn [s f] (if f (str s " …") s))]
        (case (:kind it)
          :heading (let [{:keys [bucket src id title tail folded]} it]
                     (recur more :heading 1 []
                            (conj out [[(fold (str "* " bucket " " (when src (str "[" src "] ")) id " " title (when (seq tail) (str "  " tail))) folded)]
                                       {:kind "heading" :s [(str id " " title) tail (or src "")] :folded folded :depth 0}])))
          :card (let [{:keys [level id type text folded]} it
                      cards (conj (filterv #(< % level) cards) level)]
                  (recur more :card level cards
                         (conj out [[(fold (str (apply str (repeat level "*")) " " id " " text (when type (str "  [" type "]"))) folded)]
                                    {:kind "card" :s [id text] :depth (count cards) :folded folded}])))
          :section (let [{:keys [level title folded]} it
                         cards (filterv #(< % level) cards)
                         done (some-> (last (filter #(= "heading" (:kind %)) (map second out))) :s second (str/starts-with? "done"))
                         said ({"Last message from W1" [(if done "Outcome" "Last message") "W1"] "History  3 events" ["History" "3 events"]} title [title ""])]
                     (recur more (if (#{"Progress" "History"} (first said)) :progress :section) level cards
                            (conj out [[(fold (str (apply str (repeat level "*")) " " title) folded)]
                                       {:kind "section" :s said :depth (count cards) :folded folded}])))
          :option (if (= ctx :card)
                    (let [{:keys [n text rec pick]} it]
                      (recur more ctx level cards
                             (conj out [[(str ind n ". " text (when rec "  (recommended)") (when pick "  <- picked"))]
                                        {:kind "option" :s [(str n ".") text] :flags (+ (if rec 1 0) (if pick 2 0)) :depth (count cards)}])))
                    (recur more ctx level cards out))
          :kv (if (#{:card :heading} ctx)
                (recur more ctx level cards (conj out [[(str ind (:k it) ": " (:v it) org)] {:kind "kv" :s [(:k it) (str (:v it) reads)] :depth (count cards)}]))
                (recur more ctx level cards out))
          :progress (if (= ctx :progress)
                      (let [{:keys [time who text]} it]
                        (recur more ctx level cards (conj out [[(str (format "%s%s  %-9s %s" ind time who text) org)] {:kind "progress" :s [time who (str text reads)] :depth (count cards)}])))
                      (recur more ctx level cards out))
          ;; A paragraph after prose would join it: a blank parts them. The
          ;; "(" keeps a line from reading as an option, a list item or a
          ;; "key: value", which the text alone cannot tell from prose.
          :prose (recur more ctx level cards
                        (conj out [[""] {:kind "blank"}] [(marked (map #(str ind "(" %) (:rows it))) {:kind "prose" :s [(str (str/join " " (map #(str "(" %) (:rows it))) reads) ""] :depth (count cards)}]))
          :bullet (recur more ctx level cards
                         (into (conj out [[""] {:kind "blank"}]
                                     [(marked (into [(str ind "- " (first (:rows it)))] (map #(str ind "  " %) (rest (:rows it)))))
                                      {:kind "prose" :s [(str (str/join " " (:rows it)) reads) "- "] :depth (count cards)}])
                               (map (fn [s] [[(str ind "  - " s)] {:kind "prose" :s [s "- "] :depth (count cards)}]) (:subs it))))
          :code (recur more ctx level cards
                       (conj out [(vec (concat [(str ind "╭─ " (:lang it))] (map #(str ind "  " %) (:body it)) [(str ind "╰─")]))
                                  {:kind "code" :s [(:lang it) (str/join "\n" (:body it))] :depth (count cards)}]))
          :blank (recur more ctx level cards (conj out [[""] {:kind "blank"}])))))))

(defn- seen
  "Block B as the model's item says it."
  [b want]
  (let [[kind _ _ depth _ flags _ & strs] b]
    (cond-> {:kind kind}
      (not= kind "blank") (assoc :s (vec (take (count (:s want)) strs)) :depth depth)
      (contains? want :folded) (assoc :folded (pos? (bit-and flags doc/flag-folded)))
      (contains? want :flags) (assoc :flags flags))))

(deftest round-trip
  ;; Promise: each item an Inbox view writes comes back as one block of
  ;; its kind, with its strings, its nesting in cards and its marks.
  ;; Oracle: the items the lines were written from.
  (holds? trials
          (prop/for-all [items gen-items]
            (let [written (write-items items)
                  lines (vec (mapcat first written))
                  bs (doc/org-blocks lines)]
              (and (covers? bs (count lines))
                   (= (count bs) (count written))
                   (= (mapv second written)
                      (mapv seen bs (map second written))))))
          712))

(def gen-piece
  "A stretch of Org text as [marked text style], as a Worker's message has it."
  (gen/let [w (gen/fmap #(str "b" % "e") gen-text) style (gen/elements [nil "b" "c" "l" :bare]) code (gen/elements ["~" "=" "`"])]
    (case style
      nil [w w nil]
      "b" [(str "*" w "*") w "b"]
      "c" (let [w (if (= "=" code) (str "/bin/" w) w)] [(str code w code) w "c"])
      "l" [(str "[[file:/x/y][" w "]]") w "l"]
      (let [path (str (if (= "~" code) "~/guix/" "/home/") (str/replace w " " "-"))] [path path "l"]))))

(deftest runs-name-the-marked-text
  ;; Promise: no mark shows, and each run covers exactly the text that was
  ;; marked, in bytes, with its style. Oracle: the pieces the text was
  ;; written from.
  (let [bytes-of #(.getBytes ^String % "UTF-8")
        home-then-code (atom 0)]
    (holds? (* 5 trials)
            (prop/for-all [ps (gen/vector gen-piece 1 6)]
              ;; gen-word can spell a path of its own, which is a link too.
              (let [ps (map (fn [[org text style :as p]] (if-not (contains? #{nil "b"} style) p (let [t (str/replace text "/" "-")] [(if style (str "*" t "*") t) t style]))) ps)
                    [text runs] (doc/styled (str/join ", " (map first ps)))
                    bs (vec (bytes-of text))]
                (when (re-find #"~/guix/.*, ~b.*e~" (str/join ", " (map first ps))) (swap! home-then-code inc))
                (and (= text (str/join ", " (map second ps)))
                     (= (for [[_ t style] ps :when style] [(vec (bytes-of t)) style])
                        (for [[at n style] (partition 3 (remove str/blank? (str/split runs #" ")))
                              :let [at (parse-long at)]]
                          [(subvec bs at (+ at (parse-long n))) style])))))
            741)
    (is (> @home-then-code (quot trials 20)) "reach: ~code~ after a path under ~")))

(deftest wrapped-pane
  ;; Promise: the varv thread pane, wrapped to its window for the cell grid
  ;; and folded, lays out as the whole lines it was wrapped from. Oracle
  ;; (metamorphic): the unwrapped pane's own blocks, but for the blanks the
  ;; wrap puts above cards. Only headings with a body fold.
  ;; The items are varv's: no source badge, cards a12 and f3.
  (let [rests (atom 0)]
    (holds? trials
            (prop/for-all [items gen-items cols (gen/choose 40 120) fold-seed (gen/vector gen/boolean 40)]
              (let [items (map #(cond-> (dissoc % :src)
                                 (contains? % :folded) (assoc :folded false)
                                 (= :card (:kind %)) (update :id (fn [id] (if (parse-long id) (str "a" id) id))))
                               items)
                    lines (vec (mapcat first (write-items items)))
                    heads (vv/outline lines)
                    bare (set (keep #(when (= (:end %) (inc (:line %))) (:key %)) heads))
                    folds (set (keep (fn [[h f]] (when (and f (not (bare (:key h)))) (:key h))) (map vector heads (concat fold-seed (repeat false)))))
                    pane (vv/wrap-thread lines cols)
                    {vl :lines src :src} (vv/fold-view pane folds)
                    bs (doc/org-blocks vl (mapv (:origins (meta pane)) src))
                    said (fn [bs] (->> bs (remove #(= "blank" (first %))) (map #(into [(first %)] (subvec % 3)))))]
                (swap! rests + (count (filter nil? (:origins (meta pane)))))
                (and (= (count pane) (count (:origins (meta pane))))
                     (covers? bs (count vl))
                     (= (said (doc/org-blocks (:lines (vv/fold-view lines folds)))) (said bs)))))
            715)
    (is (> @rests trials) "reach: rows wrapped")))

;; The real views: utkik's thread outline and both thread lists.

(def gen-card
  (gen/let [kind (gen/elements [:choice :approval :triage :draft])
            text gen-text
            options (gen/vector gen-word 0 4)
            rec (gen/one-of [(gen/return nil) (gen/choose 1 4)])]
    (cond-> {:kind kind :state :open :text text :options (if (= kind :triage) [] options)}
      rec (assoc :recommended rec)
      (= kind :triage) (assoc :why text))))

(def gen-thread
  (gen/let [id gen/nat
            source (gen/elements [:varv :agy :local :github])
            status (gen/elements [:on-you :stuck :working :done :quiet])
            bucket (gen/elements [:needs-decision :active :quiet :archived])
            title gen-text
            unread gen/boolean
            cards (gen/vector gen-card 0 4)
            msgs (gen/vector (gen/hash-map :from (gen/elements [:you :them]) :text gen-text) 0 3)]
    {:id (str (name source) ":T" id) :source source :status status :bucket bucket :title title :unread unread
     :cards (vec (map-indexed #(assoc %2 :short-id (inc %1)) cards)) :messages msgs
     :updated-at "2026-12-21T12:00:00Z"}))

(deftest utkik-thread
  ;; Promise: a thread's outline shows each open card as a card block with
  ;; its id, its kind's accent and its options, the recommended one marked.
  ;; Oracle: the thread's cards.
  (holds? trials
          (prop/for-all [t gen-thread cols (gen/choose 20 200)]
            (let [lines (uv/thread-lines t {:now 1800000000000 :cols cols})
                  bs (doc/org-blocks lines)
                  cards (filter #(= "card" (first %)) bs)
                  open (uv/open-cards t)]
              (and (covers? bs (count lines))
                   (= (map #(str (:short-id %)) open) (map #(nth % 7) cards))
                   (= (map #(name (:kind %)) open) (map #(nth % 4) cards))
                   (every? true?
                           (for [c open
                                 :let [i (.indexOf ^java.util.List (vec cards) (nth cards (.indexOf ^java.util.List (vec open) c)))
                                       start (nth (nth cards i) 1)
                                       opts (->> bs (drop-while #(<= (nth % 1) start)) (take-while #(not (#{"card" "section" "heading"} (first %)))) (filter #(= "option" (first %))))]]
                             (and (= (count (:options c)) (count opts))
                                  (= (some-> (uv/recommended-index c) str (str "."))
                                     (some #(when (pos? (bit-and (nth % 5) doc/flag-recommended)) (nth % 7)) opts))))))))
          713))

(deftest thread-lists
  ;; Promise: a list's doc has one block per line, and each thread's row
  ;; names that thread, in the list's order, with its status as its tone
  ;; and its unread mark.
  ;; Oracle: the list's own :ids and the threads.
  (holds? trials
          (prop/for-all [ts (gen/vector gen-thread 0 12) width (gen/choose 30 200) archived gen/boolean]
            (let [ts (vec (vals (into {} (map (juxt :id identity)) ts)))
                  data {:sections [{:bucket :active :threads ts}]}
                  {:keys [lines ids] rows :doc} (uv/list-lines data width 1800000000000 archived)
                  bs (doc/list-blocks rows)
                  by-id (into {} (map (juxt :id identity)) ts)
                  vrows (map-indexed (fn [i t] {:id (str "T" i) :title (:title t) :status (:status t) :section (if (= :archived (:bucket t)) :archived :waiting) :asks [] :age "1h" :unseen (:unread t)}) ts)
                  vl (vv/list-lines vrows width archived)
                  vbs (doc/list-blocks (:doc vl))]
              (and (covers? bs (count lines))
                   (covers? vbs (count (:lines vl)))
                   (every? true? (for [[b id] (map vector bs ids) :when (string? id)]
                                   (let [t (by-id id)]
                                     (and (= "row" (first b)) (= (uv/handle-of t) (nth b 7)) (= (name (:status t)) (nth b 4))
                                          (= (name (:source t)) (nth b 10))
                                          (= (:unread t) (pos? (bit-and (nth b 5) doc/flag-unseen)))))))
                   (= (keep #(when (= "row" (first %)) [(nth % 7) (pos? (bit-and (nth % 5) doc/flag-unseen))]) vbs)
                      (let [unseen (into {} (map (juxt :id :unseen)) vrows)]
                        (map (juxt identity unseen) (filter string? (:ids vl))))))))
          714))

(def gen-varv-thread-page
  (gen/let [section (gen/elements [:waiting :stopped :followups :needs-attention :working :quiet])
            execution (gen/elements [:working :done :stuck :none nil])
            title gen-text
            asks (gen/vector
                  (gen/let [kind (gen/elements [:question :review :action])
                            text gen-text
                            opts (gen/vector gen-text 0 3)
                            rec-idx (gen/one-of [(gen/return nil) (gen/choose 0 2)])
                            pick-idx (gen/one-of [(gen/return nil) (gen/choose 0 2)])
                            details (gen/one-of [(gen/return nil) (gen/return "See `foo` and **bar**\n```sh\necho hi\n```")])
                            ans (gen/one-of [(gen/return nil) gen-text])]
                    {:kind kind :text text :opts opts :rec-idx rec-idx :pick-idx pick-idx :details details :ans ans})
                  0 3)
            followups (gen/vector
                       (gen/hash-map :title gen-text
                                     :severity (gen/elements [:high :medium :low])
                                     :why gen-text
                                     :brief gen-text
                                     :by (gen/elements ["W1" "W2"]))
                       0 2)
            final (gen/elements [nil :loading "Done with **bold** and `code`.\n\n**Next**\n- item one\n- item two"])
            note (gen/one-of [(gen/return nil) gen-text])
            progress (gen/one-of [(gen/return nil) (gen/return [])
                                  (gen/vector (gen/hash-map :time (gen/return "12-22 10:00")
                                                            :kind (gen/elements ["note" "milestone" "finished"])
                                                            :text gen-text)
                                              1 4)])
            cols (gen/choose 36 120)
            fold-seed (gen/vector gen/boolean 20)]
    (let [asks (vec (map-indexed (fn [i {:keys [kind text opts rec-idx pick-idx details ans]}]
                                   (let [os (vec (map-indexed (fn [j l] {:id (str "o" j) :label l}) opts))]
                                     (cond-> {:id (str "a" (inc i)) :kind kind :text text :options os}
                                       (and rec-idx (< rec-idx (count os))) (assoc :recommended (str "o" rec-idx))
                                       (and pick-idx (< pick-idx (count os))) (assoc :picked (str "o" pick-idx))
                                       (= kind :review) (assoc :revision "r1" :evidence-sha "1234567890")
                                       details (assoc :details details)
                                       ans (assoc :ans ans))))
                                 asks))
          followups (vec (map-indexed (fn [i f] (assoc f :id (str "f" (inc i)))) followups))
          draft {:picks (into {} (keep #(when (:picked %) [(:id %) (:picked %)]) asks))
                 :answers (into {} (keep #(when (:ans %) [(:id %) (:ans %)]) asks))
                 :note note}]
      {:section section
       :row (cond-> {:id "T42" :title title :execution execution :asks asks :followups followups
                     :draft draft :worker "W9" :history ["W8" "W9"] :line "latest update"}
              final (assoc :final final :final-from "W9"))
       :progress progress
       :latest "W9"
       :age "2h"
       :cols cols
       :fold-seed fold-seed})))

(deftest varv-direct-thread-blocks
  ;; Promise: varv's direct structured thread-doc-page + thread-blocks covers
  ;; every visible line consecutively under any width and fold set, preserves
  ;; every open ask/follow-up card, option flags, folded flags, and progress rows
  ;; without round-tripping through Org text or regex reparsing.
  (let [folded-seen (atom 0)
        cards-seen (atom 0)
        prog-seen (atom 0)]
    (holds? trials
            (prop/for-all [{:keys [section row progress latest age cols fold-seed]} gen-varv-thread-page]
              (let [{:keys [lines items]} (vv/thread-doc-page {:section section :row row :progress progress :latest latest :age age} cols)
                    heads (vv/outline lines)
                    folds (set (keep (fn [[h f]] (when f (:key h))) (map vector heads (concat fold-seed (repeat false)))))
                    {vl :lines src :src} (vv/fold-view lines folds)
                    bs (doc/thread-blocks items vl src)
                    vis-cards (filter #(= "card" (first %)) bs)
                    vis-progs (filter #(= "progress" (first %)) bs)]
                (swap! folded-seen + (count (filter #(pos? (bit-and (nth % 5) doc/flag-folded)) bs)))
                (swap! cards-seen + (count vis-cards))
                (swap! prog-seen + (count vis-progs))
                (and (covers? bs (count vl))
                     (= "heading" (first (first bs)))
                     ;; When top heading is not folded, every ask & follow-up card appears with exact id and depth 1.
                     (if (contains? folds "T42")
                       (pos? (bit-and (nth (first bs) 5) doc/flag-folded))
                       (and (= (concat (map :id (:asks row)) (map :id (:followups row)))
                               (map #(first (str/split (nth % 7) #" · ")) vis-cards))
                            (every? #(= 1 (nth % 3)) vis-cards)
                            (or (contains? folds "T42/History")
                                (not (seq progress))
                                (= (count progress) (count vis-progs))))))))
            716)
    (is (> @folded-seen 10) "reach: folded headings")
    (is (> @cards-seen 50) "reach: ask/follow-up cards")
    (is (> @prog-seen 20) "reach: progress rows")))

(let [{:keys [fail error]} (run-tests 'doc-test)]
  (System/exit (if (zero? (+ fail error)) 0 1)))
