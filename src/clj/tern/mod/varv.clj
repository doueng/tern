;; varv super's frontend in Tern: the Inbox (the selected thread over the
;; thread list, or every thread in one outline), the Router's and each
;; Worker's transcript as it grows, a composer that sends with C-n, the Docs
;; list and generated images. varv's own code runs in this process (its
;; Inbox text, drafts and replies are varv.super.pane's), so this file only
;; draws and binds keys; tern.varv.view holds the pure parts.
(ns tern.mod.varv
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [tern.api :as t :refer [defcommand]]
            [tern.varv.view :as v]
            [tern.doc :as doc]
            [tern.varv.md :as md]
            [tern.control :as control]
            [tern.pair :as pair]))

(declare transcript-keys! open-worker! draw-list! refresh! compose! composer! compose-buf goto! select! jump! tell-selection! redraw! other-pane! ensure-detail! here)

;;; varv's code, loaded from its checkout the first time it is needed.

(defn varv-src
  "varv's source directory: TERN_VARV_SRC, else beside the varv on PATH or in
  ~/.local/bin (a link to desktop/bin/varv in varv's checkout, so
  ../build/varv/src)."
  []
  (or (System/getenv "TERN_VARV_SRC") (System/getenv "TERN_BBH_SRC")
      (let [bin (some #(let [f (java.io.File. (str % "/varv"))] (when (.exists f) f))
                      (concat (str/split (or (System/getenv "PATH") "") #":")
                              [(str (System/getenv "HOME") "/.local/bin")]))
            real (some-> bin .toPath .toRealPath .toFile)]
        (some-> real .getParentFile .getParentFile (java.io.File. "build/varv/src") str))
      (throw (ex-info "varv's source not found: set TERN_VARV_SRC, or put varv on PATH" {}))))

(defn- app-dir
  "BASE/varv, or BASE/bbh while only that exists: bbh is varv's old
  name, and its folders move only when the stopped migration runs."
  [base]
  (let [new (java.io.File. (str base "/varv")) old (java.io.File. (str base "/bbh"))]
    (str (if (and (not (.exists new)) (.exists old)) old new))))

(defonce loaded (atom false))

(defn load-varv! []
  ;; The popup loads it ahead on another fiber, which a send may race.
  (locking loaded
    (when-not @loaded
      ((requiring-resolve 'babashka.classpath/add-classpath) (varv-src))
      (require 'varv.super.pane 'varv.super.client)
      (reset! loaded true))))

(defn pane
  "The varv.super.pane function named S, which the Emacs Inbox's verbs call."
  [s]
  (load-varv!)
  (requiring-resolve (symbol "varv.super.pane" (name s))))

(defn call!
  "REQUEST to the controller: its :ok, or an exception naming the refusal."
  [request]
  (load-varv!)
  (let [{:keys [ok error message data]} ((requiring-resolve 'varv.super.client/call!) request)]
    (if error
      (throw (ex-info (str (name error) (when message (str ": " message))) (assoc data :error error)))
      ok)))

(defn async!
  "F on another fiber, then (DONE result) on the main loop; a failure is a
  message, not a stopped editor, after (FAILED exception) when given."
  ([f] (async! f (fn [_])))
  ([f done] (async! f done nil))
  ([f done failed]
   (future
     (try (let [r (f)] (t/post! #(done r)))
          (catch Throwable e
            (t/post! #(do (when failed (failed e))
                          (t/error-message (str "varv: " (or (ex-message e) e))))))))))

(defn act!
  "F, a call to varv, then MSG and a reload of the Inbox."
  [f & [msg]]
  (async! f (fn [r] (when msg (t/message (if (fn? msg) (msg r) msg))) ((resolve 'tern.mod.varv/refresh!)))))

;;; Buffers.

(defn handle-of [name] (:handle (some #(when (= name (:name %)) %) (tern.core/buffers))))

(defn window-of
  "The window showing buffer NAME, or nil."
  [name]
  (when-let [h (handle-of name)] (some #(when (= h (:buffer %)) %) (tern.core/windows))))

(defn current? [name] (= name (:name (t/buffer))))

(defn in-window
  "(F) with window W current, then the one that was."
  [w f]
  (let [back (tern.core/window)]
    (tern.core/select-window! (:index w) :raw)
    (try (f) (finally (tern.core/select-window! back :raw)))))

(def glass-style
  "varv's look, on every surface (T426): no mode line and no ~ after the end
  (a page's first line says what the mode line did), see-through where
  nothing is drawn, and no echo line, the command line showing only errors
  and the : line. One setting, so the Inbox, its pages, their input box and
  the Cmd+I popup look alike."
  "nostatus noeob glass noecho")

(defn glass!
  "This buffer in glass-style. A pane you read has no cursor, the cursor line
  marking the place; a box you type in, :cursor true, keeps the cursor and
  has no cursor line, as an input field."
  [& {:keys [cursor]}]
  (t/ex! (str "setlocal " glass-style (if cursor " cursor nocursorline" " nocursor cursorline"))))

(defn- buf-text
  "The text currently in buffer NAME when it is shown in a window, else nil."
  [name]
  (cond (current? name) (tern.core/text 0 (tern.core/buf-len))
        (window-of name) (in-window (window-of name) #(tern.core/text 0 (tern.core/buf-len)))))

(defn show!
  "Buffer NAME with TEXT, read-only, in language LANG: redrawn in place when
  a window shows it, else shown in this window. With :wrap, a new buffer
  soft-wraps its lines at the window's edge on word boundaries, so
  long text fits the window and wraps again when it resizes. With :glass,
  a new buffer is in varv's glass-style, with no cursor. DOC is its
  blocks (tern.doc) for SGTG v2 to lay out, set even when the text stays:
  a list row's line cuts a title its block has whole."
  [name text lang & {:keys [wrap glass doc]}]
  (if-let [h (handle-of name)]
    (when (not= text (buf-text name))
      (tern.core/set-text! h text))
    (do (tern.core/scratch! name text)
        (tern.core/readonly! true)
        (tern.core/set-lang! lang)
        (when wrap (t/wrap! true :local))
        (when glass (glass!))))
  (tern.core/set-doc! (handle-of name) doc)
  (handle-of name))

(defn display!
  "Buffer NAME, which exists, in this window."
  [name]
  (tern.core/show-buffer! (handle-of name)))

(defn cursor-line
  "The line the cursor of buffer NAME's window is on, or 0."
  [name]
  (if (current? name)
    (first (tern.core/line-col))
    (if-let [w (window-of name)] (in-window w #(first (tern.core/line-col))) 0)))

(defn goto-line!
  "The cursor of NAME's window (or this one's) to line L."
  [name l]
  (let [f #(tern.core/set-cursor! (tern.core/pos l 0))]
    (if (or (current? name) (nil? (window-of name))) (f) (in-window (window-of name) f))))

(defn line-text [l] (tern.core/line-text l))

;;; The Inbox's data.

(def list-buf "*varv threads*")
(def thread-buf "*varv thread*")
(def outline-buf "*varv inbox*")

(defonce config
  ;; :list-rows, the thread list's height under the selected thread (it has
  ;; no mode line); list-rows! sets it from init.clj. :panes, whether the
  ;; views' bottom part (the list, the input box) shows in a pane of its own
  ;; under Rex (tern.pair, T415): TERN_VARV_PANES=0 or (panes! false) turns
  ;; that off.
  (atom {:list-rows 10 :panes (not= "0" (System/getenv "TERN_VARV_PANES"))}))

(defonce inbox
  (atom {:view :split      ; or :outline, as gv switches
         :folds nil        ; heading keys folded, from Emacs's defaults
         :seen-keys #{}    ; headings already given their default fold
         :selected nil
         :show-archived false
         :progress {}
         :details {}       ; {id {:final :final-from :stamp :loaded? :stale?}}
         :threads-by-id {} ; {id {:section :row :latest :stamp}}
         :loaded? false}))

(defn- thread-stamp [t]
  [(:updated-at t) (:milestone-seq t) (:execution t) (:worker t) (:final-from t) (:asks-version t) (:draft t)])

(defn- index-threads [{:keys [sections]}]
  (into {}
        (for [{:keys [section threads]} sections
              {:keys [id worker history] :as t} threads]
          [id {:section section :row t :latest (or worker (last history)) :stamp (thread-stamp t)}])))

(defn rows
  "The threads of SECTIONS as list rows."
  [{:keys [sections]}]
  (load-varv!)
  (let [unread? (requiring-resolve 'varv.super.model/unread?)]
    (for [{:keys [section threads]} sections
          {:keys [id title status asks followups updated-at worker history] :as t} threads]
      {:id id :title title :status status :asks asks :followups followups :section section :worker worker
       :latest (or worker (last history))
       :unseen (boolean (unread? t))
       :updated-at updated-at})))

(defn age [iso]
  (when iso
    (let [s (quot (- (System/currentTimeMillis) (.toEpochMilli (java.time.Instant/parse iso))) 1000)]
      (cond (< s 60) "now" (< s 3600) (str (quot s 60) "m") (< s 86400) (str (quot s 3600) "h") :else (str (quot s 86400) "d")))))

(defn- stale-names
  "The varv processes running older code than the checkout. varv hashes its
  source again only when a file changed, so this costs a stat of each file."
  []
  ((requiring-resolve 'varv.version/stale) ((requiring-resolve 'varv.super.client/data-dir))))

(defn fetch
  "What the Inbox shows, from the controller: {:sections :header :lines}.
  In split view, fetches lightweight :sections without every thread's full
  last message (:final :none, :lines nil), so only the selected thread is
  fetched and Markdown-rendered. In outline view, fetches the full outline.
  While the list is :held ([[id section] ...]), the controller keeps each
  shown thread in its place (varv.super.model/hold) and counts new ones in
  :fresh."
  []
  (let [{:keys [view held]} @inbox
        outline? (= :outline view)
        s (call! {:command :sections :args (cond-> {:final (if outline? :full :none)} (seq held) (assoc :shown held))})
        stale (stale-names)]
    {:sections s
     :header ((pane 'header) s stale)
     :lines (when outline? (vec (str/split-lines ((pane 'org-view) s))))}))

(defn- format-progress [id events]
  (vec (for [l ((pane 'split-progress) id events 8)
             :let [[_ time kind text] (str/split (subs l (count "#+progress: ")) #"\t" 4)]]
         {:time time :kind kind :text text})))

(defn fetch-progress [id]
  (when id
    (format-progress id (call! {:command :events :args {:thread id}}))))

(defn fetch-detail
  "Fetch thread ID's full detail (:final, :final-from) and recent :progress
  in one controller round-trip."
  [id]
  (when id
    (let [t (call! {:command :thread :args {:id id :events true}})
          events (:events t)
          progress (if (some? events) (format-progress id events) (fetch-progress id))]
      {:id id :final (:final t) :final-from (:final-from t) :progress progress})))

;;; Drawing.

(defn text-cols-of
  "The columns Workers' Markdown wraps to (tern.varv.md) in a window W
  wide: its text area (less the sign column and line numbers, as draw.zig
  lays it out), capped at 86 columns for a comfortable reading measure."
  [w]
  (let [gutter (+ (if (tern.core/option "signcolumn") 2 0)
                  (if (or (tern.core/option "number") (tern.core/option "relativenumber")) 5 0))]
    (max 20 (min 86 (- w gutter 1)))))

(defn text-cols
  "text-cols-of the window showing the Inbox's text, else the widest."
  []
  (text-cols-of (or (some #(some-> (window-of %) :w) [thread-buf outline-buf]) (apply max 81 (map :w (tern.core/windows))))))

(defn- with-markdown
  "Inbox state ST with its outline's Workers' Markdown drawn as Org for COLS
  columns: RENDERED is (md/render (:raw-lines st) COLS), made on a fiber,
  since thousands of lines take longer than a timer may run. :raw-lines
  keeps varv's text, :lines is what shows."
  [st cols rendered]
  (assoc st :lines rendered :cols cols))

(defn- with-default-folds-for
  "FOLDS with the default fold of each heading in LINES not seen before."
  [st lines]
  (if (seq lines)
    (let [keys (set (map :key (v/outline lines)))
          new (remove (:seen-keys st) keys)
          defaults (when (seq new) (v/default-folds lines (= :split (:view st))))]
      (if (seq new)
        (-> st
            (update :folds #(into (or % #{}) (filter defaults new)))
            (update :seen-keys into new))
        st))
    st))

(defn- with-default-folds
  "FOLDS with the default fold of each heading not seen before."
  [{:keys [lines] :as st}]
  (with-default-folds-for st lines))

(defn- merged-thread-row
  "Thread ID's structured {:section :row :latest} merged with any loaded detail,
  keeping :final :loading while its detail is in flight."
  [{:keys [threads-by-id details]} id]
  (when-let [{:keys [section row latest]} (get threads-by-id id)]
    (let [d (get details id)
          merged (cond
                   (string? (:final row)) row
                   (:loaded? d) (if-not (str/blank? (:final d))
                                  (assoc row :final (:final d) :final-from (or (:final-from d) (:final-from row)))
                                  (dissoc row :final :final-preview :final-from))
                   (or (:final-from row) (:final-preview row)) (assoc row :final :loading)
                   :else row)]
      {:section section :row merged :latest latest})))

(defn- thread-page-data
  "The right side for thread ID as {:lines [...] :items [...]}. Builds directly
  from the structured thread map when present (no Org round-trip or regex
  reparsing), falling back to outline lines only when no thread map exists."
  [{:keys [lines progress loaded? cols] :as st} id]
  (let [c (or cols (text-cols))]
    (cond
      (nil? id)
      (let [msg (if loaded? "No threads" "Loading…")]
        {:lines [msg] :items [{:start 0 :end 1 :kind :prose :depth 0 :indent 0 :s [msg ""]}]})

      :else
      (if-let [{:keys [section row latest]} (merged-thread-row st id)]
        (let [latest (or latest (:latest (some #(when (= id (:id %)) %) (rows (:sections st)))))]
          (v/thread-doc-page {:section section
                              :row row
                              :progress (get progress id)
                              :latest latest
                              :age (age (:updated-at row))}
                             c))
        (let [sub (or (when (seq lines) (v/subtree lines id))
                      (when-not loaded? [(str "* LOADING " id) "   …"])
                      [(str "* GONE " id)])
              tl (v/wrap-thread (v/thread-page sub {:progress (get progress id)}) c)]
          {:lines tl :items nil})))))

(defn thread-lines
  "The right side for thread ID: plain-text Org lines wrapped to the pane."
  [st id]
  (:lines (thread-page-data st id)))

(defn header-status
  "varv's Inbox header as a quiet status for g?, the Inbox showing no header
  line: what needs you, a paused Router, the processes on older code (a
  restart is due). The header is \"varv inbox · \", that status, three spaces,
  then the keys (varv.super.pane/header)."
  [header]
  (-> (first (str/split (str header) #"   " 2)) (str/replace #"^varv inbox( · )?" "") str/trim))

(defn- place
  "Where the cursor is in a view drawn from SRC: the heading key above it
  and how many lines below that heading."
  [lines src l]
  (when-let [i (get src l)]
    (let [h (last (filter #(<= (:line %) i) (v/outline lines)))]
      {:key (:key h) :off (- i (:line h 0))})))

(defn- land
  "The view line PLACE lands on in a view drawn from SRC."
  [lines src {:keys [key off]}]
  (if-let [h (some #(when (= key (:key %)) %) (v/outline lines))]
    (let [target (+ (:line h) off)]
      (or (some (fn [[vl s]] (when (>= s target) vl)) (map-indexed vector src))
          (max 0 (dec (count src)))))
    0))

(defn draw-thread!
  "The selected thread, folded, in *varv thread*; the cursor keeps its place."
  []
  (let [{:keys [selected] :as st} @inbox
        {tl :lines items :items} (thread-page-data st selected)
        st' (if (and selected (nil? (:lines st))) (with-default-folds-for st tl) st)
        folds (:folds st')
        {vl :lines src :src} (v/fold-view tl folds)
        before (when (= selected (:thread-shown st)) (place (:thread-lines st) (:thread-src st) (cursor-line thread-buf)))
        doc-blocks (if items
                     (doc/thread-blocks items vl src)
                     (doc/org-blocks vl (when-let [from (:origins (meta tl))] (mapv from src))))]
    (swap! inbox (fn [cur]
                   (-> (if (and selected (nil? (:lines cur))) (with-default-folds-for cur tl) cur)
                       (assoc :thread-lines tl :thread-src src :thread-view vl :thread-shown selected))))
    (when (or (window-of thread-buf) (current? thread-buf))
      (show! thread-buf (str/join "\n" vl) "org" :wrap true :glass true :doc doc-blocks)
      (goto-line! thread-buf (if before
                               (land tl src before)
                               (or (some (fn [[i l]] (when (re-find #"^\*\* [af]\d+" l) i)) (map-indexed vector vl)) 0))))))

(defn draw-list! []
  (let [{:keys [sections selected show-archived loaded?]} @inbox
        w (or (some-> (window-of list-buf) :w) 60)
        {:keys [lines ids] rows :doc} (if (and (not loaded?) (nil? sections))
                                       {:lines ["Loading…"] :ids [nil]}
                                       (v/list-lines (map #(assoc % :age (or (age (:updated-at %)) "")) (rows sections)) (max 30 (- w 2)) show-archived))]
    (swap! inbox assoc :list-ids (vec ids))
    (show! list-buf (str/join "\n" lines) "org" :glass true :doc (when rows (doc/list-blocks rows)))
    (when selected
      (when-let [i (some (fn [[i id]] (when (= id selected) i)) (map-indexed vector ids))]
        (when (not= i (cursor-line list-buf)) (goto-line! list-buf i))))))

(defn draw-outline! []
  (let [{:keys [lines folds loaded?] :as st} @inbox
        lines (or lines (if loaded? ["No threads"] ["Loading…"]))
        {vl :lines src :src} (v/fold-view lines folds)
        before (when (:outline-src st) (place (:outline-lines st) (:outline-src st) (cursor-line outline-buf)))]
    (swap! inbox assoc :outline-lines lines :outline-src src :outline-view vl)
    (show! outline-buf (str/join "\n" vl) "org" :wrap true :glass true :doc (doc/org-blocks vl))
    (when before (goto-line! outline-buf (land lines src before)))))

(defn badge! []
  (let [n (get-in @inbox [:sections :badge] 0)]
    (tern.core/status! (if (pos? n) (str "varv ● " n) ""))))

(defn redraw! []
  (badge!)
  (when (or (window-of outline-buf) (current? outline-buf)) (draw-outline!))
  (when (or (window-of list-buf) (current? list-buf)) (draw-list!))
  (when (or (window-of thread-buf) (current? thread-buf)) (draw-thread!)))

(defn rewrap!
  "Once the Inbox's window changes width, its Workers' text wraps again
  (to COLS, else the window's). In split mode without full :raw-lines, only
  the selected thread wraps immediately; with :raw-lines (outline or tests),
  the wrap runs on a fiber and lands on the main loop."
  ([] (when (or (window-of thread-buf) (window-of outline-buf)) (rewrap! (text-cols))))
  ([cols]
   (let [{raw :raw-lines :as st} @inbox]
     (cond
       (and (nil? raw) (not= cols (:cols st)))
       (do (swap! inbox assoc :cols cols)
           (when (or (window-of thread-buf) (current? thread-buf)) (draw-thread!)))

       (and raw (not= cols (:cols st)) (not (:wrapping st)))
       (do (swap! inbox assoc :wrapping cols)
           (future
             (let [r (try (md/render raw cols) (catch Throwable e e))]
               (t/post! (fn []
                          (swap! inbox dissoc :wrapping)
                          (cond (instance? InterruptedException r) nil
                                (instance? Throwable r) (do (swap! inbox assoc :cols cols)
                                                            (t/error-message (str "varv: wrap: " (or (ex-message r) r))))
                                (identical? raw (:raw-lines @inbox))
                                (do (swap! inbox #(with-default-folds (with-markdown % cols r)))
                                    (redraw!))))))))))))

(defn- shown-ids
  "The threads Inbox state ST lists, in order: the archived only when shown."
  [st]
  (vec (for [r (rows (:sections st)) :when (or (:show-archived st) (not= :archived (:section r)))] (:id r))))

(defn- waiting-ids-of [st]
  (vec (for [r (rows (:sections st)) :when (or (= :on-you (:status r)) (seq (:asks r)))] (:id r))))

(defonce ^:private refreshing
  ;; :idle, :running, or :again when asked while running. Only the main loop
  ;; touches it.
  (atom :idle))

(defonce ^:private fetches
  ;; How many fetches have started: a row kept by act-in-place! is cleared
  ;; only by a fetch started after its action, so a stale one cannot win.
  (atom 0))

(defn- selection
  "The thread to select in Inbox state ST' fetched after ST at generation GEN:
  a goto's thread once the fetch shows it; after an action at the cursor, the
  thread now on the row it was on (act-in-place!), only once a fetch started
  after the action; else as v/choose."
  [st st' gen]
  (let [now (shown-ids st')
        {:keys [pos] anchor-gen :gen} (:anchor st)]
    (or (some #{(:thread (:jump st))} now)
        (when (and pos (< (or anchor-gen 0) gen) (seq now)) (get now (min pos (dec (count now)))))
        (v/choose (:selected st) (shown-ids st) now (set (waiting-ids-of st'))))))

(defn- detail-needed?
  "Whether thread ID in Inbox state ST needs a detail/progress fetch."
  [{:keys [raw-lines details progress threads-by-id]} id]
  (when id
    (if (nil? raw-lines)
      (let [d (get details id)
            stamp (get-in threads-by-id [id :stamp])]
        (or (nil? d) (not (:loaded? d)) (:stale? d) (and stamp (not= stamp (:stamp d))) (nil? (get progress id))))
      (nil? (get progress id)))))

(defn- mark-stale-details
  "Keep cached details whose thread stamp still matches BY-ID; mark changed
  ones stale so the viewed thread does not flicker while refreshing."
  [details by-id]
  (into {}
        (for [[id d] details
              :let [stamp (get-in by-id [id :stamp])]
              :when stamp]
          [id (if (= stamp (:stamp d)) d (assoc d :stale? true))])))

(defn- store-detail!
  "Record fetched DETAIL for its own thread ID (never another selected thread)
  and redraw if ID is still selected."
  [id {:keys [final final-from progress]} stamp]
  (swap! inbox (fn [st]
                 (let [stamp (or stamp (get-in st [:threads-by-id id :stamp]))]
                   (cond-> st
                     (some? progress) (assoc-in [:progress id] progress)
                     (nil? (:raw-lines st))
                     (assoc-in [:details id] {:final final :final-from final-from :stamp stamp :loaded? true :stale? false})))))
  (when (= id (:selected @inbox))
    (draw-thread!)))

(defonce ^:private detail-loader
  ;; Single-flight latest-wins detail fetcher: {:running bool :wanted id}.
  ;; Rapid j/k skips intermediate threads and fetches the landed one at once.
  (atom {:running false :wanted nil}))

(defn- neighbor-to-prefetch
  "An uncached thread beside :selected in :list-ids to prefetch quietly."
  [{:keys [raw-lines selected list-ids] :as st}]
  (when (and (nil? raw-lines) selected (seq list-ids))
    (when-let [i (some (fn [[idx x]] (when (= x selected) idx)) (map-indexed vector list-ids))]
      (let [next-id (some #(when (string? %) %) (subvec list-ids (inc i)))
            prev-id (some #(when (string? %) %) (rseq (subvec list-ids 0 i)))]
        (some #(when (and % (detail-needed? st %)) %) [next-id prev-id])))))

(defn- run-detail-loader! []
  (when-let [id (let [st @inbox
                      {:keys [running wanted]} @detail-loader]
                  (when-not running
                    (or (when wanted (swap! detail-loader assoc :running true :wanted nil) wanted)
                        (when-let [p (neighbor-to-prefetch st)]
                          (swap! detail-loader assoc :running true)
                          p))))]
    (let [st @inbox
          split? (nil? (:raw-lines st))
          stamp (get-in st [:threads-by-id id :stamp])]
      (async! (fn []
                (if split?
                  (fetch-detail id)
                  {:id id :progress (fetch-progress id)}))
              (fn [d]
                (swap! detail-loader assoc :running false)
                (when d (store-detail! id d stamp))
                (run-detail-loader!))
              (fn [_]
                (swap! detail-loader assoc :running false)
                (when (:wanted @detail-loader) (run-detail-loader!)))))))

(defn ensure-detail!
  "Ensure thread ID's detail and progress are fetched, coalescing rapid moves."
  [id & {:keys [force]}]
  (when (and id (or force (detail-needed? @inbox id)))
    (swap! detail-loader assoc :wanted id)
    (run-detail-loader!)))

(defn refresh!
  "Fetch the Inbox from the controller, then redraw what shows it. One fetch
  at a time: asks while one runs make one more after it, so a burst of
  pushes costs two fetches, not one each. Futures are fibers here, and a
  pile of fetches would keep the keys waiting."
  []
  (if (not= :idle @refreshing)
    (reset! refreshing :again)
    (do (reset! refreshing :running)
        (async! (let [gen (swap! fetches inc)
                      cols (text-cols)
                      sel0 (:selected @inbox)]
                  (fn []
                    (try
                      (let [r (fetch)
                            ls (:lines r)
                            by-id (index-threads (:sections r))
                            stamp0 (get-in by-id [sel0 :stamp])]
                        (if (some? ls)
                          (assoc r ::gen gen ::cols cols ::by-id by-id
                                 ::rendered (md/render ls cols)
                                 ::progress-id sel0
                                 ::progress (when sel0 (fetch-progress sel0)))
                          (assoc r ::gen gen ::cols cols ::by-id by-id
                                 ::detail-id sel0 ::detail-stamp stamp0
                                 ::detail (when (and sel0 (get by-id sel0)) (fetch-detail sel0)))))
                      (catch Throwable e {::failed e}))))
                (fn [{::keys [failed gen cols rendered by-id progress-id progress detail-id detail detail-stamp] :as r}]
                  (let [again (= :again @refreshing)
                        release (volatile! false)]
                    (reset! refreshing :idle)
                    (if failed
                      (t/error-message (str "varv: " (or (ex-message failed) failed)))
                      (do
                        ;; Sync selection from list cursor first if the user moved while refresh ran.
                        (when (current? list-buf)
                          (let [{:keys [thread]} (here)]
                            (when (and thread (not= thread (:selected @inbox)))
                              (swap! inbox #(-> % (assoc :selected thread) (dissoc :anchor))))))
                        (let [was (:selected @inbox)
                              ls (:lines r)]
                          (swap! inbox
                                 (fn [st]
                                   (let [base (-> (merge st (dissoc r ::failed ::gen ::cols ::rendered ::by-id
                                                                    ::progress-id ::progress ::detail-id ::detail ::detail-stamp :lines))
                                                  (assoc :raw-lines ls :threads-by-id by-id :loaded? true)
                                                  (update :details mark-stale-details by-id))
                                         st' (if (some? ls)
                                               (with-default-folds (with-markdown base cols rendered))
                                               (assoc base :lines nil :cols cols))
                                         st' (cond-> st'
                                               (and progress-id (some? progress))
                                               (assoc-in [:progress progress-id] progress)
                                               (and detail-id detail)
                                               (-> (assoc-in [:details detail-id]
                                                             {:final (:final detail) :final-from (:final-from detail)
                                                              :stamp (or detail-stamp (get-in by-id [detail-id :stamp]))
                                                              :loaded? true :stale? false})
                                                   (cond-> (some? (:progress detail)) (assoc-in [:progress detail-id] (:progress detail)))))
                                         sel (selection st st' gen)]
                                     (cond-> (assoc st' :selected sel)
                                       (some-> (:anchor st) :gen (< gen)) (dissoc :anchor)))))
                          (redraw!)
                          (let [now (:selected @inbox)]
                            (when (and now (or (not= now was) (detail-needed? @inbox now)))
                              (ensure-detail! now)))
                          (jump! again)
                          ;; A thread the held list has not shown: let the
                          ;; list take its current order, so new work shows.
                          (when (and (:held @inbox) (pos? (get-in @inbox [:sections :fresh] 0)))
                            (swap! inbox dissoc :held)
                            (vreset! release true)))))
                    (when (or again @release) (refresh!))))))))

;;; Push: the controller connects to a registered port after each commit
;;; that changes what views show. The same port takes "goto T12 a3" from a
;;; notification's click.

(defonce listener (atom nil))

(defn- state-dir []
  (str (app-dir (or (System/getenv "XDG_STATE_HOME") (str (System/getenv "HOME") "/.local/state"))) "/tern"))

(defn- tty []
  (try (str (.toRealPath (.toPath (java.io.File. "/proc/self/fd/0")) (make-array java.nio.file.LinkOption 0)))
       (catch Throwable _ nil)))

(defn- on-push [body]
  (let [[verb a b] (str/split (str/trim body) #"\s+")]
    (case verb
      "goto" (t/post! #(goto! a b))
      (t/post! refresh!))))

(defn listen!
  "Listen for the controller's pushes on a loopback port and register it, as
  the Emacs Inbox does; also leave it, with this terminal, where a click on
  a notification finds a running Tern."
  []
  (when-not @listener
    (load-varv!)
    (let [server (java.net.ServerSocket. 0 50 (java.net.InetAddress/getByName "127.0.0.1"))
          port (.getLocalPort server)]
      (reset! listener server)
      ((requiring-resolve 'varv.super.client/register-view!) ((requiring-resolve 'varv.super.client/super-dir)) port)
      (let [d (java.io.File. (state-dir))]
        (.mkdirs d)
        (spit (java.io.File. d (str port)) (pr-str {:port port :tty (tty)})))
      (future
        (loop []
          (when-let [c (try (.accept server) (catch Throwable _ nil))]
            (try (let [in (java.io.BufferedReader. (java.io.InputStreamReader. (.getInputStream c) "UTF-8"))
                       head (loop [ls []] (let [l (.readLine in)] (if (or (nil? l) (= "" l)) ls (recur (conj ls l)))))
                       n (or (some #(some-> (re-find #"(?i)^content-length:\s*(\d+)" %) second parse-long) head) 0)
                       buf (char-array n)]
                   (loop [k 0] (when (< k n) (let [r (.read in buf k (- n k))] (when (pos? r) (recur (+ k r))))))
                   (on-push (String. buf)))
                 (catch Throwable _ nil)
                 (finally (try (.close c) (catch Throwable _ nil))))
            (recur)))))))

(defn unlisten! []
  (when-let [s @listener]
    (try (.close s) (catch Throwable _ nil))
    (.delete (java.io.File. (state-dir) (str (.getLocalPort s))))
    (reset! listener nil)))

;;; Where the cursor is, for the keys and for voice.

(defn here
  "{:thread :ask :followup :line :src-line} under the cursor in an Inbox buffer."
  []
  (let [n (:name (t/buffer))
        [l _] (tern.core/line-col)
        st @inbox]
    (cond
      (= n list-buf) {:thread (let [id (get (:list-ids st) l)] (when (string? id) id)) :row (get (:list-ids st) l)}
      (= n thread-buf) (let [i (get (:thread-src st) l)
                             tl (:thread-lines st)]
                         {:thread (:selected st) :ask (when i (v/ask-at tl i)) :followup (when i (v/followup-at tl i)) :line (when i (get tl i)) :key (when i (v/key-at tl i))})
      (= n outline-buf) (let [i (get (:outline-src st) l)
                              ls (:lines st)]
                          {:thread (when i (v/thread-at ls i)) :ask (when i (v/ask-at ls i)) :followup (when i (v/followup-at ls i)) :line (when i (get ls i)) :key (when i (v/key-at ls i))})
      :else {:thread (some->> n (re-find #"T\d+"))})))

(defn thread-here [] (or (:thread (here)) (throw (ex-info "no thread here" {}))))

(defonce last-selected (atom nil))

(defonce ^:private tell-state (atom {:running false :wanted nil}))

(defn- flush-selection! []
  (when-let [[thread ask] (let [{:keys [running wanted]} @tell-state]
                            (when (and (not running) wanted)
                              (swap! tell-state assoc :running true :wanted nil)
                              wanted))]
    (async! #((pane 'select!) thread ask)
            (fn [_] (swap! tell-state assoc :running false) (flush-selection!))
            (fn [_] (swap! tell-state assoc :running false) (flush-selection!)))))

(defn tell-selection!
  "After a command in the Inbox: tell varv which thread and ask the cursor is
  on, as the Emacs Inbox does, so voice answers there. Coalesced so rapid
  navigation writes only the latest place."
  []
  (when (#{list-buf thread-buf outline-buf} (:name (t/buffer)))
    (let [{:keys [thread ask]} (here)]
      (when (and thread (not= [thread ask] @last-selected))
        (reset! last-selected [thread ask])
        (swap! tell-state assoc :wanted [thread ask])
        (flush-selection!)))))

(defn select!
  "Thread ID becomes the selected one: the list's cursor goes to it and the
  pane above the list shows it immediately (with a placeholder while detail
  loads), then fetches its detail and progress."
  [id]
  (swap! inbox #(-> % (assoc :selected id) (dissoc :anchor)))
  (when-let [ids (:list-ids @inbox)]
    (when-let [i (some (fn [[idx x]] (when (= x id) idx)) (map-indexed vector ids))]
      (when (not= i (cursor-line list-buf))
        (goto-line! list-buf i))))
  (draw-thread!)
  (ensure-detail! id))

(defn follow-list!
  "In the thread list: whatever moved its cursor (j, k, gg, G, a search,
  C-d), the thread it lands on shows under the list. Bound keys run it
  after their command; the engine's own motions (gg, a search) run no
  hook, so a timer runs it too, and tells varv the selection for voice."
  []
  (when (current? list-buf)
    (let [{:keys [thread]} (here)]
      (when (and thread (not= thread (:selected @inbox)))
        (select! thread)))))

;;; Views.

(defn- stacked
  "The view's two windows, [top bottom], one over the other: nil when the
  layout is another."
  []
  (let [ws (tern.core/windows)]
    (when (= 2 (count ws))
      (let [[a b] (sort-by :y ws)]
        (when (and (= (:x a) (:x b)) (= (:w a) (:w b))) [a b])))))

(defn two-panes!
  "The view as two panes, buffer TOP over buffer BOTTOM (both exist). The
  Inbox and the pages under it share the two windows: when they are there,
  each only changes what it shows, so going from the Inbox to a page and
  back moves no split and redraws in one frame (o7507). Else the layout is
  made, the bottom list-rows high whatever the screen's size (with a pair,
  the bottom pane's). The bottom pane is current after."
  [top bottom]
  (if-let [[a b] (stacked)]
    (do (tern.core/select-window! (:index a))
        (display! top)
        (tern.core/select-window! (:index b))
        (display! bottom))
    (do (t/ex! "only")
        (display! top)
        ;; split-below! puts the new window under, and it is current.
        (tern.core/split-below! (:list-rows @config))
        (display! bottom))))

(defn layout-split!
  "The selected thread on top, and the thread list under it, which is
  current."
  []
  (when-not (handle-of thread-buf) (show! thread-buf "" "org" :wrap true :glass true))
  (when-not (handle-of list-buf) (show! list-buf "" "org" :glass true))
  (two-panes! thread-buf list-buf))

(defcommand varv-inbox "varv's Inbox: the selected thread over the thread list (gv: one outline)." []
  (listen!)
  (swap! inbox dissoc :held)
  (if (= :split (:view @inbox))
    (layout-split!)
    (do (t/ex! "only") (show! outline-buf "" "org" :wrap true :glass true) (display! outline-buf)))
  (redraw!)
  (refresh!))

(defn list-rows!
  "The thread list's height in the Inbox, in rows (it has no mode line): 10 by
  default, so about nine threads show and the selected one gets the rest.
  In init.clj, (tern.mod.varv/list-rows! 14). A shown Inbox lays out again."
  [n]
  (when-not (and (int? n) (<= 3 n 200))
    (throw (ex-info (str "list-rows!: " (pr-str n) " is not a whole number of rows from 3 to 200") {:rows n})))
  (swap! config assoc :list-rows n)
  (when (and (= :split (:view @inbox)) (window-of list-buf))
    (let [in-list (current? list-buf)]
      ;; A new height: the panes are made again.
      (t/ex! "only")
      (layout-split!)
      (redraw!)
      (when-not in-list (other-pane!)))))

(defcommand varv-inbox-toggle-view "Switch between the split view and the one-buffer outline." []
  (swap! inbox (fn [st] (-> st (update :view {:split :outline :outline :split}) (assoc :seen-keys #{} :folds nil) with-default-folds)))
  (t/run-command "varv-inbox"))

(defcommand varv-inbox-refresh "Reload the Inbox now, in its current order; pushed changes reload by themselves." []
  (swap! inbox dissoc :held)
  (refresh!))

(defn- shown-order
  "The order Inbox state ST's list shows, as [[id section] ...]."
  [st]
  (vec (for [{:keys [section threads]} (get-in st [:sections :sections]) t threads] [(:id t) section])))

(defn- act-in-place!
  "As act!, for a verb that may move its thread in the list (read, approve,
  dismiss): the refresh after it selects the thread now on the selected
  one's row, clamped to the last, so the cursor stays where it was. With
  :hold (r, m, U, M), the list keeps the order it shows until g r, the Inbox
  opened again, or a thread it has not shown (T633): a read thread keeps its
  row instead of moving to another section, so nothing under it shifts."
  [f & [msg & {:keys [hold]}]]
  (let [st @inbox
        pos (first (keep-indexed #(when (= %2 (:selected st)) %1) (shown-ids st)))]
    (when (and hold (not (:held st)) (:sections st))
      (swap! inbox assoc :held (shown-order st)))
    (act! #(let [r (f)]
             (when pos (swap! inbox assoc :anchor {:pos pos :gen @fetches}))
             r)
          msg)))

(defn- step-list! [n]
  (let [ids (:list-ids @inbox)
        [l _] (tern.core/line-col)
        nxt (loop [i (+ l n)] (cond (or (< i 0) (>= i (count ids))) l (string? (get ids i)) i :else (recur (+ i n))))
        id (get ids nxt)]
    (when (not= nxt l) (goto-line! list-buf nxt))
    (when (and (string? id) (or (not= nxt l) (not= id (:selected @inbox))))
      (select! id))))

(defcommand varv-threads-next "Next thread." [] (step-list! 1))
(defcommand varv-threads-previous "Previous thread." [] (step-list! -1))

(defn- waiting-ids [] (waiting-ids-of @inbox))

(defn- step-waiting! [n]
  (let [ws (waiting-ids)
        all (vec (keep #(when (string? %) %) (:list-ids @inbox)))
        cur (or (:thread (here)) (:selected @inbox))
        i (.indexOf all cur)
        order (if (pos? n) (concat (drop (inc i) all) (take (inc i) all)) (concat (reverse (take i all)) (reverse (drop i all))))
        target (some (set ws) order)]
    (if target
      (do (select! target) (draw-list!)
          (when (= :outline (:view @inbox))
            (let [st @inbox, src (:outline-src st)
                  h (some #(when (= target (:key %)) %) (v/outline (:lines st)))]
              (goto-line! outline-buf (or (some (fn [[vl s]] (when (= s (:line h)) vl)) (map-indexed vector src)) 0)))))
      (t/message "no thread waits on you"))))

(defcommand varv-inbox-next-waiting "Next thread waiting on you." [] (step-waiting! 1))
(defcommand varv-inbox-previous-waiting "Previous thread waiting on you." [] (step-waiting! -1))

(defn other-pane! []
  (let [target (if (current? list-buf) thread-buf list-buf)]
    (if-let [w (window-of target)] (tern.core/select-window! (:index w)) (t/message "o: only in the split view"))))

(defcommand varv-inbox-other-pane "Move between the selected thread and the thread list under it (o, TAB in the list)." []
  (other-pane!))

(defcommand varv-inbox-fold "Fold or unfold the heading here (TAB); on a tool result, show it whole." []
  (let [{:keys [key]} (here)]
    (when key
      (swap! inbox update :folds #(if (contains? % key) (disj % key) (conj (or % #{}) key)))
      (redraw!))))

(defcommand varv-inbox-fold-all "Fold every heading, or unfold them all (S-TAB)." []
  (swap! inbox (fn [{:keys [view lines thread-lines folds] :as st}]
                 (let [src (if (and (= :split view) (nil? lines)) thread-lines lines)
                       all (set (map :key (v/outline (or src []))))]
                   (assoc st :folds (if (seq folds) #{} (set (filter #(str/includes? % "/") all)))))))
  (redraw!))

;;; Acting on threads and asks: varv.super.pane's verbs, as the Emacs keys.

(defn- open-ask-ids [id]
  (vec (for [{:keys [id state]} (sort-by :seq (:asks (call! {:command :thread :args {:id id}}))) :when (= :open state)] id)))

(defn pick! [n]
  (let [{:keys [thread ask]} (here)]
    (when thread
      (act! #((pane 'pick!) thread n :ask ask) (str "picked " n " on " thread " (s sends)")))))

(doseq [n (range 1 10)]
  (t/command! (str "varv-inbox-pick-" n) (str "Pick option " n " of the ask here.") #(pick! n) :module "tern.mod.varv"))

(defcommand varv-inbox-pick-recommended "Pick the recommended option of the ask here; with none (no open ask, or one without a pick) nothing happens, and no error (T455)." []
  (let [{:keys [thread ask]} (here)]
    (when thread
      (act! #(let [t (call! {:command :thread :args {:id thread}})
                   a (or (some (fn [a] (when (= ask (:id a)) a)) (:asks t)) (last (filter (fn [a] (= :open (:state a))) (sort-by :seq (:asks t)))))
                   n (some (fn [[i o]] (when (= (:id o) (:recommended a)) (inc i))) (map-indexed vector (:options a)))]
               (when n ((pane 'pick!) thread n :ask (:id a)) true))
            #(if % "picked the recommended option (s sends)" (str thread ": nothing recommended to accept"))))))

(defcommand varv-inbox-answer "Answer the ask here in your own words; C-n sends, C-c C-c keeps it as a draft." []
  (let [{:keys [thread ask]} (here)]
    (when thread
      (async! #(let [t (call! {:command :thread :args {:id thread}})
                     a (or ask (first (open-ask-ids thread)))]
                 [a (get-in t [:draft :answers a])])
              (fn [[a text]]
                (if a
                  (compose! {:kind :answer :thread thread :ask a :text text})
                  (compose! {:kind :note :thread thread})))))))

(defcommand varv-inbox-note "Write the thread's note, sent with its picks." []
  (when-let [thread (:thread (here))] (compose! {:kind :note :thread thread})))

(defcommand varv-inbox-send "Send the thread's picks, typed answers and note as one reply." []
  (let [thread (thread-here)]
    (act! #((pane 'send!) thread) #(if % (str "sent " thread) (str thread ": nothing to send")))))

(defcommand varv-inbox-send-all "Send every thread's draft, each as its own reply, after one question." []
  (let [ids (for [{:keys [threads]} (get-in @inbox [:sections :sections]) t threads
                  :when (let [d (:draft t)] (or (seq (:picks d)) (seq (:answers d)) (not (str/blank? (:note d)))))] (:id t))]
    (if (empty? ids)
      (t/message "no drafts to send")
      (when (t/yes? (str "Send drafts of " (str/join " " ids) "?"))
        (act! #(doseq [id ids] ((pane 'send!) id)) (str "sent " (str/join " " ids)))))))

(defcommand varv-inbox-clear "Discard the thread's draft: its picks, answers and note." []
  (let [thread (thread-here)]
    (act! #(call! {:command :discard-draft! :args {:thread thread}}) (str "discarded " thread "'s draft"))))

(defcommand varv-inbox-approve "Approve the review here, at the revision and evidence it shows." []
  (let [{:keys [thread ask]} (here)]
    (act-in-place! #((pane 'approve!) thread ask) (str "approved " thread))))

(defcommand varv-inbox-dismiss "Close the thread's asks: its Worker stops waiting." []
  (let [thread (thread-here)]
    (when (t/yes? (str "Dismiss " thread "'s asks?"))
      (act-in-place! #(call! {:command :dismiss! :args {:thread thread}}) (str "dismissed " thread)))))

(defcommand varv-inbox-read "Mark the thread read without opening its Worker." []
  (let [thread (thread-here)] (act-in-place! #((pane 'read!) [thread] true) nil :hold true)))

(defcommand varv-inbox-unread "Mark the thread unread." []
  (let [thread (thread-here)] (act-in-place! #((pane 'read!) [thread] false) nil :hold true)))

(defcommand varv-inbox-read-all "Mark every unread thread read." []
  (act-in-place! #((pane 'read!) ["all"] true) "all read" :hold true))

;; On a follow-up (T495), a, d and x triage it: accept starts the Worker
;; that takes it, defer snoozes it until a date or a thread's Worker
;; finishes, dismiss keeps a reason. Elsewhere a archives and x cancels.

(defn- accept-followup! [id]
  (when (t/yes? (str "Accept " id ": start a Worker on it?"))
    (act! #((pane 'accept!) [id]) #(str "accepted " id " into " (:thread %) " (" (:id %) ")"))))

(defn- dismiss-followup! [id]
  (act-in-place! #((pane 'dismiss!) [id] nil) (str "dismissed " id)))

(defn- thread-open-followups [thread]
  (mapv :id (call! {:command :followups :args {:thread thread :state :open}})))

(defcommand varv-inbox-accept-all-followups "Accept all open follow-ups on this thread as one Worker." []
  (let [thread (thread-here)
        ids (thread-open-followups thread)]
    (if (empty? ids)
      (t/message (str thread " has no open follow-ups"))
      (when (t/yes? (str "Accept " (count ids) " follow-ups on " thread " as one Worker?"))
        (act! #((pane 'accept!) ids) #(str "accepted " (count ids) " into " (:thread %) " (" (:id %) ")"))))))

(defcommand varv-inbox-dismiss-all-followups "Dismiss all open follow-ups on this thread." []
  (let [thread (thread-here)
        ids (thread-open-followups thread)]
    (if (empty? ids)
      (t/message (str thread " has no open follow-ups"))
      (when (t/yes? (str "Dismiss " (count ids) " follow-ups on " thread "?"))
        (act-in-place! #((pane 'dismiss!) ids nil) (str "dismissed " (count ids) " follow-ups"))))))

(defcommand varv-inbox-defer "Defer the follow-up here until a date, tomorrow, next week or a thread's Worker finishing." []
  (if-let [id (:followup (here))]
    (when-let [w (t/select (str "Defer " id " until: ") ["tomorrow" "next week" "a date or thread…"])]
      (when-let [w (if (= "a date or thread…" w) (some-> (t/read-line* "Until (2026-12-20) or after (T12): ") str/trim not-empty) w)]
        (act-in-place! #((pane 'defer!) [id] w) (str "deferred " id " until " w))))
    (t/message "d defers a follow-up: put the cursor on one (** f12)")))

(defcommand varv-inbox-archive "Accept the follow-up here, else archive the thread." []
  (if-let [id (:followup (here))]
    (accept-followup! id)
    (let [thread (thread-here)] (act-in-place! #(call! {:command :archive! :args {:thread thread}}) (str "archived " thread)))))

(defcommand varv-inbox-cancel "Dismiss the follow-up here, else cancel the thread's Worker, after asking." []
  (if-let [id (:followup (here))]
    (dismiss-followup! id)
    (let [thread (thread-here)]
      (when (t/yes? (str "Cancel " thread "'s Worker?"))
        (act! #((pane 'cancel!) thread) (str "cancelled " thread))))))

(defcommand varv-inbox-resume "Resume a Worker whose session ended, or one a usage limit paused." []
  (let [thread (thread-here)] (act! #(call! {:command :resume! :args {:thread thread}}) (str "resuming " thread))))

(defcommand varv-inbox-do-not-disturb "Turn varv's desktop notifications off, or back on." []
  (async! #(let [f ((requiring-resolve 'varv.super.client/policy-file))]
             ((requiring-resolve 'varv.super.notify/toggle-dnd!) (when (.exists (.toFile f)) (edn/read-string (slurp (str f))))))
          #(t/message (if % "Do not disturb: varv notifications are off; gn turns them on" "varv notifications are on"))))

(defn- rex-jjui [arg]
  (async! #(let [{:keys [exit err]} (t/sh (System/getenv "HOME") "rex-jjui" arg)] (when-not (zero? exit) (throw (ex-info (str "rex-jjui: " err) {}))))))

(defcommand varv-inbox-jjui "jjui on the thread's workspace, or its repo once that is gone, in a Rex layer." []
  (let [thread (thread-here)]
    (async! #((pane 'workdir) (call! {:command :thread :args {:id thread}})) rex-jjui)))

(defcommand varv-inbox-jjui-close "Close the jjui layer varv-inbox-jjui opened." [] (rex-jjui "--close"))

;;; Transcripts: a conversation's messages.jsonl, read as it grows.

(defn conversations-dir []
  (str (app-dir (or (System/getenv "XDG_DATA_HOME") (str (System/getenv "HOME") "/.local/share"))) "/conversations"))

(defn chain-end
  "The newest conversation of ID's rollover chain."
  [id]
  (loop [id id n 0]
    (let [f (java.io.File. (str (conversations-dir) "/" id "/continued-in"))]
      (if (and (.exists f) (< n 100)) (recur (str/trim (slurp f)) (inc n)) id))))

(defonce transcripts (atom {}))

(def first-messages
  "How many of a transcript's newest messages a view starts with."
  300)

(def first-bytes
  "How much of a transcript's end a view starts from: older messages stay
  unread, so opening the Router's long conversation is quick."
  (* 4 1024 1024))

(defn read-tail
  "The last first-bytes of FILE from a line's start, and the offset after it."
  [file]
  (let [f (java.io.File. file)
        n (.length f)
        from (max 0 (- n first-bytes))]
    (if (zero? n)
      ["" 0]
      (with-open [r (java.io.RandomAccessFile. f "r")]
        (let [b (byte-array (- n from))]
          (.seek r from)
          (.readFully r b)
          (let [s (String. b "UTF-8")]
            [(if (pos? from) (subs s (inc (or (str/index-of s "\n") -1))) s) n]))))))

(defn read-new
  "The bytes of FILE past OFFSET, as text, and the new offset. Only what
  was added is read: a long transcript is never read again."
  [file offset]
  (let [f (java.io.File. file)
        n (.length f)]
    (if (<= n offset)
      ["" offset]
      (with-open [r (java.io.RandomAccessFile. f "r")]
        (let [len (int (min (- n offset) (* 16 1024 1024)))
              b (byte-array len)]
          (.seek r offset)
          (.readFully r b)
          [(String. b "UTF-8") (+ offset len)])))))

(defn- parse-json [l] (try ((requiring-resolve 'cheshire.core/parse-string) l true) (catch Throwable _ nil)))

(defonce images-sent (atom #{}))

(defn image-config [] {:width 48 :ratio 0.45})

(defn png-size [path]
  (try (with-open [in (java.io.FileInputStream. (str path))]
         (let [b (byte-array 24)]
           (when (= 24 (.read in b))
             (let [u32 (fn [at] (reduce (fn [n i] (+ (* n 256) (bit-and 0xff (aget b (+ at i))))) 0 (range 4)))]
               [(u32 16) (u32 20)]))))
       (catch Throwable _ nil)))

(defn expand-home [p] (if (str/starts-with? p "~/") (str (System/getenv "HOME") (subs p 1)) p))

(defn with-images
  "LINES with a picture under each line naming a PNG that exists:
  {:lines :images [[line id row]] :commands}."
  [lines start]
  (let [{:keys [width ratio]} (image-config)]
    (loop [ls lines out [] marks [] cmds []]
      (if-let [[l & more] (seq ls)]
        (let [pngs (filter #(.exists (java.io.File. (expand-home %))) (v/png-paths l))]
          (if (empty? pngs)
            (recur more (conj out l) marks cmds)
            (let [[out marks cmds]
                  (reduce (fn [[out marks cmds] p]
                            (let [path (expand-home p)
                                  id (v/image-id (str path " " (.lastModified (java.io.File. path))))
                                  [cols rows] (v/image-size (or (png-size path) [1 1]) width ratio)
                                  at (+ start (count out))]
                              [(into out (v/image-lines cols rows))
                               (into marks (for [r (range rows)] [(+ at r) id r]))
                               (conj cmds [id (v/image-command path id cols rows)])]))
                          [(conj out l) marks cmds] pngs)]
              (recur more out marks cmds))))
        {:lines out :images marks :commands cmds}))))

(defn send-images! [cmds]
  (doseq [[id c] cmds :when (not (@images-sent id))]
    (swap! images-sent conj id)
    (tern.core/term-write! c)))

(defn- render-messages
  "MSGS as transcript lines from line START, replies wrapped to the
  window: the one showing buffer NAME, else this one."
  [name msgs open start]
  (let [cols (text-cols-of (or (:w (window-of name)) (:w (some #(when (= (:index %) (tern.core/window)) %) (tern.core/windows))) 100))]
    (with-images (vec (mapcat #(v/message-lines % open cols) msgs)) start)))

(defn transcript-name [label] (str "*varv " label "*"))

(defn draw-transcript!
  "Buffer NAME drawn whole from its messages, as when it opens or TAB opens
  a result."
  [name]
  (let [{:keys [msgs open title workers worker]} (get @transcripts name)
        head (cond-> [(str title)]
               (seq workers) (conj (v/workers-line workers worker)))
        {:keys [lines images commands]} (render-messages name msgs open (count head))
        h (show! name (str/join "\n" (concat head lines)) "org" :glass true)]
    (swap! transcripts update name assoc :line-count (+ (count head) (count lines)) :images images)
    (tern.core/set-images! h (vec images))
    (send-images! commands)
    h))

(defn tail!
  "Read what transcript NAME's file gained and append it, rendered."
  [name]
  (when-let [{:keys [conv file offset rest] :as tr} (get @transcripts name)]
    (if-not (handle-of name)
      (swap! transcripts dissoc name)
      (let [newest (chain-end conv)]
        (if (not= newest (:current tr))
          ;; A rollover: the chain went on in a new conversation.
          (do (swap! transcripts update name assoc :current newest :file (str (conversations-dir) "/" newest "/messages.jsonl") :offset 0 :rest "")
              (tern.core/append! (handle-of name) (str "\n* [varv] continued in " newest)))
          (let [[s off] (read-new file offset)]
            (when (seq s)
              (let [[ls rest'] (v/split-complete (str rest s))
                    msgs (keep parse-json ls)
                    {:keys [lines images commands]} (render-messages name msgs (:open tr) (:line-count tr))
                    h (handle-of name)]
                (swap! transcripts update name (fn [t] (-> t (assoc :offset off :rest rest')
                                                         (update :msgs into msgs)
                                                         (update :line-count + (count lines))
                                                         (update :images into images))))
                (when (seq lines)
                  (tern.core/append! h (str "\n" (str/join "\n" lines)))
                  (when (seq images) (tern.core/set-images! h (vec (get-in @transcripts [name :images]))))
                  (send-images! commands))))))))))

(defn tail-all! [] (doseq [n (keys @transcripts)] (tail! n)))

(defn open-transcript!
  "Conversation CONV's transcript in buffer \"*varv LABEL*\", following it
  as it grows. TARGET is where what you write goes: :router, or a thread.
  A Worker's names its thread's WORKERS and itself, WORKER, for its header."
  [conv label target & [{:keys [workers worker]}]]
  (let [name (transcript-name label)
        current (chain-end conv)
        file (str (conversations-dir) "/" current "/messages.jsonl")
        [s off] (read-tail file)
        [ls rest] (v/split-complete s)
        msgs (vec (take-last first-messages (keep parse-json ls)))]
    (swap! transcripts assoc name {:conv conv :current current :file file :offset off :rest rest :msgs msgs
                                   :open #{} :target target :title label :workers workers :worker worker})
    (transcript-keys! name)
    (draw-transcript! name)
    ;; The page over its input box, as a chat's (i, a or C-n go there), in
    ;; the Inbox's two panes: the thread becomes the page and the list the
    ;; box, in one frame, the split where it was.
    (composer! {:kind :say :to target})
    (two-panes! name compose-buf)
    (tern.core/select-window! (:index (window-of name)))
    ;; At the end, so it follows what comes (append! keeps a window there
    ;; at the end, and leaves one scrolled up where it is).
    (tern.core/set-cursor! (tern.core/buf-len))
    (t/every! ::tail 500 tail-all!)
    name))

(defcommand varv-transcript-quit "Back from this page (q): to the Inbox in the same two panes, as it was; else close the page." []
  (let [name (:name (t/buffer))
        h (handle-of name)
        split? (and (= :split (:view @inbox)) (handle-of thread-buf) (handle-of list-buf))]
    (cond split? (two-panes! thread-buf list-buf)
          (handle-of outline-buf) (do (t/ex! "only") (display! outline-buf)))
    (when (or split? (handle-of outline-buf)) (redraw!))
    (swap! transcripts dissoc name)
    (tern.core/kill-buffer! h)))

(defcommand varv-router "The Router's conversation; what you write goes to the Router." []
  (open-transcript! "router" "Router" :router))

(defn open-worker!
  "THREAD's Worker transcript: its current Worker, else its latest. With
  :from and :step, the Worker STEP places from Worker FROM, in the order they
  started, in place of the transcript showing FROM; with :id, Worker ID's
  again, its thread's Workers fetched anew."
  [thread & [{:keys [from step id]}]]
  (async! #(call! {:command :thread :args {:id thread}})
          (fn [{:keys [workers] :as t}]
            (let [w (cond id (some #(when (and (= id (:id %)) (:conversation %)) %) workers)
                          from (v/worker-beside workers from step)
                          :else (v/latest-worker t))]
              (cond (and from (nil? w)) (t/message (str from " is " thread "'s " (if (neg? step) "first" "latest") " Worker with a transcript"))
                    (nil? w) (t/message thread "has no Worker with a transcript yet")
                    :else (let [old (when from (handle-of (transcript-name (str thread " " from))))]
                            (open-transcript! (:conversation w) (str thread " " (:id w)) thread {:workers workers :worker (:id w)})
                            (when old (tern.core/kill-buffer! old))
                            (when-not (or from id) (async! #((pane 'read!) [thread] true)))))))))

(defn- step-worker! [step]
  (let [{:keys [target worker]} (get @transcripts (:name (t/buffer)))]
    (if (and (string? target) worker)
      (open-worker! target {:from worker :step step})
      (t/message "[w and ]w step through a thread's Workers, in a Worker's transcript"))))

(defcommand varv-transcript-previous-worker "The transcript of the thread's Worker before this one." []
  (step-worker! -1))

(defcommand varv-transcript-next-worker "The transcript of the thread's Worker after this one." []
  (step-worker! 1))

(defcommand varv-inbox-open "Show the thread's Worker transcript, and mark the thread read." []
  (open-worker! (thread-here)))

(defn- open-thing! [{:keys [url path]}]
  (cond url (async! #(t/sh (System/getenv "HOME") "xdg-open" url))
        (and path (re-find #"\.html?$" path)) (async! #(let [view (str (System/getenv "HOME") "/.local/bin/view")]
                                                        (if (.exists (java.io.File. view)) (t/sh (System/getenv "HOME") view (expand-home path))
                                                            (t/sh (System/getenv "HOME") "xdg-open" (expand-home path)))))
        path (tern.core/open! (expand-home path))))

(defn thing-here []
  (let [[l c] (tern.core/line-col)] (v/thing-at (line-text l) c)))

(defcommand varv-open-at-point "Open the path or URL under the cursor: a file in Tern, a doc in Chrome, a URL in the browser." []
  (if-let [x (thing-here)] (open-thing! x) (t/message "no path or URL here")))

(defcommand varv-inbox-ret "Pick the option here, open a link, or open the thread's Worker." []
  (let [{:keys [line thread key row]} (here)]
    (cond (= :archived row) (do (swap! inbox update :show-archived not) (draw-list!))
          (current? list-buf) (when thread (open-worker! thread))
          (and line (v/option-at line)) (pick! (v/option-at line))
          (thing-here) (open-thing! (thing-here))
          (and key (str/ends-with? key "/Worker")) (open-worker! thread)
          thread (open-worker! thread))))

(defcommand varv-transcript-fold "On a tool result, show it whole, or cut it again." []
  (let [name (:name (t/buffer))
        [l _] (tern.core/line-col)
        lines (str/split-lines (tern.core/text 0 (tern.core/buf-len)))]
    (when-let [id (v/result-id (get-in @transcripts [name :msgs]) (v/result-at lines l))]
      (swap! transcripts update-in [name :open] #(if (contains? % id) (disj % id) (conj % id)))
      (draw-transcript! name)
      (goto-line! name l))))

(defcommand varv-transcript-reload "Draw the transcript again from its file." []
  (let [{:keys [conv title target worker]} (get @transcripts (:name (t/buffer)))]
    (cond (and (string? target) worker) (open-worker! target {:id worker})
          conv (open-transcript! conv title target))))

;;; The composer: a box of compose-rows under the view, as a chat's input
;;;; C-n sends.

(def compose-buf "*varv write*")
(def compose-rows "The composer's height under the Inbox's thread, in rows." 6)
(defonce composing (atom nil))

(defn- same-target? [a b]
  (= (select-keys a [:kind :to :thread :ask]) (select-keys b [:kind :to :thread :ask])))

(defn composer!
  "The box for TARGET in this window, in glass-style with its cursor: what it
  holds stays while the target does, unless TARGET has :text."
  [{:keys [text] :as target}]
  (let [keep? (and (nil? text) (handle-of compose-buf) (same-target? target @composing))]
    (reset! composing target)
    (if keep?
      (tern.core/show-buffer! (handle-of compose-buf))
      (tern.core/scratch! compose-buf (or text "")))
    (tern.core/readonly! false)
    (tern.core/set-lang! "markdown")
    (glass! :cursor true)))

(defn compose!
  "Write to TARGET: {:kind :say} to the Router or a thread's Worker,
  {:kind :answer :thread :ask}, {:kind :note :thread}. The composer is a
  box at the bottom of the current window, as a chat's input; what it holds
  stays while the target does. With :focus false it shows without taking
  the cursor, as when a transcript opens."
  [{:keys [kind thread ask text] :as target} & [{:keys [focus] :or {focus true}}]]
  ;; From the list, the box opens under the selected thread, so the list keeps its rows.
  (when-let [w (and (current? list-buf) (not (window-of compose-buf)) (window-of thread-buf))]
    (tern.core/select-window! (:index w)))
  (let [back (tern.core/window)]
    (if-let [w (window-of compose-buf)]
      (tern.core/select-window! (:index w))
      (tern.core/split-below! compose-rows))
    (composer! target)
    (if focus
      (do (tern.core/set-cursor! (tern.core/buf-len))
          (when-not (= :insert (tern.core/mode)) (t/keys! "A")))
      (tern.core/select-window! back)))
  (t/message (case kind
               :say (if (= :router (:to target)) "To the Router: C-n sends, C-c C-k discards"
                        (str "To " (:to target) "'s Worker: C-n sends, C-c C-k discards"))
               :answer (str "Answer " thread " " ask ": C-n sends, C-c C-c keeps it as a draft, C-c C-k discards")
               :note (str thread "'s note: C-n sends with the picks, C-c C-c keeps it, C-c C-k discards"))))

(defn- composed-text []
  (if-let [h (handle-of compose-buf)]
    (if (current? compose-buf)
      (str/trim (tern.core/text 0 (tern.core/buf-len)))
      (in-window (window-of compose-buf) #(str/trim (tern.core/text 0 (tern.core/buf-len)))))
    ""))

(defn- close-composer! []
  (reset! composing nil)
  (when (= :insert (tern.core/mode)) (t/keys! "<Esc>"))
  (when-let [h (handle-of compose-buf)]
    (when-let [w (window-of compose-buf)]
      (tern.core/select-window! (:index w))
      (t/ex! "close"))
    (tern.core/kill-buffer! h)))

(defn- chat?
  "A transcript shows, so the composer is its input box and stays."
  []
  (some window-of (keys @transcripts)))

(defn say!
  "TEXT to the Router, or about thread TO to its Worker (the controller
  routes \"T12 ...\" there), from ORIGIN, :tern unless given, with the
  pictures at the absolute paths IMAGES."
  [text to & [origin images]]
  (let [text (if (string? to) (str to " " text) text)
        go (fn [origin] (call! {:command :say! :args (cond-> {:text text :origin origin} (seq images) (assoc :images (vec images)))}))
        ;; A controller on code from before an origin existed refuses it.
        old? (fn [e] (and (= :invalid (:error (ex-data e))) (= :origin (:field (ex-data e)))))]
    (loop [[o & more] (distinct [(or origin :tern) :tern :rex])]
      (let [r (try (go o) (catch clojure.lang.ExceptionInfo e (if (and (seq more) (old? e)) ::old (throw e))))]
        (cond (not= ::old r) (cond-> r (not= o (or origin :tern)) (assoc :old-controller o))
              :else (recur more))))))

(defn- sent-message [{:keys [to thread old-controller]}]
  (str "sent to " (cond (= :router to) "the Router" to (str to) :else "the Router")
       (when thread (str " about " thread))
       (when old-controller (str " (as " (name old-controller) ": varv runs code from before this origin)"))))

(defcommand varv-compose-send "Send what the composer holds (C-n)." []
  (let [{:keys [kind thread ask to]} @composing
        text (composed-text)]
    (cond
      (nil? kind) (t/message "nothing to send")
      (and (= :say kind) (str/blank? text)) (t/message "write something first")
      :else
      (do (if (and (= :say kind) (chat?))
            ;; As a chat: the box empties and keeps the cursor for what comes next.
            (tern.core/scratch! compose-buf "")
            (close-composer!))
          (case kind
            ;; A refused message goes back into the box, unless something was typed since.
            :say (async! #(say! text to) #(t/message (sent-message %))
                         (fn [_] (when-let [h (handle-of compose-buf)]
                                   (when (str/blank? (composed-text)) (tern.core/set-text! h text)))))
            :answer (act! #(do ((pane 'answer!) thread ask text) ((pane 'send!) thread)) (str "sent " thread))
            :note (act! #(do ((pane 'note!) thread text) ((pane 'send!) thread)) (str "sent " thread)))))))

(defcommand varv-compose-keep "Keep the answer or note as the thread's draft without sending (C-c C-c)." []
  (let [{:keys [kind thread ask]} @composing
        text (composed-text)]
    (close-composer!)
    (case kind
      :answer (act! #((pane 'answer!) thread ask text) (str "kept as " thread "'s draft"))
      :note (act! #((pane 'note!) thread text) (str "kept as " thread "'s note"))
      (t/message "discarded: only answers and notes keep a draft"))))

(defcommand varv-compose-discard "Close the composer without sending (C-c C-k); under a transcript, empty it." []
  (if (chat?) (tern.core/scratch! compose-buf "") (close-composer!))
  (t/message "discarded"))

(defcommand varv-write "Write to this view's Router or Worker; C-n sends." []
  (let [{:keys [target]} (get @transcripts (:name (t/buffer)))
        thread (or (when (string? target) target) (:thread (here)))]
    (if (or (= :router target) (nil? thread))
      (compose! {:kind :say :to :router})
      (compose! {:kind :say :to thread}))))

(defcommand varv-write-paste "Cmd+V in a Router or Worker transcript: the text goes into its composer, as i then Cmd+V would put it." []
  (t/run-command "varv-write")
  (when (and (current? compose-buf) (= :insert (tern.core/mode)))
    (tern.core/feed (tern.core/parse-key "<paste>"))))

(defcommand varv-say "Say something to varv's Router (name a thread as T12 to aim it)." []
  (compose! {:kind :say :to :router}))

;;; The popup: Cmd+I, anywhere, opens a small window on Tern with
;;; TERN_VARV=popup, a box to write to the Router and nothing else. C-n, or
;;; RET in Normal state, sends it as [popup] and closes; ESC in Normal state
;;; or C-c C-c closes and keeps the draft for next time; C-c C-k discards.
;;; The draft is saved as you type, so a window closed by accident keeps it:
;;; in memory (popup-live-file) while the popup is open, on disk once it closes.
;;; With TERN_VARV_POPUP_IMAGE, a screenshot's path (Cmd+Shift+I, T353), the
;;; picture shows above the box and goes with what you send, which may then
;;; be empty; closing without sending deletes it.

(def popup-buf "*varv popup*")

(defn popup-draft-file []
  (str (app-dir (or (not-empty (System/getenv "XDG_STATE_HOME")) (str (System/getenv "HOME") "/.local/state"))) "/popup-draft.md"))

(defn popup-live-file
  "The draft while the popup is open, in the runtime directory's tmpfs: a
  write to a busy disk can wait for seconds, and it would hold up typing
  (a future is a fiber on the same thread, so it would too). Newer
  than popup-draft-file while it exists. Named after that file, so another
  state directory has its own. Nil without XDG_RUNTIME_DIR."
  []
  (when-let [run (not-empty (System/getenv "XDG_RUNTIME_DIR"))]
    (str run "/tern/popup-draft-" (Integer/toHexString (.hashCode (popup-draft-file))) ".md")))

(defonce popup (atom nil)) ; {:saved text :sending bool :done bool :image path :sent bool}, while this Tern is the popup

(def popup-shot-buf "*varv popup shot*")

(defn popup-image
  "The screenshot to send with the popup's words: TERN_VARV_POPUP_IMAGE, when the file is there."
  []
  (some-> (System/getenv "TERN_VARV_POPUP_IMAGE") not-empty (#(when (.exists (java.io.File. %)) %))))
(def popup-box-rows "The box's height under a screenshot, in rows." 6)

(defn- drop-shot!
  "Delete the popup's screenshot unless it was sent: it stays only where a
  message took it."
  []
  (let [{:keys [image sent]} @popup]
    (when (and image (not sent))
      (.delete (java.io.File. image))
      (swap! popup dissoc :image))))

(defn- fit
  "S cut to N characters, ending in … when cut."
  [s n]
  (if (<= (count s) n) s (str (subs s 0 (max 0 (dec n))) "…")))

(defn- draw-shot!
  "Buffer popup-shot-buf: the screenshot IMAGE as large as fits a terminal of
  ROWS and COLS above the box, under a line that says what it is. With SEND?,
  also the picture itself to the terminal."
  [image [rows cols] send?]
  (let [[pw ph] (or (png-size image) [16 10])
        {:keys [ratio]} (image-config)
        ;; The window: its rows less the heading (it has no mode line).
        room (max 2 (- rows popup-box-rows 1 1))
        width (max 4 (min (- cols 2) (long (/ room (* ratio (/ (double ph) (max 1 pw))))) 128))
        [icols irows] (v/image-size [pw ph] width ratio)
        id (v/image-id (str image " " (.lastModified (java.io.File. image)) " " icols "x" irows))
        heading (fit (format "Screenshot %dx%d, sent with your words" pw ph) (max 1 (dec cols)))
        h (show! popup-shot-buf (str/join "\n" (cons heading (v/image-lines icols irows))) "markdown" :glass true)]
    (tern.core/set-images! h (vec (for [r (range irows)] [(inc r) id r])))
    (when send? (send-images! [[id (v/image-command image id icols irows)]]))))

(defn- show-shot!
  "The screenshot IMAGE in this window above the box, drawn again whenever
  the terminal's size changes: at startup Tern does not know it yet, and the
  terminal keeps the alternate screen's images apart, so the picture itself
  goes once the editor runs."
  [image]
  (draw-shot! image (tern.core/size) false)
  (let [drawn (atom nil)]
    (t/every! ::popup-shot 200 (fn []
                                 (let [size (tern.core/size)]
                                   (when (not= size @drawn)
                                     (reset! drawn size)
                                     (draw-shot! image size true)))))))

(defn- popup-text []
  (if (handle-of popup-buf)
    (if (current? popup-buf)
      (tern.core/text 0 (tern.core/buf-len))
      (in-window (window-of popup-buf) #(tern.core/text 0 (tern.core/buf-len))))
    ""))

(defn- write-draft! [path text]
  (let [f (java.io.File. path) tmp (java.io.File. (str path ".tmp"))]
    (.mkdirs (.getParentFile f))
    (spit tmp text)
    (.renameTo tmp f)))

(defn- keep-draft!
  "TEXT is the draft on disk, a blank one none; the live file goes after."
  [text]
  (when (not= text (:kept @popup))
    (if (str/blank? text)
      (.delete (java.io.File. (popup-draft-file)))
      (write-draft! (popup-draft-file) text))
    (swap! popup assoc :kept text))
  (some-> (popup-live-file) java.io.File. .delete)
  (swap! popup assoc :saved text))

(defn- save-draft!
  "Keep what the box holds as the draft while the popup is open."
  []
  (when (and (handle-of popup-buf) (not (:done @popup)))
    (let [text (popup-text)]
      (when (not= text (:saved @popup))
        (if-let [live (popup-live-file)]
          (do (write-draft! live text)
              (swap! popup assoc :saved text))
          (keep-draft! text))))))

(defn- notify!
  "A desktop notification, which Dusk shows; it outlives this Tern. Only a
  failed send raises one, and the popup stays open then."
  [summary body]
  (try
    ((requiring-resolve 'babashka.process/process) {:out :discard :err :discard :in ""}
     "notify-send" "-a" "varv" "-t" "2500" summary body)
    (catch Throwable _ nil)))

(defn- popup-quit!
  "Quit. KEEP false: what the box holds is sent or discarded, so it is no
  draft, and the :quit hook must not save it again. A screenshot not sent is
  deleted either way."
  [keep]
  (keep-draft! (if keep (popup-text) ""))
  (swap! popup assoc :done true)
  (drop-shot!)
  (t/ex! "qa!"))

(defn popup-send!
  "Send the box to the Router as [popup], then close; closing is the only
  confirmation (T382: no desktop notification on success). A refusal keeps
  the popup open with the text and raises a notification saying why. If the
  user edited the box while sending, keep the popup open with the new edits
  instead of discarding them."
  []
  (let [raw (popup-text)
        text (str/trim raw)
        image (:image @popup)]
    (cond
      (:sending @popup) (t/message "sending...")
      (and (str/blank? text) (not image)) (t/message "write something first")
      :else
      (do (save-draft!)
          (swap! popup assoc :sending true)
          (t/message "sending...")
          (async! #(if image (say! text :router :popup [image]) (say! text :router :popup))
                  (fn [r]
                    (when image (swap! popup assoc :sent true :image nil))
                    (let [unchanged? (= (str/trim (popup-text)) text)]
                      (if unchanged?
                        (popup-quit! false)
                        (do (swap! popup assoc :sending false)
                            (save-draft!)
                            (t/message "Sent previous message; keeping your new edits")))))
                  (fn [e]
                    (swap! popup assoc :sending false)
                    (notify! "varv: not sent" (str (or (ex-message e) e) "\nThe popup kept your text."))))))))

(defn popup-close!
  "Close the popup and keep what it holds as the draft."
  []
  (popup-quit! true))

(defn popup-discard! [] (popup-quit! false))

(defn- in-normal
  "A key's action: F in Normal state, else the key for the Vim engine, so
  RET still breaks a line and ESC still leaves Insert."
  [key f]
  (fn [] (if (= :normal (tern.core/mode)) (f) (tern.core/feed (tern.core/parse-key key)))))

(defn open-popup!
  "The popup: the box as the whole window, holding the last draft, in Insert."
  []
  (let [text-of (fn [path] (when (and path (.exists (java.io.File. path))) (slurp path)))
        kept (or (text-of (popup-draft-file)) "")
        live (text-of (popup-live-file))
        draft (or live kept)
        image (popup-image)]
    (reset! popup {:saved draft :kept kept :image image})
    ;; Left by a popup that did not get to close.
    (when live (keep-draft! draft))
    (t/ex! "only")
    (when image
      (show-shot! image)
      (tern.core/split-below! popup-box-rows))
    (tern.core/scratch! popup-buf draft)
    (tern.core/readonly! false)
    (tern.core/set-lang! "markdown")
    ;; The Inbox's glass, with a cursor, as it is for typing.
    (glass! :cursor true)
    ;; Long lines wrap at the window's edge, on screen only: the text sent
    ;; keeps its own line breaks, and j and k move by visual row.
    (t/wrap! true :local)
    (tern.core/set-cursor! (tern.core/buf-len))
    (when-not (= :insert (tern.core/mode)) (t/keys! "A")))
  (doseq [[k f] [["C-n" popup-send!] ["RET" (in-normal "RET" popup-send!)] ["ESC" (in-normal "ESC" popup-close!)]
                 ["C-c C-c" popup-close!] ["C-c C-k" popup-discard!]]]
    (t/bind! [:buffer popup-buf] k f))
  (t/every! ::popup-draft 300 save-draft!)
  (t/add-hook! :quit ::popup-draft #(do (t/cancel! ::popup-shot)
                                      (when (and (handle-of popup-buf) (not (:done @popup))) (keep-draft! (popup-text)))
                                      (drop-shot!)))
  ;; varv's code loads now, not on the first send.
  (future (try (load-varv!) (catch Throwable _ nil)))
  (t/message (if (:image @popup)
                "C-n sends with the shot; ESC drops it"
                "To the Router: C-n, or RET in Normal, sends; ESC closes and keeps it; C-c C-k discards")))

;;; Docs and images.

(defonce docs (atom []))

(defcommand varv-docs "varv's Docs: the explainers and plans in the phone's Docs list, newest first." []
  (async! #(do (load-varv!) (require 'varv.docs) ((requiring-resolve 'varv.docs/listing) ((requiring-resolve 'varv.docs/roots))))
          (fn [ds]
            (reset! docs (vec ds))
            (show! "*varv docs*" (str/join "\n" (cons "varv docs"
                                                     (for [{:keys [title description path thread]} ds]
                                                       (str "* " (when thread (str thread " ")) title "\n  " description "\n  " path))))
                   "org" :glass true))))

(defn image-dirs [] [(expand-home (or (System/getenv "VARV_IMAGE_DIR") "~/Pictures/varv-images"))])

(defn batches []
  (->> (image-dirs)
       (mapcat (fn [d] (for [day (or (.listFiles (java.io.File. d)) []) :when (.isDirectory day)
                             b (or (.listFiles day) []) :when (.isDirectory b)] b)))
       (sort-by #(str (.getName (.getParentFile %)) "/" (.getName %)) #(compare %2 %1))))

(defn prompt-of [png]
  (let [f (java.io.File. (str/replace (str png) #"\.png$" ".edn"))]
    (when (.exists f) (:prompt (try (edn/read-string (slurp f)) (catch Throwable _ nil))))))

(defcommand varv-images "varv's generated images, newest batch first, inline." []
  (let [lines (vec (mapcat (fn [b]
                             (let [pngs (sort (filter #(str/ends-with? (.getName %) ".png") (.listFiles b)))]
                               (concat [(str "* " (.getName b))]
                                       (when-let [p (some-> (first pngs) prompt-of)] [(str "  " p)])
                                       (map #(str "  " %) pngs)
                                       [""])))
                           (batches)))
        {:keys [lines images commands]} (with-images lines 1)
        h (show! "*varv images*" (str/join "\n" (cons "varv images" lines)) "org" :glass true)]
    (tern.core/set-images! h (vec images))
    (send-images! commands)))

(defcommand varv-image-resend "Send every image again, as after the terminal window was replaced." []
  (reset! images-sent #{})
  (tern.core/invalidate)
  (t/message "images sent again on the next draw"))

;;; Going to a thread: from a notification's click or TERN_VARV.

(defn jump!
  "After a fetch, the cursor to the thread and ask goto! asked for, in the
  window showing them, which becomes current, as eng/varv-inbox--jump does.
  While another fetch follows (AGAIN) and the ask is not drawn yet, it waits
  for that one."
  [again]
  (when-let [{:keys [thread ask]} (:jump @inbox)]
    (let [st @inbox
          outline (= :outline (:view st))
          buf (if outline outline-buf thread-buf)
          vl (if outline (:outline-view st) (when (= thread (:thread-shown st)) (:thread-view st)))
          i (when (seq vl) (v/jump-index vl thread ask outline))
          found (and i (or (nil? ask) (v/ask-heading? (nth vl i) ask)))]
      (when (or found (not again))
        (swap! inbox dissoc :jump)
        (when (seq vl)
          (when-let [w (window-of buf)] (tern.core/select-window! (:index w)))
          (when i (goto-line! buf i))
          (tell-selection!))))))

(defn goto!
  "Show the Inbox at THREAD with the cursor on its ASK, once the fetch
  varv-inbox starts has drawn it."
  [thread ask]
  (when thread
    (swap! inbox #(-> % (assoc :selected thread :jump {:thread thread :ask ask}) (dissoc :anchor)))
    (t/run-command "varv-inbox")
    (select! thread)))

(defn open-view!
  "View S: inbox, router, docs, images, \"goto T12 a3\" or \"worker T12\"."
  [s]
  (let [[verb a b] (str/split (str/trim (str s)) #"\s+")]
    (case verb
      "inbox" (t/run-command "varv-inbox")
      "router" (t/run-command "varv-router")
      "docs" (t/run-command "varv-docs")
      "images" (t/run-command "varv-images")
      "goto" (goto! a b)
      "worker" (open-worker! a)
      "popup" (open-popup!)
      (t/error-message "varv: no view" s))))

;;; The desktop's colours (T447): varv's panes sit on the terminal's glass
;;; beside skal and jjui, so they take the design tokens' colour roles
;;; (~/.config/design/tokens.edn) over Tern's Doom One.

(def token-faces
  "Each Tern face a design token colour role draws."
  {"text" :text "message" :text "linenr_cur" :text
   "strong" :text "emph" :text "under" :text
   "comment" :text-faint "nontext" :text-faint "linenr" :text-faint
   "meta" :text-faint "tag" :text-faint "strike" :text-faint
   "h4" :text-dim "table" :text-dim
   "keyword" :current "heading" :current "link" :current "h3" :current
   "def" :accent "which_key" :accent "cursor" :accent "h2" :accent
   "string" :ok "added" :ok "done" :ok "verbatim" :ok
   "err" :danger "removed" :danger
   "warn" :warn "changed" :warn "todo" :warn "date" :warn "orgcode" :warn
   "bg" :bg "hide" :bg "cursorline" :raised "visual" :raised})

(defn token-face-values
  "The faces COLORS (the tokens' :color map) sets, as [face rgb]."
  [colors]
  (for [[face role] (sort token-faces)
        :let [hex (get colors role)]
        :when (and (string? hex) (re-matches #"#[0-9a-fA-F]{6}" hex))]
    [face (Long/parseLong (subs hex 1) 16)]))

(defn design-faces!
  "Tern's faces in the design tokens' colours, from FILE (default
  ~/.config/design/tokens.edn); without the file, Doom One stays."
  ([] (design-faces! (str (System/getenv "HOME") "/.config/design/tokens.edn")))
  ([file]
   (when (.exists (java.io.File. ^String file))
     (doseq [[face rgb] (token-face-values (:color (edn/read-string (slurp file))))]
       (tern.core/set-face! face rgb)))))

(defn start-from-env!
  "TERN_VARV, a view as open-view! takes it: what `varv inbox` and a click on
  a notification open Tern on, in the desktop's colours."
  []
  (when-let [s (or (System/getenv "TERN_VARV") (System/getenv "TERN_BBH"))]
    (try (design-faces!) (catch Exception e (t/error-message "varv: design tokens:" (ex-message e))))
    (t/post! #(open-view! s))))

(defn frontend?
  "Whether this Tern shows varv: started on a view, or its Inbox listens."
  []
  (boolean (or (and (or (System/getenv "TERN_VARV") (System/getenv "TERN_BBH")) (not= "popup" (or (System/getenv "TERN_VARV") (System/getenv "TERN_BBH")))) @listener)))

(defn views
  "The views a window chooser offers (tern.control) in the Tern that shows
  varv; the chooser adds each working thread's \"worker T12\"."
  []
  (when (frontend?)
    [{:id "inbox" :title "Inbox"} {:id "router" :title "Router"}
     {:id "docs" :title "Docs"} {:id "images" :title "Images"}]))

;;; Keys: the Emacs Inbox's, so the hands need nothing new.

(def inbox-keys
  [["RET" "varv-inbox-ret"] ["." "varv-inbox-pick-recommended"] ["i" "varv-inbox-answer"] ["r" "varv-inbox-read"]
   ["s" "varv-inbox-send"] ["S" "varv-inbox-send-all"] ["C-n" "varv-inbox-send"] ["C-c C-k" "varv-inbox-clear"]
   ["A" "varv-inbox-approve"] ["m" "varv-inbox-read"] ["M" "varv-inbox-read-all"] ["U" "varv-inbox-unread"]
   ["D" "varv-inbox-dismiss"] ["a" "varv-inbox-archive"] ["x" "varv-inbox-cancel"] ["d" "varv-inbox-defer"] ["u" "varv-inbox-resume"]
   ["R" "varv-router"] ["] t" "varv-inbox-next-waiting"] ["[ t" "varv-inbox-previous-waiting"]
   ["o" "varv-inbox-other-pane"] ["g v" "varv-inbox-toggle-view"] ["J" "varv-inbox-jjui"] ["g J" "varv-inbox-jjui-close"]
   ["g r" "varv-inbox-refresh"] ["g n" "varv-inbox-do-not-disturb"] ["g a" "varv-inbox-accept-all-followups"]
   ["g x" "varv-inbox-dismiss-all-followups"] ["g ?" "varv-inbox-help"] ["TAB" "varv-inbox-fold"]
   ["S-TAB" "varv-inbox-fold-all"] ["n" "varv-inbox-note"] ["q" "varv-inbox-quit"]])

(def list-keys
  ;; g? names 1-9, . and s in the list, so they act on the selected thread's newest ask here too.
  [["." "varv-inbox-pick-recommended"] ["s" "varv-inbox-send"]
   ["j" "varv-threads-next"] ["k" "varv-threads-previous"] ["n" "varv-threads-next"] ["p" "varv-threads-previous"]
   ["<down>" "varv-threads-next"] ["<up>" "varv-threads-previous"]
   ["] t" "varv-inbox-next-waiting"] ["[ t" "varv-inbox-previous-waiting"] ["o" "varv-inbox-other-pane"]
   ["TAB" "varv-inbox-other-pane"] ["i" "varv-inbox-answer"] ["RET" "varv-inbox-ret"] ["A" "varv-inbox-approve"]
   ["r" "varv-inbox-read"] ["m" "varv-inbox-read"] ["M" "varv-inbox-read-all"] ["U" "varv-inbox-unread"] ["D" "varv-inbox-dismiss"]
   ["a" "varv-inbox-archive"] ["x" "varv-inbox-cancel"] ["u" "varv-inbox-resume"] ["R" "varv-router"]
   ["J" "varv-inbox-jjui"] ["g J" "varv-inbox-jjui-close"] ["S" "varv-inbox-send-all"]
   ["C-n" "varv-inbox-send"] ["g r" "varv-inbox-refresh"] ["g n" "varv-inbox-do-not-disturb"]
   ["g v" "varv-inbox-toggle-view"] ["g a" "varv-inbox-accept-all-followups"] ["g x" "varv-inbox-dismiss-all-followups"]
   ["g ?" "varv-inbox-help"] ["q" "varv-inbox-quit"]])

(def transcript-keys
  [["i" "varv-write"] ["a" "varv-write"] ["C-n" "varv-write"] ["TAB" "varv-transcript-fold"]
   ["RET" "varv-open-at-point"] ["g r" "varv-transcript-reload"] ["g x" "varv-open-at-point"]
   ["[ w" "varv-transcript-previous-worker"] ["] w" "varv-transcript-next-worker"]
   ["<paste>" "varv-write-paste"] ["q" "varv-transcript-quit"] ["g ?" "varv-inbox-help"]])

(defn- page-window
  "The window M-j and M-k page: from the composer, the view above it; from
  the thread list, the thread under it; else this one."
  []
  (let [here (tern.core/window)
        me (some #(when (= here (:index %)) %) (tern.core/windows))]
    (cond (current? compose-buf)
          (let [names (into {} (map (juxt :handle :name)) (tern.core/buffers))
                views (filter #(let [n (names (:buffer %))]
                                 (or (contains? @transcripts n) (#{thread-buf outline-buf} n)))
                              (tern.core/windows))]
            (or (some #(when (= (:y me) (+ (:y %) (:h %))) %) views) (first views) me))
          (current? list-buf) (or (window-of thread-buf) me)
          :else me)))

(defn- page! [n]
  (when-let [w (page-window)] (tern.core/scroll-window! (:index w) n)))

(defcommand varv-page-down "Page the view down (M-j), from the composer or the thread list too, as the Emacs composer's M-j; at the end it follows again." []
  (page! 1))
(defcommand varv-page-up "Page the view up (M-k), from the composer or the thread list too, as the Emacs composer's M-k." []
  (page! -1))

(def page-list-keys
  "Docs' and images' keys, which g? lists (q closes, as any *special* buffer)."
  {"*varv docs*" [["RET" "varv-open-at-point"] ["g r" "varv-docs"] ["g ?" "varv-inbox-help"]]
   "*varv images*" [["RET" "varv-open-at-point"] ["g r" "varv-images"] ["g ?" "varv-inbox-help"]]})

(def page-keys
  "In every varv buffer, normal state and insert, as in the Emacs composer."
  [["M-j" "varv-page-down"] ["M-k" "varv-page-up"]])

(defcommand varv-inbox-help "The varv keys of this buffer." []
  (let [n (:name (t/buffer))
        ks (cond (= n list-buf) list-keys (#{"*varv docs*" "*varv images*"} n) (get page-list-keys n)
                 (str/starts-with? n "*varv ") (if (contains? @transcripts n) transcript-keys inbox-keys) :else inbox-keys)]
    (t/show-text! "*varv help*" (str/join "\n" (list* "varv keys   q closes" (str "status     " (header-status (:header @inbox)))
                                                    (for [[k c] (concat ks page-keys)] (format "%-10s %-28s %s" k c (first (str/split-lines (:doc (get @t/commands c) ""))))))))
    (glass!)))

(defcommand varv-inbox-quit "Close the Inbox's views." []
  (doseq [n [list-buf thread-buf outline-buf]] (when-let [h (handle-of n)] (tern.core/kill-buffer! h)))
  (t/ex! "only"))

(defn bind-keys! []
  (doseq [b [outline-buf thread-buf]
          [k c] inbox-keys]
    (t/bind! [:buffer b] k c))
  (doseq [b [outline-buf thread-buf list-buf compose-buf "*varv docs*" "*varv images*"]
          [k c] page-keys]
    (t/bind! [:buffer b] k c))
  (doseq [n (range 1 10)
          b [outline-buf thread-buf list-buf]]
    (t/bind! [:buffer b] (str n) (str "varv-inbox-pick-" n)))
  (doseq [[k c] list-keys] (t/bind! [:buffer list-buf] k c))
  (doseq [[k c] [["C-n" "varv-compose-send"] ["C-c C-c" "varv-compose-keep"] ["C-c C-k" "varv-compose-discard"]]]
    (t/bind! [:buffer compose-buf] k c))
  (doseq [[b ks] page-list-keys, [k c] ks] (t/bind! [:buffer b] k c))
  (t/bind! [:normal] "SPC i" "varv-inbox" "varv inbox")
  (t/group! "SPC o b" "varv")
  (doseq [[k c l] [["SPC o b i" "varv-inbox" "Inbox"] ["SPC o b r" "varv-router" "Router"] ["SPC o b s" "varv-say" "Say to the Router"]
                   ["SPC o b d" "varv-docs" "Docs"] ["SPC o b m" "varv-images" "Images"] ["SPC o i" "varv-say" "Say to varv"]
                   ["SPC m r" "varv-router" "varv Router"] ["SPC m i" "varv-inbox" "varv Inbox"]]]
    (t/bind! [:normal] k c l)))

(defn transcript-keys! [name]
  (doseq [[k c] (concat transcript-keys page-keys)] (t/bind! [:buffer name] k c)))

;;; Panes (T415): under Rex, the view's bottom part, the thread list or
;;; the input box, shows in a Rex pane of its own under this one
;;; (tern.pair), which segel stacks with a gap, each pane its own glass.

(defn pane-rows
  "The rows the bottom pane wants for what shows now, the command line
  included: list-rows and the command line under both the Inbox's thread
  list and a page's input box, so going between them moves no split
  (o7507); nil for a view of one window."
  []
  (when (or (and (window-of compose-buf) (chat?)) (and (window-of list-buf) (window-of thread-buf)))
    (inc (:list-rows @config))))

(defn sync-pane!
  "The bottom pane as the view wants it: made, sized, or closed. Only in
  the Tern that shows varv (not the popup), when :panes is on."
  []
  (when (and (:panes @config) (frontend?) (pair/available?))
    (pair/sync! :varv (pane-rows))))

(defn panes!
  "Whether the views' bottom part shows in a Rex pane of its own: true by
  default under Rex. In init.clj, (tern.mod.varv/panes! false)."
  [on]
  (swap! config assoc :panes (boolean on))
  (when-not on (pair/sync! :varv nil)))

(defn init! []
  (bind-keys!)
  ;; Closing the bottom pane closes the view, as closing its window would.
  (t/add-hook! :pair-closed ::panes (fn [owner] (when (and (= :varv owner) (frontend?)) (t/ex! "qa!"))))
  (t/every! ::panes 200 sync-pane!)
  (t/add-hook! :after-command ::follow follow-list!)
  (t/every! ::follow 150 #(do (follow-list!) (tell-selection!) (rewrap!)))
  (t/add-hook! :after-command ::selection tell-selection!)
  (t/add-hook! :startup ::env start-from-env!)
  (t/add-hook! :quit ::listener unlisten!)
  (control/view-source! :varv views open-view!))

(t/module! :varv "varv super's frontend: the Inbox, the Router's and Workers' transcripts, Docs and images." init!)
