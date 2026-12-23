;; Utkik's decision inbox in Tern: every source's threads (varv, agy, local
;; and any later connector) with their open decision cards, the selected
;; thread over the thread list, under Kaj a pane of its own (tern.pair) as in
;; varv's Inbox (gv: every thread in one outline). It talks
;; only to `utkik serve`'s loopback EDN socket (tern.utkik.client) and never
;; loads varv's code; tern.utkik.view holds the pure parts. On a varv thread
;; RET and J reach into tern.mod.varv when it is loaded.
(ns tern.mod.utkik
  (:require [clojure.string :as str]
            [tern.api :as t :refer [defcommand]]
            [tern.control :as control]
            [tern.doc :as doc]
            [tern.pair :as pair]
            [tern.utkik.client :as client]
            [tern.utkik.view :as v]))

(declare refresh! redraw! select! here draw-list! draw-thread! other-pane! compose! open-thread!)

;;; Talking to utkik.

(defn call!
  "COMMAND with ARGS to utkik serve: its :ok value, or a thrown refusal."
  [command args]
  (client/request! command args))

(defn async!
  "F on another fiber, then (DONE result) on the main loop; a failure is a
  message, after (FAILED e) when given."
  ([f] (async! f (fn [_])))
  ([f done] (async! f done nil))
  ([f done failed]
   (future
     (try (let [r (f)] (t/post! #(done r)))
          (catch Throwable e
            (t/post! #(do (when failed (failed e))
                          (t/error-message (str "utkik: " (or (ex-message e) e))))))))))

(defn act!
  "COMMAND with ARGS, then MSG (a string or a fn of the result) and a reload."
  [command args & [msg]]
  (async! #(call! command args)
          (fn [r] (when msg (t/message (if (fn? msg) (msg r) msg))) (refresh!))))

;;; Buffers.

(def list-buf "*utkik threads*")
(def thread-buf "*utkik thread*")
(def outline-buf "*utkik inbox*")
(def compose-buf "*utkik write*")
(def help-buf "*utkik help*")

(def glass-style "nostatus noeob glass noecho")

(defn handle-of [name] (:handle (some #(when (= name (:name %)) %) (tern.core/buffers))))

(defn window-of [name]
  (when-let [h (handle-of name)] (some #(when (= h (:buffer %)) %) (tern.core/windows))))

(defn current? [name] (= name (:name (t/buffer))))

(defn in-window [w f]
  (let [back (tern.core/window)]
    (tern.core/select-window! (:index w) :raw)
    (try (f) (finally (tern.core/select-window! back :raw)))))

(defn glass! [& {:keys [cursor]}]
  (t/ex! (str "setlocal " glass-style (if cursor " cursor nocursorline" " nocursor cursorline"))))

(defn- buf-text [name]
  (cond (current? name) (tern.core/text 0 (tern.core/buf-len))
        (window-of name) (in-window (window-of name) #(tern.core/text 0 (tern.core/buf-len)))))

(defn show!
  "Buffer NAME with TEXT, read-only Org in glass-style: redrawn in place when
  it exists, else made in this window; with :wrap it soft-wraps. DOC is
  its blocks (tern.doc), set even when the text stays: a list row's line
  cuts a title its block has whole."
  [name text & {:keys [wrap doc]}]
  (if-let [h (handle-of name)]
    (when (not= text (buf-text name)) (tern.core/set-text! h text))
    (do (tern.core/scratch! name text)
        (tern.core/readonly! true)
        (tern.core/set-lang! "org")
        (when wrap (t/wrap! true :local))
        (glass!)))
  (tern.core/set-doc! (handle-of name) doc)
  (handle-of name))

(defn display! [name] (tern.core/show-buffer! (handle-of name)))

(defn cursor-line [name]
  (if (current? name)
    (first (tern.core/line-col))
    (if-let [w (window-of name)] (in-window w #(first (tern.core/line-col))) 0)))

(defn goto-line! [name l]
  (let [f #(tern.core/set-cursor! (tern.core/pos l 0))]
    (if (or (current? name) (nil? (window-of name))) (f) (in-window (window-of name) f))))

;;; State.

(defonce config
  ;; :list-rows, the thread list's height under the selected thread. :panes,
  ;; whether the list shows in a Kaj pane of its own under the thread
  ;; (tern.pair), as varv's Inbox does: TERN_UTKIK_PANES=0 or (panes! false)
  ;; turns that off.
  (atom {:list-rows 10 :panes (not= "0" (System/getenv "TERN_UTKIK_PANES"))}))

(defonce inbox
  (atom {:view :split        ; or :outline (gv)
         :folds nil
         :seen-keys #{}
         :selected nil
         :show-archived false
         :filter nil          ; nil (all) or a source keyword (f)
         :data nil            ; utkik's :sections read
         :full {}             ; {id thread}: the :thread read of threads shown whole
         :loaded? false}))

(defn shown-data
  "utkik's sections under the source filter."
  ([] (shown-data @inbox))
  ([st] (v/filter-source (:data st) (:filter st))))

(defn- now-ms [] (System/currentTimeMillis))

(defn text-cols []
  (max 20 (min 86 (dec (or (some #(some-> (window-of %) :w) [thread-buf outline-buf]) 81)))))

(defn thread-of
  "Thread ID as best known: its :thread read, else its list row."
  ([id] (thread-of @inbox id))
  ([st id]
   (let [row (some #(when (= id (:id %)) %) (v/rows (:data st)))]
     (if-let [f (get-in st [:full id])]
       (merge f (select-keys row [:bucket]))
       row))))

;;; Drawing.

(defn- with-default-folds-for [st lines]
  (let [keys (set (map :key (v/outline lines)))
        new (remove (:seen-keys st) keys)]
    (if (seq new)
      (let [defaults (v/default-folds lines (= :split (:view st)))]
        (-> st
            (update :folds #(into (or % #{}) (filter defaults new)))
            (update :seen-keys into new)))
      st)))

(defn- place [lines src l]
  (when-let [i (get src l)]
    (let [h (last (filter #(<= (:line %) i) (v/outline lines)))]
      {:key (:key h) :off (- i (:line h 0))})))

(defn- land [lines src {:keys [key off]}]
  (if-let [h (some #(when (= key (:key %)) %) (v/outline lines))]
    (let [target (+ (:line h) off)]
      (or (some (fn [[vl s]] (when (>= s target) vl)) (map-indexed vector src)) (max 0 (dec (count src)))))
    0))

(defn thread-lines [st id]
  (if-let [th (and id (thread-of st id))]
    (v/thread-lines th {:now (now-ms) :cols (text-cols)})
    [(cond (not (:loaded? st)) "Loading…" id (str "* GONE " id) :else "No threads")]))

(defn draw-thread! []
  (let [{:keys [selected] :as st} @inbox
        tl (thread-lines st selected)
        st (swap! inbox with-default-folds-for tl)
        {vl :lines src :src} (v/fold-view tl (:folds st))
        before (when (= selected (:thread-shown st)) (place (:thread-lines st) (:thread-src st) (cursor-line thread-buf)))]
    (swap! inbox assoc :thread-lines tl :thread-src src :thread-view vl :thread-shown selected)
    (when (or (window-of thread-buf) (current? thread-buf))
      (show! thread-buf (str/join "\n" vl) :wrap true :doc (doc/org-blocks vl))
      (goto-line! thread-buf (if before (land tl src before) (or (v/first-card-line vl) 0))))))

(defn draw-list! []
  (let [{:keys [selected show-archived loaded? policy] :as st} @inbox
        w (or (some-> (window-of list-buf) :w) 60)
        {:keys [lines ids] rows :doc} (if loaded?
                                       (v/list-lines (shown-data st) (max 30 (- w 2)) (now-ms) show-archived policy)
                                       {:lines ["Loading…"] :ids [nil]})]
    (swap! inbox assoc :list-ids (vec ids))
    (show! list-buf (str/join "\n" lines) :doc (when rows (doc/list-blocks rows)))
    (when-let [i (and selected (some (fn [[i id]] (when (= id selected) i)) (map-indexed vector ids)))]
      (when (not= i (cursor-line list-buf)) (goto-line! list-buf i)))))

(defn draw-outline! []
  (let [{:keys [loaded? show-archived] :as st} @inbox
        lines (let [ls (v/outline-lines (shown-data st) {:now (now-ms) :cols (text-cols)} show-archived)]
                (cond (seq ls) ls loaded? ["No threads"] :else ["Loading…"]))
        st (swap! inbox with-default-folds-for lines)
        {vl :lines src :src} (v/fold-view lines (:folds st))
        before (when (:outline-src st) (place (:outline-lines st) (:outline-src st) (cursor-line outline-buf)))]
    (swap! inbox assoc :outline-lines lines :outline-src src :outline-view vl)
    (show! outline-buf (str/join "\n" vl) :wrap true :doc (doc/org-blocks vl))
    (when before (goto-line! outline-buf (land lines src before)))))

(defn badge! []
  (let [n (get-in @inbox [:data :badge] 0)
        f (:filter @inbox)
        mode (some-> (get-in @inbox [:policy :accept-mode]) name)]
    (tern.core/status! (str (if (pos? n) (str "utkik ● " n) "")
                            (when mode (str " [" mode "]"))
                            (when f (str " [" (name f) "]"))))))

(defn redraw! []
  (badge!)
  (when (or (window-of outline-buf) (current? outline-buf)) (draw-outline!))
  (when (or (window-of list-buf) (current? list-buf)) (draw-list!))
  (when (or (window-of thread-buf) (current? thread-buf)) (draw-thread!)))

;;; Loading.

(defonce ^:private refreshing (atom :idle))

(defn- fetch-full [id] (when id (try (call! :thread {:id id}) (catch clojure.lang.ExceptionInfo _ nil))))

(defn refresh!
  "Read the sections and the selected thread from utkik, then redraw. One
  read at a time: asks while one runs make one more after it."
  []
  (if (not= :idle @refreshing)
    (reset! refreshing :again)
    (do (reset! refreshing :running)
        (let [sel0 (:selected @inbox)]
          (async! #(let [data (call! :sections {:include-archived true})
                         pol (try (call! :policy {}) (catch Throwable _ nil))]
                     {:data data :policy pol :full (fetch-full sel0)})
                  (fn [{:keys [data policy full]}]
                    (let [again (= :again @refreshing)]
                      (reset! refreshing :idle)
                      (swap! inbox (fn [st]
                                     (let [before (v/shown-ids (shown-data st) (:show-archived st))
                                           st' (cond-> (assoc st :data data :loaded? true)
                                                 policy (assoc :policy policy)
                                                 (and sel0 full) (assoc-in [:full sel0] full))
                                           d' (shown-data st')
                                           now (v/shown-ids d' (:show-archived st'))
                                           sel (or (some #{(:goto st)} now)
                                                   (v/choose (:selected st) before now (set (v/waiting-ids d'))))]
                                       (cond-> (assoc st' :selected sel)
                                         (some #{(:goto st)} now) (dissoc :goto)))))
                      (redraw!)
                      (let [{:keys [selected full]} @inbox]
                        (when (and selected (not= selected sel0) (not (contains? full selected))) (select! selected)))
                      (when again (refresh!))))
                  (fn [_] (reset! refreshing :idle)))))))

(defonce ^:private loader (atom {:running false :wanted nil}))

(defn- run-loader! []
  (when-let [id (let [{:keys [running wanted]} @loader]
                  (when (and (not running) wanted) (swap! loader assoc :running true :wanted nil) wanted))]
    (async! #(fetch-full id)
            (fn [full]
              (swap! loader assoc :running false)
              (when full (swap! inbox assoc-in [:full id] full))
              (when (= id (:selected @inbox)) (draw-thread!))
              (run-loader!))
            (fn [_] (swap! loader assoc :running false) (run-loader!)))))

(defn select!
  "Thread ID becomes the selected one: the list's cursor goes to it and the
  thread pane shows it at once, then its full read loads (latest wins)."
  [id]
  (swap! inbox assoc :selected id)
  (when-let [i (some (fn [[i x]] (when (= x id) i)) (map-indexed vector (:list-ids @inbox)))]
    (when (not= i (cursor-line list-buf)) (goto-line! list-buf i)))
  (draw-thread!)
  (when id (swap! loader assoc :wanted id) (run-loader!)))

;;; Push: utkik POSTs "changed" to each registered port after a commit.

(defonce listener (atom nil))

(defn listen!
  "Listen on a loopback port and register it with utkik (:register-view!),
  so its commits reload the inbox without polling."
  []
  (when-not @listener
    (let [server (java.net.ServerSocket. 0 50 (java.net.InetAddress/getByName "127.0.0.1"))
          port (.getLocalPort server)]
      (reset! listener server)
      (async! #(call! :register-view! {:port port}))
      (future
        (loop []
          (when-let [c (try (.accept server) (catch Throwable _ nil))]
            (try (let [in (java.io.BufferedReader. (java.io.InputStreamReader. (.getInputStream c) "UTF-8"))
                       head (loop [ls []] (let [l (.readLine in)] (if (or (nil? l) (= "" l)) ls (recur (conj ls l)))))
                       n (or (some #(some-> (re-find #"(?i)^content-length:\s*(\d+)" %) second parse-long) head) 0)
                       buf (char-array n)]
                   (loop [k 0] (when (< k n) (let [r (.read in buf k (- n k))] (when (pos? r) (recur (+ k r))))))
                   (let [[verb a] (str/split (str/trim (String. buf)) #"\s+")]
                     (if (= "goto" verb)
                       (t/post! #((resolve 'tern.mod.utkik/goto!) a))
                       (t/post! refresh!))))
                 (catch Throwable _ nil)
                 (finally (try (.close c) (catch Throwable _ nil))))
            (recur)))))))

(defn unlisten! []
  (when-let [s @listener]
    (try (.close s) (catch Throwable _ nil))
    (reset! listener nil)))

;;; Where the cursor is.

(defn here
  "{:thread id :card [short-id kind] :line :key :row} under the cursor."
  []
  (let [n (:name (t/buffer))
        [l _] (tern.core/line-col)
        st @inbox]
    (cond
      (= n list-buf) (let [id (get (:list-ids st) l)] {:thread (when (string? id) id) :row id})
      (= n thread-buf) (let [i (get (:thread-src st) l)
                             tl (:thread-lines st)]
                         {:thread (:selected st) :card (when i (v/card-at tl i)) :line (when i (get tl i)) :key (when i (v/key-at tl i))})
      (= n outline-buf) (let [i (get (:outline-src st) l)
                              ls (:outline-lines st)
                              ki (v/key-index (v/rows (:data st)))]
                          {:thread (when i (ki (v/thread-at ls i))) :card (when i (v/card-at ls i)) :line (when i (get ls i)) :key (when i (v/key-at ls i))})
      (= n compose-buf) (select-keys (:composing st) [:thread :card])
      :else {})))

(defn thread-here [] (or (:thread (here)) (throw (ex-info "no thread here" {}))))

(defn- card-of-kind
  "The card under the cursor when it is of KINDS, else the thread's first
  open card of KINDS: [short-id kind], or nil."
  [{:keys [thread card]} kinds]
  (if (and card (contains? kinds (second card)))
    card
    (when-let [c (some #(when (contains? kinds (keyword (name (:kind %)))) %) (v/open-cards (thread-of thread)))]
      [(str (:short-id c)) (keyword (name (:kind c)))])))

(defn follow-list!
  "In the thread list, whatever moved the cursor (j, k, gg, G, a search),
  the thread it lands on shows above."
  []
  (when (current? list-buf)
    (let [{:keys [thread]} (here)]
      (when (and thread (not= thread (:selected @inbox))) (select! thread)))))

;;; Views.

(defn- stacked []
  (let [ws (tern.core/windows)]
    (when (= 2 (count ws))
      (let [[a b] (sort-by :y ws)]
        (when (and (= (:x a) (:x b)) (= (:w a) (:w b))) [a b])))))

(defn layout-split!
  "The selected thread on top and the thread list under it, which is current."
  []
  (when-not (handle-of thread-buf) (show! thread-buf "" :wrap true))
  (when-not (handle-of list-buf) (show! list-buf ""))
  (if-let [[a b] (stacked)]
    (do (tern.core/select-window! (:index a)) (display! thread-buf)
        (tern.core/select-window! (:index b)) (display! list-buf))
    (do (t/ex! "only")
        (display! thread-buf)
        (tern.core/split-below! (:list-rows @config))
        (display! list-buf))))

(defcommand utkik-inbox "Utkik's inbox: the selected thread over every source's threads (gv: one outline)." []
  (listen!)
  (if (= :split (:view @inbox))
    (layout-split!)
    (do (t/ex! "only") (show! outline-buf "" :wrap true) (display! outline-buf)))
  (redraw!)
  (refresh!))

(defcommand utkik-inbox-toggle-view "Switch between the split view and the one-buffer outline (gv)." []
  (swap! inbox (fn [st] (-> st (update :view {:split :outline :outline :split}) (assoc :seen-keys #{} :folds nil))))
  (t/run-command "utkik-inbox"))

(defcommand utkik-inbox-refresh "Reload the inbox now; utkik's commits reload it by themselves (gr)." [] (refresh!))

(defn- step-list! [n]
  (let [ids (:list-ids @inbox)
        [l _] (tern.core/line-col)
        nxt (loop [i (+ l n)] (cond (or (< i 0) (>= i (count ids))) l (some? (get ids i)) i :else (recur (+ i n))))
        id (get ids nxt)]
    (when (not= nxt l) (goto-line! list-buf nxt))
    (when (and (string? id) (not= id (:selected @inbox))) (select! id))))

(defcommand utkik-threads-next "Next row of the thread list (j)." [] (step-list! 1))
(defcommand utkik-threads-previous "Previous row of the thread list (k)." [] (step-list! -1))

(defn- step-waiting! [n]
  (let [st @inbox
        ws (set (v/waiting-ids (shown-data st)))
        all (vec (filter string? (:list-ids st)))
        cur (or (:thread (here)) (:selected st))
        i (.indexOf ^java.util.List all cur)
        order (if (pos? n) (concat (drop (inc i) all) (take (inc i) all)) (concat (reverse (take (max i 0) all)) (reverse (drop (max i 0) all))))]
    (if-let [target (some ws order)]
      (do (select! target)
          (draw-list!)
          (when (= :outline (:view st))
            (let [{:keys [outline-lines outline-src]} @inbox
                  k (some (fn [[k id]] (when (= id target) k)) (v/key-index (v/rows (:data st))))
                  h (some #(when (= k (:key %)) %) (v/outline outline-lines))]
              (when h (goto-line! outline-buf (or (some (fn [[vl s]] (when (= s (:line h)) vl)) (map-indexed vector outline-src)) 0))))))
      (t/message "no thread waits on a decision"))))

(defcommand utkik-next-decision "Next thread that needs a decision (n)." [] (step-waiting! 1))
(defcommand utkik-previous-decision "Previous thread that needs a decision (p)." [] (step-waiting! -1))

(defn other-pane! []
  (let [target (if (current? list-buf) thread-buf list-buf)]
    (if-let [w (window-of target)] (tern.core/select-window! (:index w)) (t/message "o: only in the split view"))))

(defcommand utkik-other-pane "Move between the thread and the thread list (o; TAB in the list)." [] (other-pane!))

(defcommand utkik-fold "Fold or unfold the heading here (TAB)." []
  (when-let [k (:key (here))]
    (swap! inbox update :folds #(if (contains? % k) (disj % k) (conj (or % #{}) k)))
    (redraw!)))

(defcommand utkik-fold-all "Fold every subheading, or unfold them all (S-TAB)." []
  (swap! inbox (fn [{:keys [view thread-lines outline-lines folds] :as st}]
                 (let [all (set (map :key (v/outline (or (if (= :split view) thread-lines outline-lines) []))))]
                   (assoc st :folds (if (seq folds) #{} (set (filter #(str/includes? % "/") all)))))))
  (redraw!))

(defcommand utkik-filter "Show one source's threads, cycling all, varv, agy, local (f)." []
  (swap! inbox update :filter v/next-filter)
  (t/message (str "utkik: " (if-let [f (:filter @inbox)] (str (name f) " threads") "every source")))
  (redraw!)
  (let [ids (v/shown-ids (shown-data) (:show-archived @inbox))]
    (when-not (some #{(:selected @inbox)} ids) (select! (first ids)))))

;;; Decisions.

(defn pick! [n]
  (let [h (here)]
    (if-let [[sid] (and (:thread h) (card-of-kind h #{:choice :draft :approval}))]
      (act! :pick! {:thread (:thread h) :card sid :option n} (str "picked " n " on " sid " (s sends)"))
      (t/message "no card to pick on here"))))

(doseq [n (range 1 10)]
  (t/command! (str "utkik-pick-" n) (str "Pick option " n " of the card here.") #(pick! n) :module "tern.mod.utkik"))

(defcommand utkik-pick-recommended "Pick the recommended option of the card here (.)." []
  (let [h (here)
        [sid] (when (:thread h) (card-of-kind h #{:choice :draft :approval}))
        c (when sid (v/card-by-id (thread-of (:thread h)) sid))]
    (if (and c (v/recommended-index c))
      (act! :pick! {:thread (:thread h) :card sid :option :recommended} (str "picked the recommended option of " sid " (s sends)"))
      (t/message "nothing recommended here"))))

(defcommand utkik-answer "Answer the card here in your own words, or write a note; C-n sends, C-c C-c keeps it as a draft (i)." []
  (let [h (here)]
    (when-let [thread (:thread h)]
      (let [[sid] (card-of-kind h #{:choice :approval :draft})
            th (thread-of thread)
            c (when sid (v/card-by-id th sid))]
        (compose! (if sid
                    {:kind :answer :thread thread :card sid :text (get-in c [:draft :text])}
                    {:kind :note :thread thread :text (get-in th [:draft :text])}))))))

(defcommand utkik-send "Send the thread's picked or typed answer (s)." []
  (let [h (here)
        thread (thread-here)
        [sid] (:card h)]
    (act! :send! (cond-> {:thread thread} sid (assoc :card sid)) (str "sent " thread))))

(defcommand utkik-approve "Approve the approval card here (A)." []
  (let [h (here)]
    (if-let [[sid] (and (:thread h) (card-of-kind h #{:approval}))]
      (act! :approve! {:thread (:thread h) :card sid} (str "approved " sid))
      (t/message "no approval card here"))))

(defn- triage-card [h] (when (:thread h) (card-of-kind h #{:triage})))

(defn- on-triage? [h] (= :triage (second (:card h))))

(defcommand utkik-accept "Accept the triage card here, else archive the thread (a)." []
  (let [h (here)]
    (if (on-triage? h)
      (act! :triage! {:thread (:thread h) :card (first (:card h)) :decision :accept} "accepted")
      (let [thread (thread-here)] (act! :archive! {:thread thread} (str "archived " thread))))))

(defn- ask-until [prompt]
  (when-let [w (t/select prompt ["tomorrow" "next week" "a date…"])]
    (if (= "a date…" w) (some-> (t/read-line* "Until (YYYY-MM-DD): ") str/trim not-empty) w)))

(defcommand utkik-defer "Defer the triage card here, else snooze the thread, until tomorrow, next week or a date (d)." []
  (let [h (here)]
    (if (on-triage? h)
      (when-let [w (ask-until (str "Defer " (first (:card h)) " until: "))]
        (act! :triage! {:thread (:thread h) :card (first (:card h)) :decision :defer :until w} (str "deferred until " w)))
      (let [thread (thread-here)]
        (when-let [w (ask-until (str "Snooze " thread " until: "))]
          (act! :snooze! {:thread thread :until w} (str "snoozed until " w)))))))

(defcommand utkik-cancel "Dismiss the triage card here, else cancel the thread after asking (x)." []
  (let [h (here)]
    (if (on-triage? h)
      (act! :triage! {:thread (:thread h) :card (first (:card h)) :decision :dismiss} "dismissed")
      (let [thread (thread-here)]
        (when (t/yes? (str "Cancel " thread "?"))
          (act! :cancel! {:thread thread} (str "cancelled " thread)))))))

(defcommand utkik-dismiss "Dismiss the card here, or the thread's only open card, after asking (D)." []
  (let [h (here)
        thread (thread-here)
        sid (or (first (:card h)) (let [cs (v/open-cards (thread-of thread))] (when (= 1 (count cs)) (str (:short-id (first cs))))))]
    (if-not sid
      (t/message "D: put the cursor on the card to dismiss")
      (when (t/yes? (str "Dismiss " thread " card " sid "?"))
        (act! :dismiss! {:thread thread :card sid} (str "dismissed " sid))))))

(defn- ask-dir
  "The directory a new agy thread starts in, or nil when cancelled."
  []
  (let [home (System/getProperty "user.home")
        other "another directory…"
        w (t/select "Start agy in: " (conj (v/agy-dirs (:data @inbox) (System/getProperty "user.dir")) other))]
    (if (= other w)
      (some-> (t/read-line* "Directory: " (str home "/")) str/trim not-empty (str/replace-first #"^~(?=/|$)" home))
      w)))

(defcommand utkik-new-thread "Start a new thread: local, or agy in a directory with an optional first prompt (c)." []
  (when-let [source (some-> (t/select "New thread: " ["local" "agy"]) keyword)]
    (when-let [cwd (if (= :agy source) (ask-dir) "")]
      (when-let [title (some-> (t/read-line* (str "New " (name source) " thread: ")) str/trim not-empty)]
        ;; Esc drops the thread; a blank prompt starts the session idle.
        (when-let [body (if (= :agy source) (some-> (t/read-line* "First prompt (blank: none): ") str/trim) "")]
          (when (= :agy source) (t/message (str "starting agy in " cwd "…")))
          (async! #(call! :new-thread! (cond-> {:source source :title title}
                                         (= :agy source) (assoc :cwd cwd)
                                         (seq body) (assoc :body body)))
                  (fn [id] (t/message (str "created " id)) (when (string? id) (swap! inbox assoc :goto id)) (refresh!))))))))

(defcommand utkik-read "Mark the thread read (r, m)." []
  (let [thread (thread-here)] (act! :read! {:thread thread})))

(defcommand utkik-read-all "Mark every thread read (M)." [] (act! :read! {:all true} "all read"))

(defcommand utkik-unread "Mark the thread unread (U)." []
  (let [thread (thread-here)] (act! :unread! {:thread thread})))

(defcommand utkik-reopen "Bring an archived or snoozed thread back (u)." []
  (let [thread (thread-here)] (act! :reopen! {:thread thread} (str "reopened " thread))))

;;; Opening.

(defn- varv? [] (some? (resolve 'tern.mod.varv/open-worker!)))

(defn- kaj [& args]
  (let [{:keys [exit out err]} (apply t/sh (System/getenv "HOME") "kaj" "ctl" args)]
    (when-not (zero? exit) (throw (ex-info (str "kaj ctl " (first args) ": " (str/trim (str err out))) {})))
    out))

(defn- kaj-tabs []
  (try (:tabs ((requiring-resolve 'cheshire.core/parse-string) (kaj "status") true)) (catch Throwable _ [])))

(defn- b64 [s] (.encodeToString (java.util.Base64/getEncoder) (.getBytes (str s) "UTF-8")))

(defn- run-action! [[verb a b]]
  (case verb
    :varv ((resolve 'tern.mod.varv/open-worker!) a)
    :url (async! #(t/sh (System/getenv "HOME") "xdg-open" a))
    :kaj-select (async! #(kaj "tab.select" (str a)))
    :kaj-new (async! #(let [out (str/trim (kaj "tab.new"))
                            pane (or (some->> out (re-find #"\d+")) (throw (ex-info "kaj tab.new gave no pane" {})))]
                        (kaj "input" pane (b64 (str (when-not (str/blank? (str a)) (str "cd " (v/sh-quote a) " && ")) b "\r")))))
    :message (t/message a)))

(defn open-thread!
  "Open THREAD: utkik marks it read and answers its :jump, which RET follows
  (a varv Worker, a live or new Kaj tab for agy, a URL)."
  [thread]
  (let [ext (:external-id (thread-of thread))]
    (async! #(let [r (call! :open! {:thread thread})]
               (v/jump-action (:jump r) {:tabs (when (#{:agy :kaj-pane} (some-> r :jump :kind keyword)) (kaj-tabs)) :varv? (varv?) :ext ext}))
            (fn [action] (run-action! action) (refresh!)))))

(defn- thing-here []
  (let [[l c] (tern.core/line-col)]
    ((requiring-resolve 'tern.varv.view/thing-at) (tern.core/line-text l) c)))

(defcommand utkik-ret "Pick the option here, open a link, or open the thread (RET)." []
  (let [{:keys [line thread row]} (here)]
    (cond (= :archived row) (do (swap! inbox update :show-archived not) (draw-list!))
          (current? list-buf) (when thread (open-thread! thread))
          (and line (v/option-at line)) (pick! (v/option-at line))
          (thing-here) (let [{:keys [url path]} (thing-here)]
                         (if url (run-action! [:url url]) (tern.core/open! path)))
          thread (open-thread! thread))))

(defcommand utkik-jjui "jjui on a varv thread's workspace, through tern.mod.varv (J)." []
  (let [th (thread-of (thread-here))]
    (if (and (= :varv (some-> (:source th) keyword)) (resolve 'tern.mod.varv/pane))
      (let [vcall (resolve 'tern.mod.varv/call!) pane (resolve 'tern.mod.varv/pane)]
        (async! #((pane 'workdir) (vcall {:command :thread :args {:id (:external-id th)}}))
                (fn [dir] (async! #(t/sh (System/getenv "HOME") "rex-jjui" (str dir))))))
      (t/message "J: only on a varv thread, with tern.mod.varv loaded"))))

;;; The composer.

(defn compose!
  "A box under the thread for TARGET, {:kind :answer :thread :card} or
  {:kind :note :thread}: C-n sends, C-c C-c keeps a draft, C-c C-k closes."
  [{:keys [kind thread card text] :as target}]
  (when-let [w (and (current? list-buf) (window-of thread-buf))] (tern.core/select-window! (:index w)))
  (swap! inbox assoc :composing target)
  (if-let [w (window-of compose-buf)] (tern.core/select-window! (:index w)) (tern.core/split-below! 6))
  (tern.core/scratch! compose-buf (or text ""))
  (tern.core/readonly! false)
  (tern.core/set-lang! "markdown")
  (glass! :cursor true)
  (tern.core/set-cursor! (tern.core/buf-len))
  (when-not (= :insert (tern.core/mode)) (t/keys! "A"))
  (t/message (if (= :answer kind)
               (str "Answer " thread " card " card ": C-n sends, C-c C-c keeps it, C-c C-k discards")
               (str "Note on " thread ": C-n sends, C-c C-c keeps it, C-c C-k discards"))))

(defn- composed-text []
  (if (window-of compose-buf) (str/trim (str (buf-text compose-buf))) ""))

(defn- close-composer! []
  (swap! inbox dissoc :composing)
  (when (= :insert (tern.core/mode)) (t/keys! "<Esc>"))
  (when-let [h (handle-of compose-buf)]
    (when-let [w (window-of compose-buf)] (tern.core/select-window! (:index w)) (t/ex! "close"))
    (tern.core/kill-buffer! h)))

(defcommand utkik-compose-send "Send what the composer holds (C-n)." []
  (let [{:keys [kind thread card]} (:composing @inbox)
        text (composed-text)]
    (cond (nil? kind) (t/message "nothing to send")
          (str/blank? text) (t/message "write something first")
          :else (do (close-composer!)
                    (async! #(if (= :answer kind)
                               (do (call! :answer! {:thread thread :card card :text text})
                                   (call! :send! {:thread thread :card card}))
                               (call! :note! {:thread thread :text text}))
                            (fn [_] (t/message (str "sent " thread)) (refresh!)))))))

(defcommand utkik-compose-keep "Keep the answer or note as a draft without sending (C-c C-c)." []
  (let [{:keys [kind thread card]} (:composing @inbox)
        text (composed-text)]
    (close-composer!)
    (if (or (nil? kind) (str/blank? text))
      (t/message "nothing kept")
      (act! :answer! (cond-> {:thread thread :text text} (= :answer kind) (assoc :card card)) (str "kept as " thread "'s draft")))))

(defcommand utkik-compose-discard "Close the composer without sending (C-c C-k)." []
  (close-composer!)
  (t/message "discarded"))

;;; Going to a thread, and starting on a view.

(defn goto!
  "The inbox, at thread ID (a canonical id or a handle) once it shows."
  [id]
  (when id
    (swap! inbox assoc :goto id :selected id)
    (t/run-command "utkik-inbox")))

(defn open-view!
  "View S: \"inbox\" or \"goto <id>\"."
  [s]
  (let [[verb a] (str/split (str/trim (str s)) #"\s+")]
    (case verb
      "inbox" (t/run-command "utkik-inbox")
      "goto" (goto! a)
      (t/error-message "utkik: no view" s))))

(defn start-from-env!
  "TERN_UTKIK, a view as open-view! takes it (inbox, goto <id>), in the
  desktop's colours."
  []
  (when-let [s (not-empty (System/getenv "TERN_UTKIK"))]
    (when-let [f (resolve 'tern.mod.varv/design-faces!)]
      (try (f) (catch Exception e (t/error-message "utkik: design tokens:" (ex-message e)))))
    (t/post! #(open-view! s))))

(defn frontend? [] (boolean (or (not-empty (System/getenv "TERN_UTKIK")) @listener)))

(defn views [] (when (frontend?) [{:id "inbox" :title "Utkik inbox"}]))

(def ^:private mode-order [:off :observe :auto])

(defcommand utkik-cycle-mode "Cycle inferred accept-mode: off -> observe -> auto (g m)." []
  (let [cur (or (get-in @inbox [:policy :accept-mode]) :observe)
        i (.indexOf ^java.util.List mode-order cur)
        nxt (get mode-order (mod (inc (max 0 i)) (count mode-order)))]
    (act! :set-accept-mode! {:mode nxt} (str "utkik accept-mode: " (name nxt)))))

(defcommand utkik-ingest "Ingest a new trigger through utkik's Z3 policy gate and Jev classifier (g i)." []
  (when-let [text (not-empty (str/trim (str (t/read-line* "Ingest trigger (#design / #small optional): "))))]
    (act! :ingest! {:source :tern :actor :owner :kind :explicit :text text}
          #(str "ingested: " (or (:ticket %) (some-> (:verdict %) name) "ok")))))

(defcommand utkik-stop-ticket "Permanently withdraw the selected ticket's mandate (X)." []
  (let [tid (thread-here)]
    (if (str/starts-with? (str tid) "ticket:")
      (act! :stop-ticket! {:ticket tid :reason "Stopped from Tern"} (str "stopped mandate " tid))
      (t/message "X: only applies to a ticket thread"))))

;;; Keys: the varv Inbox's, plus c (new thread), f (source filter), g m (mode), g i (ingest), X (stop mandate).

(def action-keys
  [["RET" "utkik-ret"] ["." "utkik-pick-recommended"] ["i" "utkik-answer"] ["s" "utkik-send"]
   ["A" "utkik-approve"] ["a" "utkik-accept"] ["d" "utkik-defer"] ["x" "utkik-cancel"] ["X" "utkik-stop-ticket"]
   ["D" "utkik-dismiss"] ["c" "utkik-new-thread"] ["f" "utkik-filter"] ["r" "utkik-read"] ["m" "utkik-read"]
   ["M" "utkik-read-all"] ["U" "utkik-unread"] ["u" "utkik-reopen"] ["J" "utkik-jjui"]
   ["n" "utkik-next-decision"] ["p" "utkik-previous-decision"] ["o" "utkik-other-pane"]
   ["g v" "utkik-inbox-toggle-view"] ["g r" "utkik-inbox-refresh"] ["g m" "utkik-cycle-mode"]
   ["g i" "utkik-ingest"] ["g ?" "utkik-help"] ["S-TAB" "utkik-fold-all"] ["q" "utkik-quit"]])

(def inbox-keys (conj action-keys ["TAB" "utkik-fold"]))

(def list-keys
  (into action-keys [["j" "utkik-threads-next"] ["k" "utkik-threads-previous"] ["<down>" "utkik-threads-next"]
                     ["<up>" "utkik-threads-previous"] ["TAB" "utkik-other-pane"]]))

(def compose-keys [["C-n" "utkik-compose-send"] ["C-c C-c" "utkik-compose-keep"] ["C-c C-k" "utkik-compose-discard"]])

(defcommand utkik-help "The utkik keys of this buffer (g?)." []
  (let [ks (if (current? list-buf) list-keys inbox-keys)]
    (t/show-text! help-buf (str/join "\n" (cons "utkik keys   q closes"
                                                (for [[k c] (concat ks [["1-9" "utkik-pick-N"]])]
                                                  (format "%-8s %-26s %s" k c (first (str/split-lines (:doc (get @t/commands c) ""))))))))
    (glass!)))

(defcommand utkik-quit "Close the inbox's views (q)." []
  (doseq [n [list-buf thread-buf outline-buf compose-buf]] (when-let [h (handle-of n)] (tern.core/kill-buffer! h)))
  (t/ex! "only"))

(defn bind-keys! []
  (doseq [b [thread-buf outline-buf] [k c] inbox-keys] (t/bind! [:buffer b] k c))
  (doseq [[k c] list-keys] (t/bind! [:buffer list-buf] k c))
  (doseq [n (range 1 10) b [thread-buf outline-buf list-buf]] (t/bind! [:buffer b] (str n) (str "utkik-pick-" n)))
  (doseq [[k c] compose-keys] (t/bind! [:buffer compose-buf] k c))
  (t/bind! [:normal] "SPC o u" "utkik-inbox" "Utkik inbox"))

;;; Panes: the thread list in a Kaj pane of its own under the thread's
;;; (tern.pair), which segel stacks with a gap, each pane its own glass.

(defn pane-rows
  "The rows the list's pane wants, the command line included; nil unless the
  split view shows."
  []
  (when (and (window-of list-buf) (window-of thread-buf))
    (inc (:list-rows @config))))

(defn sync-pane!
  "The list's pane as the view wants it: made, sized, or closed. Only in the
  Tern that shows utkik, when :panes is on; a varv Inbox's pane in the same
  Tern is left alone (pair/sync!)."
  []
  (when (and (:panes @config) (frontend?) (pair/available?))
    (pair/sync! :utkik (pane-rows))))

(defn panes!
  "Whether the thread list shows in a Kaj pane of its own: true by default
  under Kaj. In init.clj, (tern.mod.utkik/panes! false)."
  [on]
  (swap! config assoc :panes (boolean on))
  (when-not on (pair/sync! :utkik nil)))

(defn init! []
  (bind-keys!)
  ;; Closing the list's pane closes the view, as closing its window would.
  (t/add-hook! :pair-closed ::panes (fn [owner] (when (and (= :utkik owner) (frontend?)) (t/ex! "qa!"))))
  (t/every! ::panes 200 sync-pane!)
  (t/add-hook! :after-command ::follow follow-list!)
  (t/every! ::follow 150 follow-list!)
  (t/add-hook! :startup ::env start-from-env!)
  (t/add-hook! :quit ::listener unlisten!)
  (control/view-source! :utkik views open-view!))

(t/module! :utkik "Utkik's decision inbox: every source's threads and decision cards, from utkik serve." init!)
