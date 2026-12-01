(ns tern.mod.lsp
  "A small LSP client: one server per language and project root, JSON-RPC
  over the server's stdin and stdout. A fiber reads each server and posts
  what it reads to the main loop, which is the only writer of editor
  state. Full-text sync (the copy at this edge, design step 13)."
  (:require [clojure.string :as str]
            [cheshire.core :as json]
            [tern.api :as t :refer [defcommand]]))

(def server-cmds
  {:clojure [["clojure-lsp"]]
   :go [["gopls"]]
   :python [["ty" "server"] ["pylsp"] ["pyright-langserver" "--stdio"]]
   :js [["typescript-language-server" "--stdio"]]
   :sh [["bash-language-server" "start"]]
   :zig [["zls"]]
   :nix [["nil"]]
   :c [["clangd"]]
   :quint [["quint-language-server" "--stdio"]]
   :rust [["rust-analyzer"]]})

(def lang-ids {:clojure "clojure" :go "go" :python "python" :js "javascript" :sh "shellscript"
               :zig "zig" :nix "nix" :c "c" :quint "quint" :rust "rust"})

(defn- on-path? [exe]
  (some #(.canExecute (java.io.File. (str % "/" exe)))
        (str/split (or (System/getenv "PATH") "") #":")))

;; servers: {[lang root] {:proc :in :next-id :pending {id f} :ready :queue}}
(defonce servers (atom {}))
;; diagnostics by uri, kept for buffers not shown yet.
(defonce diags (atom {}))
(defonce synced (atom {}))

(defn uri [path] (str "file://" path))
(defn path-of [u] (when (and u (str/starts-with? u "file://")) (java.net.URLDecoder/decode (subs u 7) "UTF-8")))

(defn- write-msg!
  "Sends msg on a fiber of its own, after the one before it, so a server
  slow to read its stdin does not stall the main loop."
  [srv msg]
  (let [prev @(:last-write srv)]
    (reset! (:last-write srv)
            (future
              (when prev @prev)
              (let [body (.getBytes (json/generate-string (assoc msg :jsonrpc "2.0")) "UTF-8")
                    head (.getBytes (str "Content-Length: " (alength body) "\r\n\r\n") "UTF-8")
                    out (:in srv)]
                (try (.write out head)
                     (.write out body)
                     (.flush out)
                     (catch Throwable _ nil)))))))

(defn- read-msg
  "One message from the server's stdout, or nil at its end."
  [in]
  (loop [len nil line (StringBuilder.)]
    (let [b (.read in)]
      (cond
        (neg? b) nil
        (= b 10) (let [s (str/trim (str line))]
                   (if (str/blank? s)
                     (when len
                       (let [buf (byte-array len)]
                         (loop [off 0]
                           (when (< off len)
                             (let [n (.read in buf off (- len off))]
                               (when (pos? n) (recur (+ off n))))))
                         (json/parse-string (String. buf "UTF-8") true)))
                     (recur (if-let [[_ n] (re-find #"(?i)content-length:\s*(\d+)" s)] (parse-long n) len)
                            (StringBuilder.))))
        :else (recur len (.append line (char b)))))))

(declare handle-msg)

(defn- start! [lang root]
  (when-let [cmd (first (filter (comp on-path? first) (server-cmds lang)))]
    (let [p (apply (requiring-resolve 'babashka.process/process) {:dir root :err :discard} cmd)
          k [lang root]
          srv {:proc p :in (:in p) :out (:out p) :next-id (atom 0) :pending (atom {}) :ready (atom false)
               :queue (atom []) :caps (atom nil) :name (first cmd) :last-write (atom nil)}]
      (swap! servers assoc k srv)
      (future
        (loop []
          (when-let [m (try (read-msg (:out srv)) (catch Throwable _ nil))]
            (t/post! #(handle-msg k m))
            (recur)))
        (t/post! #(do (swap! servers dissoc k) (t/message (str (:name srv) " exited")))))
      srv)))

(defn request!
  "Sends method with params; on-result runs on the main loop with the
  result."
  [srv method params on-result]
  (let [id (swap! (:next-id srv) inc)]
    (swap! (:pending srv) assoc id on-result)
    (write-msg! srv {:id id :method method :params params})))

(defn- here [] [(t/buffer-path) (tern.core/cursor) (tern.core/edits) (tern.core/mode) (tern.core/state)])

(defn ask!
  "request! for a command at the cursor: the answer is dropped when the
  cursor, the text, the mode or a pending key (an s jump's prompt) changed
  while it was on its way, so a late picker, edit or message never lands
  on what the person went on to do."
  [srv method params on-result]
  (let [at (here)]
    (request! srv method params (fn [r] (when (= at (here)) (on-result r))))))

(defn notify! [srv method params]
  (write-msg! srv {:method method :params params}))

(defn- when-ready! [srv f]
  (if @(:ready srv) (f) (swap! (:queue srv) conj f)))

(defn- initialize! [srv root]
  (request! srv "initialize"
            {:processId nil :rootUri (uri root) :rootPath root
             :workspaceFolders [{:uri (uri root) :name (.getName (java.io.File. root))}]
             :capabilities {:textDocument {:synchronization {:didSave true}
                                           :publishDiagnostics {:relatedInformation false}
                                           :hover {:contentFormat ["plaintext" "markdown"]}
                                           :completion {:completionItem {:snippetSupport false}}
                                           :signatureHelp {:signatureInformation {:documentationFormat ["plaintext"]}}
                                           :definition {} :references {} :rename {} :codeAction {}}
                            :workspace {:applyEdit true :workspaceEdit {:documentChanges true}}}}
            (fn [res]
              (reset! (:caps srv) (:capabilities res))
              (notify! srv "initialized" {})
              (reset! (:ready srv) true)
              (doseq [f @(:queue srv)] (f))
              (reset! (:queue srv) []))))

(defn server-for
  "The running server for the current buffer, started when needed."
  []
  (let [b (t/buffer)
        lang (:lang b)]
    (when (and (:path b) (server-cmds lang))
      (let [root (t/project-root)
            k [lang root]]
        (or (get @servers k)
            (when-let [srv (start! lang root)]
              (initialize! srv root)
              srv))))))

;; Diagnostics.

(defn- diag-vec
  "A diagnostic as set-diags! takes it; columns are UTF-16 units, made
  bytes when its buffer is the current one."
  [d current?]
  (let [{:keys [start end]} (:range d)
        col (fn [{:keys [line character]}] (if current? (tern.core/byte-col line character) character))]
    [(:line start) (col start) (:line end) (col end) (or (:severity d) 1) (str/replace (or (:message d) "") #"\n" " ")]))

(defn apply-diags!
  "Sets the current buffer's diagnostics from what its server sent."
  []
  (let [b (t/buffer)]
    (when-let [p (:path b)]
      (when-let [ds (get @diags (uri p))]
        (tern.core/set-diags! (:handle b) (mapv #(diag-vec % true) ds))))))

(defn handle-msg [k m]
  (let [srv (get @servers k)]
    (cond
      (and (:id m) (or (contains? m :result) (contains? m :error)) (not (:method m)))
      (let [f (get @(:pending srv) (:id m))]
        (swap! (:pending srv) dissoc (:id m))
        (if (:error m)
          (t/error-message (str (:name srv) ": " (get-in m [:error :message])))
          (when f (f (:result m)))))

      (= "textDocument/publishDiagnostics" (:method m))
      (let [{u :uri ds :diagnostics} (:params m)]
        (swap! diags assoc u ds)
        (when (= u (some-> (t/buffer-path) uri)) (apply-diags!)))

      (= "window/showMessage" (:method m)) (t/message (get-in m [:params :message]))

      ;; A request from the server: answer so it does not wait.
      (and (:id m) (:method m))
      (write-msg! srv {:id (:id m) :result (when (= "workspace/configuration" (:method m))
                                             (vec (repeat (count (get-in m [:params :items])) nil)))})
      :else nil)))

;; Sync.

(defn- doc-id [] {:uri (uri (t/buffer-path))})

(defn- pos-params []
  (let [[l c] (tern.core/line-col)]
    {:textDocument (doc-id) :position {:line l :character (tern.core/utf16-col l c)}}))

(defn- incremental?
  "Whether srv takes changed ranges (TextDocumentSyncKind 2)."
  [srv]
  (let [s (:textDocumentSync @(:caps srv))]
    (= 2 (if (map? s) (:change s) s))))

(defn- change
  "What changed since the last sync: the lines replaced, as an LSP range
  over the text the server has (its lines), or the whole text. Only the
  changed lines are copied out of the buffer and encoded."
  [srv lines]
  (let [ch (tern.core/take-change!)]
    (when ch
      (let [[from to n] ch]
        (if (and lines (incremental? srv) (< to n))
          {:range {:start {:line from :character 0} :end {:line (- lines (- n to)) :character 0}}
           :text (tern.core/text (tern.core/pos from 0) (tern.core/pos to 0))}
          {:text (tern.core/text 0 (tern.core/buf-len))})))))

(defn sync!
  "Opens or updates the current buffer at its server."
  []
  (when-let [srv (server-for)]
    (let [p (t/buffer-path)
          u (uri p)
          e (tern.core/edits)
          [last-srv last-e ver lines] (get @synced u)]
      (cond
        (not= last-srv (:name srv))
        (let [_ (tern.core/take-change!)
              text (tern.core/text 0 (tern.core/buf-len))
              lang-id (lang-ids (t/lang))]
          (swap! synced assoc u [(:name srv) e 1 (tern.core/line-count)])
          (when-ready! srv #(notify! srv "textDocument/didOpen" {:textDocument {:uri u :languageId lang-id :version 1 :text text}})))

        (not= last-e e)
        (let [c (change srv lines)
              ver (inc ver)]
          (swap! synced assoc u [(:name srv) e (if c ver (dec ver)) (tern.core/line-count)])
          (when c
            (when-ready! srv #(notify! srv "textDocument/didChange" {:textDocument {:uri u :version ver} :contentChanges [c]}))))))))

;; Commands.

(defn- with-server [f]
  (if-let [srv (server-for)]
    (do (sync!) (when-ready! srv #(f srv)))
    (t/message "no language server for" (name (or (t/lang) :text)))))

(defn- goto-location! [loc]
  (let [loc (if (sequential? loc) (first loc) loc)
        u (or (:uri loc) (:targetUri loc))
        r (or (:range loc) (:targetSelectionRange loc))]
    (if-let [p (path-of u)]
      (do (when (not= p (t/buffer-path)) (tern.core/open! p))
          (let [{:keys [line character]} (:start r)]
            (tern.core/set-cursor! (tern.core/pos line (tern.core/byte-col line character)))))
      (t/message "not found"))))

(defcommand lsp-definition "Go to the definition at the cursor (gd)." []
  (with-server (fn [srv] (ask! srv "textDocument/definition" (pos-params)
                                   (fn [r] (if (or (nil? r) (and (sequential? r) (empty? r))) (t/message "no definition") (goto-location! r)))))))

(defcommand lsp-declaration "Go to the declaration at the cursor (gD)." []
  (with-server (fn [srv] (ask! srv "textDocument/declaration" (pos-params)
                                   (fn [r] (if (seq r) (goto-location! r) (t/message "no declaration")))))))

(defcommand lsp-references "Pick one of the references to the symbol at the cursor." []
  (with-server (fn [srv] (ask! srv "textDocument/references" (assoc (pos-params) :context {:includeDeclaration true})
                                   (fn [r] (when-let [loc (t/select "References: " r
                                                                    :display (fn [l] (str (path-of (:uri l)) ":" (inc (get-in l [:range :start :line])))))]
                                             (goto-location! loc)))))))

(defn- apply-text-edits!
  "Applies LSP TextEdits to the current buffer, last first."
  [edits]
  (doseq [{:keys [range newText]} (sort-by (fn [e] [(- (get-in e [:range :start :line])) (- (get-in e [:range :start :character]))]) edits)]
    (let [{s :start e :end} range
          from (tern.core/pos (:line s) (tern.core/byte-col (:line s) (:character s)))
          to (tern.core/pos (:line e) (tern.core/byte-col (:line e) (:character e)))]
      (tern.core/delete! from (- to from))
      (tern.core/insert! from newText)))
  (tern.core/commit!))

(defn apply-workspace-edit! [we]
  (let [changes (concat (for [[u es] (:changes we)] [(if (keyword? u) (subs (str u) 1) u) es])
                        (for [dc (:documentChanges we) :when (:textDocument dc)] [(get-in dc [:textDocument :uri]) (:edits dc)]))
        here (t/buffer-path)]
    (doseq [[u es] changes]
      (when-let [p (path-of u)]
        (when (not= p (t/buffer-path)) (tern.core/open! p))
        (apply-text-edits! es)))
    (when (and here (not= here (t/buffer-path))) (tern.core/open! here))
    (t/message (str "changed " (count changes) " files"))))

(defcommand lsp-rename "Rename the symbol at the cursor everywhere." []
  (with-server (fn [srv]
                 (tern.core/feed-keys "\"zyiw")
                 (when-let [n (t/read-line* "Rename to: " (tern.core/register "z"))]
                   (ask! srv "textDocument/rename" (assoc (pos-params) :newName n) apply-workspace-edit!)))))

(defn- hover-text [c]
  (cond (string? c) c
        (map? c) (str (:value c))
        (sequential? c) (str/join "\n" (map hover-text c))
        :else ""))

(defn- hover! [show]
  (with-server (fn [srv] (ask! srv "textDocument/hover" (pos-params)
                                   (fn [r] (let [s (str/trim (hover-text (:contents r)))]
                                             (if (str/blank? s) (t/message "no documentation") (show s))))))))

(defcommand lsp-hover "Show the documentation of the symbol at the cursor (K)." []
  (hover! (fn [s]
            (let [ls (str/split-lines s)]
              (t/tip! (if (or (> (count ls) 10) (some #(> (count %) 58) ls))
                        (str/join "\n" (concat (take 9 ls) ["(SPC c k: all of it)"]))
                        s))))))

(defcommand lsp-hover-buffer "Show the documentation of the symbol at the cursor in *hover*." []
  (hover! #(t/show-text! "*hover*" %)))

;; Signature help, in the echo area as Doom's eldoc shows it: asked for
;; when a trigger character is typed in Insert mode, and shown even when
;; typing went on (only a message, it cannot take keys).

(defn- signature-text [{:keys [signatures activeSignature]}]
  (when (seq signatures)
    (:label (nth signatures (min (or activeSignature 0) (dec (count signatures)))))))

(defcommand lsp-signature-help "Show the signature of the call around the cursor." []
  (with-server (fn [srv] (request! srv "textDocument/signatureHelp" (pos-params)
                                   (fn [r] (when-let [s (signature-text r)] (t/message s)))))))

(defn- trigger-chars [srv]
  (set (or (get-in @(:caps srv) [:signatureHelpProvider :triggerCharacters]) ["(" ","])))

(defn on-insert-char
  "After a typed character: signature help when it is a trigger."
  [k]
  (when-let [srv (and (server-cmds (t/lang)) (get @servers [(t/lang) (t/project-root)]))]
    (when (and @(:caps srv) (get-in @(:caps srv) [:signatureHelpProvider])
               (< k 0x110000) (contains? (trigger-chars srv) (String. (Character/toChars k))))
      (t/run-command "lsp-signature-help"))))

(defcommand lsp-code-action "Pick a code action for the cursor's line." []
  (with-server (fn [srv]
                 (let [[l c] (tern.core/line-col)
                       ds (filterv #(<= (get-in % [:range :start :line]) l (get-in % [:range :end :line]))
                                   (get @diags (uri (t/buffer-path))))]
                   (ask! srv "textDocument/codeAction"
                             {:textDocument (doc-id) :range {:start {:line l :character 0} :end {:line l :character (tern.core/utf16-col l c)}}
                              :context {:diagnostics ds}}
                             (fn [r] (when-let [a (t/select "Code action: " r :display :title)]
                                       (when-let [e (:edit a)] (apply-workspace-edit! e))
                                       (when-let [c (:command a)]
                                         (request! srv "workspace/executeCommand" (if (map? c) (select-keys c [:command :arguments]) a) (fn [_] nil))))))))))

(defcommand lsp-format "Format this buffer with its language server." []
  (with-server (fn [srv] (ask! srv "textDocument/formatting" {:textDocument (doc-id) :options {:tabSize 2 :insertSpaces true}}
                                   (fn [r] (when (seq r) (apply-text-edits! r)))))))

(defn- word-re [] (if (#{:clojure :scheme :elisp} (t/lang)) #"[\w\-\.\*\?!<>=/:+]" #"\w"))

(def ^:private complete-keys
  (delay {:next #{(tern.core/parse-key "C-n") (tern.core/parse-key "<down>")}
          :prev #{(tern.core/parse-key "C-p") (tern.core/parse-key "<up>")}
          :take #{(tern.core/parse-key "TAB") (tern.core/parse-key "RET")}
          :del (tern.core/parse-key "DEL")}))

(defn- complete-item! [it l start c]
  (let [txt (or (get-in it [:textEdit :newText]) (:insertText it) (:label it))]
    (tern.core/delete! (tern.core/pos l start) (- c start))
    (tern.core/insert! (tern.core/pos l start) txt)
    (tern.core/set-cursor! (+ (tern.core/pos l start) (count (.getBytes txt "UTF-8"))))))

(defn completing!
  "Doom's company popup at the cursor: the items whose label holds what was
  typed after start. Letters typed go into the buffer and narrow the list;
  C-n and C-p choose, TAB or RET takes one; any other key closes it and goes
  on to the editor, as does a list narrowed to nothing."
  [items l start]
  (let [{nxt :next prv :prev take :take del :del} @complete-keys
        handle-key (requiring-resolve 'tern.main/handle-key)
        detail (fn [i] (let [d (or (:detail i) "")] (subs d 0 (min 30 (count d)))))
        close! #(tern.core/popup! nil [] nil false)]
    (loop [sel 0]
      (let [[cl c] (tern.core/line-col)
            q (when (and (= cl l) (>= c start)) (str/lower-case (subs (tern.core/line-text l) start c)))
            shown (when q (filterv #(str/includes? (str/lower-case (:label %)) q) items))]
        (if (empty? shown)
          (close!)
          (let [sel (max 0 (min sel (dec (count shown))))]
            (tern.core/popup! "" (mapv #(str (:label %) "  " (detail %)) shown) sel true)
            (tern.core/redraw)
            (let [k (tern.core/read-key -1)]
              (cond
                (nil? k) (recur sel)
                (nxt k) (recur (inc sel))
                (prv k) (recur (dec sel))
                (take k) (do (close!) (complete-item! (nth shown sel) l start c))
                (or (= k del) (and (< k 0x110000) (re-matches (word-re) (String. (Character/toChars k)))))
                (do (handle-key k) (recur sel))
                :else (do (close!) (handle-key k))))))))))

(defcommand lsp-complete "Complete the symbol before the cursor." []
  (with-server (fn [srv] (ask! srv "textDocument/completion" (pos-params)
                                   (fn [r] (let [items (vec (take 500 (if (map? r) (:items r) r)))
                                                 [l c] (tern.core/line-col)
                                                 line (tern.core/line-text l)
                                                 start (or (some-> (first items) (get-in [:textEdit :range :start :character]) (->> (tern.core/byte-col l)))
                                                           (loop [i c] (if (and (pos? i) (re-matches (word-re) (subs line (dec i) i))) (recur (dec i)) i)))]
                                             (completing! items l start)))))))

(defn- diag-line [d] (str (inc (get-in d [:range :start :line])) ": " (:message d)))

(defcommand lsp-diagnostics-all "Pick one of every open project's diagnostics." []
  (let [ds (for [[u xs] (sort-by key @diags) d xs] (assoc d :uri u))]
    (if (empty? ds)
      (t/message "no diagnostics")
      (when-let [d (t/select "Diagnostics: " ds :display (fn [d] (str (path-of (:uri d)) ":" (diag-line d))))]
        (goto-location! d)))))

;; The message of the diagnostic under the cursor, echoed once the cursor
;; rests on it in Normal mode (flycheck's display at point); while typing,
;; the echo area is signature help's.
(defonce echoed (atom nil))

(defn echo-diag! []
  (let [[l _] (tern.core/line-col)
        d (first (filter #(<= (get-in % [:range :start :line]) l (get-in % [:range :end :line]))
                         (get @diags (some-> (t/buffer-path) uri))))
        here [(t/buffer-path) l (:message d)]]
    (when (not= here @echoed)
      (reset! echoed here)
      (when d
        (t/message (str (case (:severity d) 1 "error: " 2 "warning: " "") (str/replace (:message d) #"\n" " ")))))))

(defcommand lsp-diagnostics "Pick one of this buffer's diagnostics." []
  (let [ds (get @diags (some-> (t/buffer-path) uri))]
    (if (empty? ds)
      (t/message "no diagnostics")
      (when-let [d (t/select "Diagnostics: " ds :display diag-line)]
        (let [{:keys [line character]} (get-in d [:range :start])]
          (tern.core/set-cursor! (tern.core/pos line (tern.core/byte-col line character))))))))

(defcommand lsp-restart "Stop this buffer's language server; the next use starts it again." []
  (let [k [(t/lang) (t/project-root)]]
    (when-let [srv (get @servers k)]
      ((requiring-resolve 'babashka.process/destroy) (:proc srv))
      (swap! servers dissoc k)
      (reset! synced {})
      (t/message "stopped" (:name srv)))))

(defn init! []
  (doseq [[ks cmd] [["SPC c d" "lsp-definition"] ["SPC c D" "lsp-references"] ["SPC c r" "lsp-rename"]
                    ["SPC c a" "lsp-code-action"] ["SPC c f" "lsp-format"]
                    ["SPC c x" "lsp-diagnostics"] ["SPC c X" "lsp-diagnostics-all"] ["SPC c R" "lsp-restart"]
                    ["SPC c k" "lsp-hover-buffer"] ["K" "lsp-hover"]]]
    (t/bind! [:normal] ks cmd))
  (t/bind! [:insert] "C-SPC" "lsp-complete")
  (t/add-hook! :insert-char ::signature on-insert-char)
  (t/every! ::sync 400 #(when (and (t/buffer-path) (server-cmds (t/lang)))
                           (sync!)
                           (when (= :normal (tern.core/mode)) (echo-diag!))))
  (t/add-hook! :buffer-visited ::diags (fn [_] (apply-diags!) (when (server-cmds (t/lang)) (sync!)))))

(t/module! :lsp "Language servers: diagnostics, definition, references, rename, hover, code actions, format, completion." init!)
