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
   :quint [["quint-language-server" "--stdio"]]})

(def lang-ids {:clojure "clojure" :go "go" :python "python" :js "javascript" :sh "shellscript"
               :zig "zig" :nix "nix" :c "c" :quint "quint"})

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

(defn- write-msg! [srv msg]
  (let [body (.getBytes (json/generate-string (assoc msg :jsonrpc "2.0")) "UTF-8")
        head (.getBytes (str "Content-Length: " (alength body) "\r\n\r\n") "UTF-8")
        out (:in srv)]
    (.write out head)
    (.write out body)
    (.flush out)))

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
               :queue (atom []) :caps (atom nil) :name (first cmd)}]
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

(defn sync!
  "Opens or updates the current buffer at its server."
  []
  (when-let [srv (server-for)]
    (let [p (t/buffer-path)
          u (uri p)
          e (tern.core/edits)
          [last-srv last-e ver] (get @synced u)]
      (when (or (not= last-srv (:name srv)) (not= last-e e))
        (let [text (tern.core/text 0 (tern.core/buf-len))
              ver (inc (or ver 0))]
          (swap! synced assoc u [(:name srv) e ver])
          (when-ready! srv
                       #(if (= last-srv (:name srv))
                          (notify! srv "textDocument/didChange" {:textDocument {:uri u :version ver}
                                                                 :contentChanges [{:text text}]})
                          (notify! srv "textDocument/didOpen" {:textDocument {:uri u :languageId (lang-ids (t/lang)) :version ver :text text}}))))))))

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
  (with-server (fn [srv] (request! srv "textDocument/definition" (pos-params)
                                   (fn [r] (if (or (nil? r) (and (sequential? r) (empty? r))) (t/message "no definition") (goto-location! r)))))))

(defcommand lsp-declaration "Go to the declaration at the cursor (gD)." []
  (with-server (fn [srv] (request! srv "textDocument/declaration" (pos-params)
                                   (fn [r] (if (seq r) (goto-location! r) (t/message "no declaration")))))))

(defcommand lsp-references "Pick one of the references to the symbol at the cursor." []
  (with-server (fn [srv] (request! srv "textDocument/references" (assoc (pos-params) :context {:includeDeclaration true})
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
  (let [changes (concat (for [[u es] (:changes we)] [(name u) es])
                        (for [dc (:documentChanges we) :when (:textDocument dc)] [(get-in dc [:textDocument :uri]) (:edits dc)]))
        here (t/buffer-path)]
    (doseq [[u es] changes]
      (when-let [p (path-of (if (keyword? u) (subs (str u) 1) u))]
        (when (not= p (t/buffer-path)) (tern.core/open! p))
        (apply-text-edits! es)))
    (when (and here (not= here (t/buffer-path))) (tern.core/open! here))
    (t/message (str "changed " (count changes) " files"))))

(defcommand lsp-rename "Rename the symbol at the cursor everywhere." []
  (with-server (fn [srv]
                 (tern.core/feed-keys "\"zyiw")
                 (when-let [n (t/read-line* "Rename to: " (tern.core/register "z"))]
                   (request! srv "textDocument/rename" (assoc (pos-params) :newName n) apply-workspace-edit!)))))

(defn- hover-text [c]
  (cond (string? c) c
        (map? c) (str (:value c))
        (sequential? c) (str/join "\n" (map hover-text c))
        :else ""))

(defcommand lsp-hover "Show the documentation of the symbol at the cursor (K)." []
  (with-server (fn [srv] (request! srv "textDocument/hover" (pos-params)
                                   (fn [r] (let [s (str/trim (hover-text (:contents r)))]
                                             (if (str/blank? s) (t/message "no documentation")
                                                 (t/show-text! "*hover*" s))))))))

(defcommand lsp-code-action "Pick a code action for the cursor's line." []
  (with-server (fn [srv]
                 (let [[l c] (tern.core/line-col)
                       ds (filterv #(<= (get-in % [:range :start :line]) l (get-in % [:range :end :line]))
                                   (get @diags (uri (t/buffer-path))))]
                   (request! srv "textDocument/codeAction"
                             {:textDocument (doc-id) :range {:start {:line l :character 0} :end {:line l :character (tern.core/utf16-col l c)}}
                              :context {:diagnostics ds}}
                             (fn [r] (when-let [a (t/select "Code action: " r :display :title)]
                                       (when-let [e (:edit a)] (apply-workspace-edit! e))
                                       (when-let [c (:command a)]
                                         (request! srv "workspace/executeCommand" (if (map? c) (select-keys c [:command :arguments]) a) (fn [_] nil))))))))))

(defcommand lsp-format "Format this buffer with its language server." []
  (with-server (fn [srv] (request! srv "textDocument/formatting" {:textDocument (doc-id) :options {:tabSize 2 :insertSpaces true}}
                                   (fn [r] (when (seq r) (apply-text-edits! r)))))))

(defcommand lsp-complete "Complete the symbol before the cursor." []
  (with-server (fn [srv] (request! srv "textDocument/completion" (pos-params)
                                   (fn [r] (let [items (if (map? r) (:items r) r)]
                                             (when-let [it (t/select "Complete: " (take 500 items) :display (fn [i] (str (:label i) "  " (or (:detail i) ""))))]
                                               (let [txt (or (get-in it [:textEdit :newText]) (:insertText it) (:label it))
                                                     [l c] (tern.core/line-col)
                                                     line (tern.core/line-text l)
                                                     start (loop [i c] (if (and (pos? i) (re-matches #"[\w\-\.\*\?!<>=/:+]" (subs line (dec i) i))) (recur (dec i)) i))]
                                                 (tern.core/delete! (tern.core/pos l start) (- c start))
                                                 (tern.core/insert! (tern.core/pos l start) txt)
                                                 (tern.core/set-cursor! (+ (tern.core/pos l start) (count (.getBytes txt "UTF-8"))))))))))))

(defcommand lsp-diagnostics "Pick one of this buffer's diagnostics." []
  (let [ds (get @diags (some-> (t/buffer-path) uri))]
    (if (empty? ds)
      (t/message "no diagnostics")
      (when-let [d (t/select "Diagnostics: " ds :display (fn [d] (str (inc (get-in d [:range :start :line])) ": " (:message d))))]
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
                    ["SPC c a" "lsp-code-action"] ["SPC c f" "lsp-format"] ["SPC c k" "lsp-hover"]
                    ["SPC c x" "lsp-diagnostics"] ["SPC c R" "lsp-restart"] ["K" "lsp-hover"]]]
    (t/bind! [:normal] ks cmd))
  (t/bind! [:insert] "C-SPC" "lsp-complete")
  (t/every! ::sync 400 #(when (and (t/buffer-path) (server-cmds (t/lang))) (sync!)))
  (t/add-hook! :buffer-visited ::diags (fn [_] (apply-diags!) (when (server-cmds (t/lang)) (sync!)))))

(t/module! :lsp "Language servers: diagnostics, definition, references, rename, hover, code actions, format, completion." init!)
