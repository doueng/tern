;; A fake language server for Tern's LSP tests: JSON-RPC on stdio with
;; answers worked out from the text it was sent. Each line holding BAD gets
;; an error; definition is the line that starts with "fn <word>"; hover
;; and signature help name the word; references and rename cover every
;; occurrence; the code action turns BAD into GOOD; format trims trailing
;; spaces; completion offers alpha, alphabet and beta. FAKE_LSP_LOG, when
;; set, gets each method it receives, one a line. It takes changed ranges
;; (incremental sync), so a test can compare its text with the buffer's
;; (the custom request fake/text).
(require '[cheshire.core :as json] '[clojure.string :as str])

(def in (java.io.BufferedInputStream. System/in))
(def out System/out)
(def docs (atom {}))
(def log (System/getenv "FAKE_LSP_LOG"))

(defn read-msg []
  (loop [len nil line (StringBuilder.)]
    (let [b (.read in)]
      (cond (neg? b) nil
            (= b 10) (let [s (str/trim (str line))]
                       (if (str/blank? s)
                         (let [buf (byte-array len)]
                           (loop [off 0] (when (< off len) (recur (+ off (.read in buf off (- len off))))))
                           (json/parse-string (String. buf "UTF-8") true))
                         (recur (or (some-> (re-find #"(?i)content-length:\s*(\d+)" s) second parse-long) len) (StringBuilder.))))
            :else (recur len (.append line (char b)))))))

(defn send! [m]
  (let [body (.getBytes (json/generate-string (assoc m :jsonrpc "2.0")) "UTF-8")]
    (.write out (.getBytes (str "Content-Length: " (alength body) "\r\n\r\n") "UTF-8"))
    (.write out body)
    (.flush out)))

(defn lines [u] (str/split-lines (get @docs u "")))

(defn word-at [u {:keys [line character]}]
  (let [l (get (lines u) line "")
        w? #(re-matches #"\w" (str %))
        b (loop [i (min character (count l))] (if (and (pos? i) (w? (nth l (dec i)))) (recur (dec i)) i))
        e (loop [i (min character (count l))] (if (and (< i (count l)) (w? (nth l i))) (recur (inc i)) i))]
    (subs l b e)))

(defn rng [l b e] {:start {:line l :character b} :end {:line l :character e}})

(defn occurrences [u w]
  (for [[i l] (map-indexed vector (lines u))
        m (let [r (re-matcher (re-pattern (str "\\b" w "\\b")) l)] (take-while some? (repeatedly #(when (.find r) (.start r)))))]
    (rng i m (+ m (count w)))))

(defn offset
  "The index of an LSP position in s (UTF-16 columns are chars here)."
  [s {:keys [line character]}]
  (loop [i 0 l 0]
    (cond (= l line) (min (count s) (+ i character))
          :else (if-let [j (str/index-of s "\n" i)] (recur (inc j) (inc l)) (count s)))))

(defn apply-change [s {:keys [range text]}]
  (if range
    (str (subs s 0 (offset s (:start range))) text (subs s (offset s (:end range))))
    text))

(defn publish! [u]
  (send! {:method "textDocument/publishDiagnostics"
          :params {:uri u :diagnostics (vec (for [[i l] (map-indexed vector (lines u)) :let [c (str/index-of l "BAD")] :when c]
                                             {:range (rng i c (+ c 3)) :severity 1 :source "fake" :message (str "BAD on line " (inc i))}))}}))

(defn answer [{:keys [method params]}]
  (let [u (get-in params [:textDocument :uri])
        pos (:position params)]
    (case method
      "initialize" {:capabilities {:textDocumentSync 2 :hoverProvider true :definitionProvider true :referencesProvider true
                                   :renameProvider true :codeActionProvider true :documentFormattingProvider true
                                   :completionProvider {:triggerCharacters ["."]}
                                   :signatureHelpProvider {:triggerCharacters ["(" ","]}}}
      "shutdown" nil
      "fake/text" (get @docs u)
      "textDocument/hover" {:contents {:kind "markdown" :value (str "doc for " (word-at u pos))}}
      "textDocument/definition" (let [w (word-at u pos)
                                      i (first (keep-indexed (fn [i l] (when (str/starts-with? l (str "fn " w)) i)) (lines u)))]
                                  (when i [{:uri u :range (rng i 3 (+ 3 (count w)))}]))
      "textDocument/references" (vec (for [r (occurrences u (word-at u pos))] {:uri u :range r}))
      "textDocument/rename" {:changes {(keyword u) (vec (for [r (occurrences u (word-at u pos))] {:range r :newText (:newName params)}))}}
      "textDocument/codeAction" (let [l (get-in params [:range :start :line])
                                      c (str/index-of (get (lines u) l "") "BAD")]
                                  (if c [{:title "Make it GOOD" :edit {:changes {(keyword u) [{:range (rng l c (+ c 3)) :newText "GOOD"}]}}}] []))
      "textDocument/formatting" (vec (for [[i l] (map-indexed vector (lines u)) :let [t (str/trimr l)] :when (not= t l)]
                                       {:range (rng i (count t) (count l)) :newText ""}))
      "textDocument/completion" {:isIncomplete false :items [{:label "alpha" :detail "a letter"} {:label "alphabet"} {:label "beta"}]}
      "textDocument/signatureHelp" {:signatures [{:label (str "fn " (word-at u (update pos :character #(max 0 (- % 2)))) "(a: i32, b: i32)")}] :activeSignature 0}
      nil)))

(loop []
  (when-let [m (read-msg)]
    (when log (spit log (str (:method m) "\n") :append true))
    (case (:method m)
      "textDocument/didOpen" (do (swap! docs assoc (get-in m [:params :textDocument :uri]) (get-in m [:params :textDocument :text]))
                                 (publish! (get-in m [:params :textDocument :uri])))
      "textDocument/didChange" (let [u (get-in m [:params :textDocument :uri])]
                                  (doseq [c (get-in m [:params :contentChanges])] (swap! docs update u apply-change c))
                                  (publish! u))
      "exit" (System/exit 0)
      (when (:id m)
        (let [r (try (answer m) (catch Exception e (when log (spit log (str "error " (ex-message e) "\n") :append true)) nil))]
          (when log (spit log (str "=> " (pr-str r) "\n") :append true))
          (send! {:id (:id m) :result r}))))
    (recur)))
