;; Tern's LSP client through the keymaps, against test/lsp/fake_server.clj
;; standing in for rust-analyzer (test/lsp/bin first on PATH): diagnostics
;; inline and listed, gd, K, gr, rename, code action, format, completion
;; at the cursor and signature help.
;;   PATH=test/lsp/bin:$PATH TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/lsp.clj")'
(require '[tern.api :as t] '[tern.main] '[tern.default] '[tern.mod.lsp :as lsp] '[clojure.string :as str])
(tern.default/init!)
(lsp/init!)
(def fails (atom []))
(defn check [what want got]
  (when-not (= want got) (swap! fails conj [what :want want :got got])))
(defn keys! [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))
(defn pump
  "Runs the main loop's posted work and timers until (done?) or ms pass."
  [ms done?]
  (let [end (+ (System/currentTimeMillis) ms)]
    (loop []
      (when-let [r (tern.core/take-request)] (tern.main/handle-request r))
      (#'tern.main/run-posted!)
      (#'tern.main/run-timers!)
      (when (and (not (done?)) (< (System/currentTimeMillis) end))
        (Thread/sleep 20)
        (recur)))))
(def messages (atom []))
(def popups (atom []))
(def picks (atom []))
(def real-popup tern.core/popup!)

(def dir "/tmp/tern-lsp-test")
(def file (str dir "/main.rs"))
(def src (str "fn add(a: i32, b: i32) -> i32 { a + b }   \n"
              "fn main() {\n"
              "    let x = add(1, 2); // BAD\n"
              "}\n"))
(.mkdirs (java.io.File. (str dir "/.git")))
(spit file src)
(defn text [] (tern.core/text 0 (tern.core/buf-len)))
(defn line-of [] (first (tern.core/line-col)))
(defn goto! [l c] (tern.core/set-cursor! (tern.core/pos l c)))

(def errors (atom []))
(with-redefs [tern.core/message (fn [s] (swap! messages conj s))
              tern.core/error-message (fn [s] (swap! errors conj s))
              tern.core/popup! (fn [title lines sel at] (swap! popups conj [title lines at]) (real-popup title lines sel at))
              t/select (fn [prompt cands & {:keys [display at-cursor initial]}]
                         (swap! picks conj {:prompt prompt :shown (mapv (or display str) cands) :at-cursor at-cursor :initial initial})
                         (first cands))]
  (tern.core/open! file)
  (check "Rust buffer" :rust (t/lang))
  (pump 10000 #(seq (get @lsp/diags (lsp/uri file))))
  (check "the fake server started" [[:rust dir]] (vec (keys @lsp/servers)))
  (check "one diagnostic, on line 3" [2] (mapv #(get-in % [:range :start :line]) (get @lsp/diags (lsp/uri file))))
  (goto! 2 0)
  (check "inline: the diagnostic is on the cursor's line" 1 (count (tern.core/diags-here)))
  (reset! messages [])
  (pump 1000 #(seq @messages))
  (check "resting on it echoes its message" ["error: BAD on line 3"] @messages)
  (reset! lsp/echoed nil)
  (keys! "A")
  (reset! messages [])
  (pump 1000 #(seq @messages))
  (check "not while typing: the echo area is signature help's" [] @messages)
  (keys! "ESC")
  (goto! 2 0)

  (goto! 2 13)
  (keys! "g d")
  (pump 3000 #(zero? (line-of)))
  (check "gd goes to the definition" [0 3] (tern.core/line-col))

  (reset! popups [])
  (keys! "K")
  (pump 3000 #(deref t/tip))
  (check "K shows the doc at the cursor" ["" ["doc for add"] true] (last @popups))
  (check "the tip is up" true @t/tip)
  (keys! "l")
  (check "the next key takes it down" [false nil] [@t/tip (first (last @popups))])

  (keys! "K l")
  (pump 1000 #(deref t/tip))
  (check "a reply after the cursor moved is dropped" false @t/tip)

  (reset! picks [])
  (goto! 0 3)
  (keys! "g r")
  (pump 3000 #(seq @picks))
  (check "gr lists both references" ["/tmp/tern-lsp-test/main.rs:1" "/tmp/tern-lsp-test/main.rs:3"] (:shown (first @picks)))

  (with-redefs [t/read-line* (fn [& _] "sum")]
    (goto! 0 3)
    (keys! "SPC c r")
    (pump 3000 #(str/includes? (text) "sum(1")))
  (check "SPC c r renames every occurrence" 2 (count (re-seq #"sum" (text))))

  (goto! 2 0)
  (keys! "SPC c a")
  (pump 3000 #(str/includes? (text) "GOOD"))
  (check "SPC c a applies the code action" true (str/includes? (text) "// GOOD"))
  (pump 3000 #(empty? (get @lsp/diags (lsp/uri file))))
  (check "the fix clears the diagnostic" [] (vec (get @lsp/diags (lsp/uri file))))

  (keys! "SPC c f")
  (pump 3000 #(not (str/includes? (text) "}   ")))
  (check "SPC c f trims the trailing spaces" "fn sum(a: i32, b: i32) -> i32 { a + b }" (tern.core/line-text 0))

  ;; Completion reads its keys itself, as Doom's company popup does.
  (goto! 1 0)
  (keys! "o a l")
  (reset! popups [])
  (with-redefs [tern.core/read-key (let [ks (atom (t/parse-keys "p h C-n TAB"))]
                                     (fn [_] (let [k (first @ks)] (swap! ks rest) k)))]
    (keys! "C-SPC")
    (pump 3000 #(str/includes? (tern.core/line-text 2) "alphabet")))
  (check "C-SPC: the popup at the cursor holds what matches al" ["alpha  a letter" "alphabet  "] (second (first (filter #(nth % 2) @popups))))
  (check "letters typed go into the buffer and narrow it; C-n, TAB take the second" "alphabet" (str/trim (tern.core/line-text 2)))
  (check "the popup is gone" [nil [] false] (last @popups))
  (with-redefs [tern.core/read-key (let [ks (atom (t/parse-keys "x"))]
                                     (fn [_] (let [k (first @ks)] (swap! ks rest) k)))]
    (reset! popups [])
    (keys! "SPC a C-SPC")
    (pump 3000 #(str/includes? (tern.core/line-text 2) "ax")))
  (check "typing past every match closes it" ["alphabet ax" [nil [] false]] [(str/trim (tern.core/line-text 2)) (last @popups)])
  (with-redefs [tern.core/read-key (let [ks (atom (t/parse-keys "ESC"))]
                                     (fn [_] (let [k (first @ks)] (swap! ks rest) k)))]
    (keys! "SPC b C-SPC")
    (pump 3000 #(= :normal (tern.core/mode))))
  (check "any other key closes it and goes on: ESC leaves Insert mode" ["alphabet ax b" :normal] [(str/trim (tern.core/line-text 2)) (tern.core/mode)])
  (keys! "A")

  (reset! messages [])
  (keys! "ESC o s u m (")
  (pump 3000 #(seq @messages))
  (check "( shows the signature" ["fn sum(a: i32, b: i32)"] @messages)
  (keys! "ESC")

  ;; Incremental sync: after random edits (including multi-byte UTF-8 and 4-byte
  ;; emoji / UTF-16 surrogate pairs on valid char boundaries), undos and redos,
  ;; synced in between, the server's text is the buffer's.
  (let [srv (get @lsp/servers [:rust dir])
        seed (or (some-> (System/getenv "PROP_SEED") parse-long)
                 (some-> (System/getenv "TERN_TEST_SEED") parse-long)
                 7)
        rnd (java.util.Random. (long seed))
        snippets ["x" "\n" "ab\ncd" "\n\n" "" "é" "日本語" "😀\n" "a😀b"]
        utf8-boundaries (fn [^String s]
                          ;; Byte offsets of every UTF-8 codepoint boundary in s, including end.
                          (let [bs (.getBytes s "UTF-8")
                                n (alength bs)]
                            (loop [i 0 acc []]
                              (if (>= i n)
                                (conj acc n)
                                (let [b (bit-and (aget bs i) 0xff)
                                      step (cond (< b 0x80) 1
                                                 (< b 0xe0) 2
                                                 (< b 0xf0) 3
                                                 :else 4)]
                                  (recur (+ i step) (conj acc i)))))))
        server-text (fn [] (let [r (atom ::none)]
                             (lsp/request! srv "fake/text" {:textDocument {:uri (lsp/uri file)}} #(reset! r %))
                             (pump 3000 #(not= ::none @r))
                             @r))
        sends (atom 0)]
    (check "the server takes ranges" true (#'lsp/incremental? srv))
    (dotimes [_ 200]
      (let [bounds (utf8-boundaries (text))
            nb (count bounds)
            bi (.nextInt rnd nb)
            at (nth bounds bi)]
        (case (.nextInt rnd 5)
          0 (tern.core/insert! at (nth snippets (.nextInt rnd (count snippets))))
          1 (when (> nb 1)
              (let [i0 (.nextInt rnd (dec nb))
                    i1 (min (dec nb) (+ i0 1 (.nextInt rnd 3)))
                    b0 (nth bounds i0)
                    b1 (nth bounds i1)]
                (tern.core/delete! b0 (- b1 b0))))
          2 (tern.core/insert! (tern.core/buf-len) (nth ["tail\n" "🚀\n"] (.nextInt rnd 2)))
          3 (keys! "u")
          4 (keys! "C-r"))
        (tern.core/commit!)
        (when (zero? (.nextInt rnd 3)) (lsp/sync!) (swap! sends inc))))
    (lsp/sync!)
    (check (str "after 200 random UTF-8/emoji edits (seed=" seed ") the server's text is the buffer's") (text) (server-text)))

  (reset! messages [])
  (keys! "SPC c X")
  (check "SPC c X: none left in any file" ["no diagnostics"] @messages))

(when (seq @errors) (println "errors:" (pr-str @errors)))
(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (println "lsp: 25 checks pass"))
(System/exit 0)
