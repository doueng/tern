;; Workers' Markdown in the Inbox, its outline and a transcript, drawn as
;; Org (tern.varv.md) in a real Tern: the message that asked for it (T402,
;; W552's, test/varv/w552.md) through varv's own org-view and a fake
;; controller.
;;   TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/varv/markdown_e2e.clj")'
(require '[clojure.string :as str] '[tern.api :as t] '[tern.main] '[tern.default] '[tern.mod.org])
(load-file "src/clj/tern/varv/md.clj")
(load-file "src/clj/tern/varv/view.clj")
(load-file "src/clj/tern/mod/varv.clj") ; this checkout's module, not the build's
(require '[tern.mod.varv :as varv] '[tern.varv.md :as md])
(tern.default/init!)
(t/modules! :org)
(varv/bind-keys!)
(def fails (atom []))
(def passes (atom 0))
(defn check [what ok & [info]]
  (if ok (swap! passes inc) (swap! fails conj [what info])))
(defn press [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))

(def message (str/trim (slurp "test/varv/w552.md")))
(def sections
  {:sections [{:section :new
               :threads [{:id "T401" :title "skal widths" :milestone-seq 1 :read-seq 0
                          :final-from "W552" :final message}]}]})
(def raw (vec (str/split-lines ((varv/pane 'org-view) sections))))
(alter-var-root #'varv/fetch (constantly (fn [] {:sections sections :header "Inbox" :lines raw})))
(alter-var-root #'varv/fetch-progress (constantly (fn [_] [])))

(defn settle []
  (loop [quiet 0 n 0]
    (when (and (< quiet 5) (< n 200))
      (Thread/sleep 10)
      (let [q @t/inbox]
        (if (seq q)
          (do (reset! t/inbox clojure.lang.PersistentQueue/EMPTY)
              (doseq [f q] (f))
              (recur 0 (inc n)))
          (recur (inc quiet) (inc n)))))))

(defn buffer-lines [name]
  (varv/in-window (varv/window-of name) #(vec (rest (str/split-lines (tern.core/text 0 (tern.core/buf-len)))))))

(defn shows-markdown-as-org [what ls cols]
  (let [body (remove #(re-find #"^\*" %) ls)]
    (check (str what ": the bold-only paragraphs are subheadings, colon gone")
           (and (some #(str/starts-with? % "*** Speed, from skal's new bench (snabb ReleaseSafe") ls)
                (some #{"*** What changed"} ls))
           ls)
    (check (str what ": no ** or ` is left") (not-any? #(re-find #"\*\*|`" %) body) (filter #(re-find #"\*\*|`" %) body))
    (let [rows (filter #(str/starts-with? (str/triml %) "|") ls)]
      (check (str what ": the table is aligned Org with a |---+---| rule")
             (and (>= (count rows) 5) (apply = (map md/width rows)) (some #(re-matches #" *\|(-+\+)+-+\|" %) rows))
             rows)
      (check (str what ": the table fits the window") (every? #(<= (md/width %) cols) rows) [cols (map md/width rows)]))
    (check (str what ": text lines fit the window, items wrap under their text")
           (and (every? #(<= (md/width %) cols) (remove #(re-find #"^\*|^╭|^ *\|" %) ls))
                (let [i (first (keep-indexed #(when (str/includes? %2 "*Width table:*") %1) ls))]
                  (let [lead #(count (re-find #"^ *" %)) item (nth ls i) more (nth ls (inc i))]
                    (and (= (lead more) (+ 2 (lead item))) (not (str/starts-with? (str/triml more) "-"))))))
           ls)
    (check (str what ": inline as Org")
           (let [s (str/join " " (map str/trim body))]
             (and (str/includes? s "- *Width table:* ~test/ghostty_width.py~")
                  (str/includes? s "[[https://example.com/bench][the bench]]")
                  (str/includes? s "/home/u/skal/docs/width.html")))
           body)))

;; The split view: the list over the thread.
(varv/layout-split!)
(varv/refresh!)
(settle)
(varv/select! "T401")
(settle)
(def cols (varv/text-cols))
(def thread (buffer-lines varv/thread-buf))
(shows-markdown-as-org "thread pane" thread cols)
(check "varv's text is kept as it came" (= raw (:raw-lines @varv/inbox)))
(check "the outline's keys: the subheadings nest under the Last message"
       (some #(str/starts-with? % "T401/Last message/Speed") (map :key (tern.varv.view/outline (:lines @varv/inbox))))
       (map :key (tern.varv.view/outline (:lines @varv/inbox))))

;; TAB on a subheading folds it, as Org's.
(let [w (varv/window-of varv/thread-buf)]
  (tern.core/select-window! (:index w))
  (let [i (first (keep-indexed #(when (str/starts-with? %2 "*** Speed") %1) thread))]
    (varv/goto-line! varv/thread-buf (inc i)) ; line 0 is the header
    (t/run-command "varv-inbox-fold")
    (settle)
    (let [after (buffer-lines varv/thread-buf)]
      (check "TAB folds a subheading: its table hides, What changed stays"
             (and (some #(and (str/starts-with? % "*** Speed") (str/ends-with? % " …")) after)
                  (not-any? #(str/includes? % "60 ASCII") after)
                  (some #{"*** What changed"} after))
             after))
    (t/run-command "varv-inbox-fold")
    (settle)))

;; RET's thing under the cursor: a link opens whole from its description.
(let [ls (buffer-lines varv/thread-buf)
      i (first (keep-indexed #(when (str/includes? %2 "[[https://example.com/bench]") %1) ls))
      col (+ 4 (str/index-of (nth ls i) "][the bench]]"))]
  (tern.core/set-cursor! (tern.core/pos (inc i) col))
  (check "the link under the cursor is its URL" (= {:url "https://example.com/bench"} (varv/thing-here)) (varv/thing-here)))

;; A narrower window wraps it again. (At 40 the table cannot fit: a
;; column is never narrower than its longest word, so it stays wide.)
(varv/rewrap! 64)
(settle)
(shows-markdown-as-org "thread pane at 64 columns" (buffer-lines varv/thread-buf) 64)
(varv/rewrap! cols)

;; gv: the one-buffer outline.
(t/run-command "varv-inbox-toggle-view")
(settle)
(swap! varv/inbox update :folds disj "T401/Last message" "T401")
(varv/redraw!)
(shows-markdown-as-org "outline" (buffer-lines varv/outline-buf) cols)

;; A Worker's transcript: the reply is Org too.
(swap! varv/transcripts assoc "*varv T401 W552*" {:msgs [{:role "user" :content "how fast is it now?"} {:role "assistant" :content message}]
                                                  :open #{} :title "T401 W552"})
(varv/draw-transcript! "*varv T401 W552*")
(tern.core/show-buffer! (varv/handle-of "*varv T401 W552*"))
(let [ls (vec (rest (str/split-lines (tern.core/text 0 (tern.core/buf-len)))))]
  (check "transcript: the prompt is the heading" (= "* how fast is it now?" (first ls)) (first ls))
  (check "transcript: subheadings are one level under the prompt" (some #{"** What changed"} ls) ls)
  (shows-markdown-as-org "transcript" (map #(str/replace % #"^\*\* " "*** ") ls) cols))

(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (do (println "varv markdown:" @passes "checks pass") (System/exit 0)))
