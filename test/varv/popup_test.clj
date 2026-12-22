
;; The popup, Cmd+I's window to write to varv's Router: Tern on
;; TERN_VARV=popup opens the box as the whole window, in insert, with the last
;; draft. RET breaks a line in insert and sends in normal; C-n sends from
;; either; ESC leaves insert, then closes and keeps the draft; C-c C-k
;; discards; a refused send keeps the popup open with the text.
;;   XDG_STATE_HOME=$(mktemp -d) TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/varv/popup_test.clj")'
(require '[clojure.string :as str] '[tern.api :as t] '[tern.main] '[tern.default] '[tern.mod.org] '[tern.mod.varv :as varv])
(tern.default/init!)
(t/modules! :org)
(varv/bind-keys!)
(def fails (atom []))
(def passes (atom 0))
(defn check [what ok & [info]]
  (if ok (swap! passes inc) (swap! fails conj [what info])))
(defn press [s] (doseq [k (t/parse-keys s)] (tern.main/handle-key k)))
(defn text [] (tern.core/text 0 (tern.core/buf-len)))
(def draft (java.io.File. (varv/popup-draft-file)))
(def live-draft (java.io.File. (varv/popup-live-file)))
(defn kept-text
  "The draft on disk once the popup closed; nil while the live one is left."
  []
  (when (and (.exists draft) (not (.exists live-draft))) (slurp draft)))
(defn draft-text
  "The draft the next popup opens with: the open popup's, else the one on disk."
  []
  (some #(when (.exists %) (slurp %)) [live-draft draft]))
(def quits (atom 0))
(def sent (atom []))
(def refuse (atom false))
(def ex0 t/ex!)
;; Desktop notifications (T382): a send that gets through raises none, the
;; popup closing is enough; a refused one raises one that says why.
(def notes (atom []))
(alter-var-root #'tern.mod.varv/notify! (constantly (fn [summary body] (swap! notes conj [summary body]))))
(defn settle!
  "Wait for the send's fiber and run what it posted, as the main loop would."
  []
  (Thread/sleep 300)
  (let [q @t/inbox]
    (reset! t/inbox clojure.lang.PersistentQueue/EMPTY)
    (doseq [f q] (f))))

(run! #(.delete %) [live-draft draft])
(with-redefs [t/ex! (fn [s] (if (= "qa!" s) (swap! quits inc) (ex0 s)))
              varv/say! (fn [text to origin]
                         (when @refuse (throw (ex-info "no-router" {:error :no-router})))
                         (swap! sent conj [text to origin])
                         {:to :router})]
  (varv/open-popup!)
  (check "the popup box is current" (varv/current? varv/popup-buf))
  (check "the only window" (= 1 (count (tern.core/windows))) (tern.core/windows))
  (check "in insert" (= :insert (tern.core/mode)) (tern.core/mode))
  (check "long lines soft-wrap" (true? (:wrap (t/buffer))) (t/buffer))
  (press "h i RET t h e r e")
  (check "RET in insert breaks a line" (= "hi\nthere" (text)) (text))
  (press "ESC")
  (check "ESC in insert goes to normal" (= :normal (tern.core/mode)) (tern.core/mode))
  (check "and does not close" (zero? @quits))
  (press "ESC")
  (check "ESC in normal closes" (= 1 @quits) @quits)
  (check "and keeps the draft on disk" (= "hi\nthere" (kept-text)) (kept-text))
  (check "nothing was sent" (empty? @sent) @sent)

  (varv/open-popup!)
  (check "the next popup opens with the draft" (= "hi\nthere" (text)) (text))
  (check "in insert, at its end" (and (= :insert (tern.core/mode)) (= (tern.core/buf-len) (tern.core/cursor))))
  (press "C-n")
  (settle!)
  (check "C-n sends it to the Router as popup" (= [["hi\nthere" :router :popup]] @sent) @sent)
  (check "and closes" (= 2 @quits) @quits)
  (check "and removes the draft" (nil? (draft-text)) (draft-text))
  (check "a successful send raises no notification" (empty? @notes) @notes)

  (varv/open-popup!)
  (check "after a send the popup opens empty" (= "" (text)) (text))
  (press "o k ESC RET")
  (settle!)
  (check "RET in normal sends" (= ["ok" :router :popup] (last @sent)) @sent)
  (check "and closes" (= 3 @quits) @quits)

  (varv/open-popup!)
  (press "g o n e C-c C-k")
  (check "C-c C-k closes" (= 4 @quits) @quits)
  (check "without sending" (= 2 (count @sent)) @sent)
  (check "and leaves no draft" (nil? (draft-text)) (draft-text))

  (reset! refuse true)
  (varv/open-popup!)
  (press "k e p t C-n")
  (settle!)
  (check "a refused send keeps the popup open" (= 4 @quits) @quits)
  (check "with the text" (= "kept" (text)) (text))
  (check "and as the draft" (= "kept" (draft-text)) (draft-text))
  (check "a refused send raises one notification, with the reason"
         (and (= 1 (count @notes)) (= "varv: not sent" (ffirst @notes)) (str/includes? (second (first @notes)) "no-router"))
         @notes)
  (reset! refuse false)
  (press "C-n")
  (settle!)
  (check "sending again works" (and (= 5 @quits) (= ["kept" :router :popup] (last @sent))) [@quits @sent])
  (check "and raises no further notification" (= 1 (count @notes)) @notes)

  ;; Edits typed while a send is in flight are kept instead of silently discarded.
  (let [gate (promise)]
    (with-redefs [varv/say! (fn [text to origin]
                             @gate
                             (swap! sent conj [text to origin])
                             {:to :router})]
      (varv/open-popup!)
      (press "f i r s t C-n")
      (press " SPC m o r e")
      (deliver gate true)
      (settle!)
      (check "edits during send keep popup open" (= 5 @quits) @quits)
      (check "edits during send stay in buffer" (= "first more" (text)) (text))
      (check "edits during send saved as draft" (= "first more" (draft-text)) (draft-text)))))

;; With a screenshot (Cmd+Shift+I, T353): it shows above the box, goes with
;; the words, which may be none, and ESC deletes it without sending.
(run! #(.delete %) [live-draft draft])
(def shots (atom []))
(defn shot-file []
  (let [f (java.io.File/createTempFile "popup-shot" ".png")]
    (spit f "not really a png")
    (str f)))
(let [img (shot-file)
      quits0 @quits]
  (with-redefs [t/ex! (fn [s] (if (= "qa!" s) (swap! quits inc) (ex0 s)))
                varv/popup-image (constantly img)
                varv/say! (fn [text to origin & [images]]
                            (swap! shots conj [text to origin images])
                            {:to :router})]
    (varv/open-popup!)
    (check "with a shot, the box is current" (varv/current? varv/popup-buf))
    (check "under the shot's window" (and (= 2 (count (tern.core/windows))) (varv/window-of varv/popup-shot-buf)) (tern.core/windows))
    (check "in insert" (= :insert (tern.core/mode)) (tern.core/mode))
    (press "C-n")
    (settle!)
    (check "C-n with no words sends the shot" (= [["" :router :popup [img]]] @shots) @shots)
    (check "and closes" (= (inc quits0) @quits) @quits)
    (check "and keeps the file it sent" (.exists (java.io.File. img)))
    (check "a sent shot raises no notification" (= 1 (count @notes)) @notes))
  (let [img2 (shot-file)]
    (with-redefs [t/ex! (fn [s] (if (= "qa!" s) (swap! quits inc) (ex0 s)))
                  varv/popup-image (constantly img2)
                  varv/say! (fn [text to origin & [images]]
                              (swap! shots conj [text to origin images])
                              {:to :router})]
      (varv/open-popup!)
      (press "l o o k ESC ESC")
      (check "ESC closes the popup with a shot" (= (+ 2 quits0) @quits) @quits)
      (check "without sending" (= 1 (count @shots)) @shots)
      (check "and deletes the shot" (not (.exists (java.io.File. img2))))
      (check "but keeps the words on disk" (= "look" (kept-text)) (kept-text)))))

(run! #(.delete %) [live-draft draft])
(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (println "varv popup:" @passes "checks pass"))
