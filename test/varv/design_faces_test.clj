;; varv's panes take the desktop's design tokens (T447): each colour role in
;; ~/.config/design/tokens.edn sets the Tern faces that draw it, so the Inbox
;; text is the terminal's; without the file Doom One stays.
;;   TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/varv/design_faces_test.clj")'
(require '[tern.mod.varv :as varv])
(def fails (atom []))
(def passes (atom 0))
(defn check [what ok & [info]]
  (if ok (swap! passes inc) (swap! fails conj [what info])))

(let [colors {:text "#cdd6f4" :text-dim "#a6adc8" :text-faint "#6c7086" :accent "#cba6f7" :current "#89b4fa"
              :danger "#f38ba8" :warn "#f9e2af" :ok "#a6e3a1" :bg "#1e1e2e" :raised "#313244"}
      faces (into {} (varv/token-face-values colors))]
  (check "text is the tokens' text" (= 0xcdd6f4 (faces "text")) faces)
  (check "comments are faint" (= 0x6c7086 (faces "comment")) faces)
  (check "keywords are where you are, definitions the accent"
         (and (= 0x89b4fa (faces "keyword")) (= 0xcba6f7 (faces "def"))) faces)
  (check "org faces follow the tokens, and hide matches bg for glass"
         (and (= 0x1e1e2e (faces "hide")) (= 0xcba6f7 (faces "h2")) (= 0x89b4fa (faces "h3"))
              (= 0xa6adc8 (faces "table")) (= 0x6c7086 (faces "meta")) (= 0xf9e2af (faces "orgcode"))) faces)
  (check "the cursor line and selection are raised"
         (and (= 0x313244 (faces "cursorline")) (= 0x313244 (faces "visual"))) faces)
  (check "every mapped face is one Tern has"
         (every? #(do (tern.core/set-face! % 0) true) (map first (varv/token-face-values colors))) faces))
(let [vs (varv/token-face-values {:text "#cdd6f4" :accent "mauve"})]
  (check "a role the tokens lack, or a malformed colour, sets nothing"
         (and (seq vs) (every? #(= 0xcdd6f4 (second %)) vs) (not-any? #(= "def" (first %)) vs)) vs))
(let [f (java.io.File/createTempFile "tokens" ".edn")]
  (spit f "{:color {:text \"#cdd6f4\"}}")
  (check "design-faces! reads a tokens file" (do (varv/design-faces! (str f)) true))
  (.delete f)
  (check "and does nothing without one" (nil? (varv/design-faces! (str f)))))

(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (println "varv design faces:" @passes "checks pass"))
