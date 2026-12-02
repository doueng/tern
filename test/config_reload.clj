; Config reload (T265, T252): ~/.config/tern/init.clj loads when it changes,
; the first one too, made after Tern started (as M-x open-config makes it); a
; config that fails keeps the one before it and says file:line; reload-on-save
; can be off; watch! adds files; requests reach every Tern; restarts refuse
; to lose typed text.
;   XDG_RUNTIME_DIR=$(mktemp -d) XDG_CONFIG_HOME=$(mktemp -d) TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/config_reload.clj")'
(require '[tern.api :as t] '[tern.reload :as reload])
(def fails (atom []))
(def n-checks (atom 0))
(defn check [what want got]
  (swap! n-checks inc)
  (when-not (= want got) (swap! fails conj [what :want want :got got])))
(def init (java.io.File. (str (reload/config-dir) "/init.clj")))
(when (.exists init) (println "FAIL: run with an empty XDG_CONFIG_HOME, not" (str init)) (System/exit 2))
(when-not (System/getenv "XDG_RUNTIME_DIR") (println "FAIL: run with XDG_RUNTIME_DIR a temporary directory") (System/exit 2))
(def stamp (atom 0))
(defn touch! [f]
  ;; A later mtime than the last write, however fast the two come.
  (.setLastModified f (+ (System/currentTimeMillis) (* (swap! stamp inc) 1000))))
(defn write-init! [s]
  (.mkdirs (.getParentFile init))
  (spit init s)
  (touch! init))
(defn loaded [] (some-> (resolve 'user.config/loaded) deref))
(defn write! [n] (write-init! (str "(ns user.config)\n(def loaded " n ")\n")))

(reload/start!)
(reload/load-config!)
(check "no init.clj: nothing loaded" nil (loaded))
(write! 1)
(reload/check-reload!)
(check "the first init.clj, made after start, loads when saved" 1 (loaded))
(write! 2)
(reload/check-reload!)
(check "a change loads again" 2 (loaded))

;; A config that fails at line 5 keeps the keys and commands before it.
(write-init! "(ns user.config (:require [tern.api :as t]))\n(t/command! \"w385-hi\" \"\" #(identity 1))\n(t/bind! :normal \"SPC z z\" \"w385-hi\")\n\n(nope-not-defined)\n")
(reload/check-reload!)
(check "a failing config leaves no command it added" nil (get @t/commands "w385-hi"))
(check "a failing config leaves no key it bound" nil (get-in @t/keymaps [:normal (t/parse-keys "SPC z z")]))
(check "the error names init.clj and the line of the failing form" true
       (boolean (re-find #"init\.clj:5: .*nope-not-defined" (str (:error @reload/status)))))
(write-init! "(ns user.config (:require [tern.api :as t]))\n(t/command! \"w385-hi\" \"\" #(identity 1))\n(t/bind! :normal \"SPC z z\" \"w385-hi\")\n")
(reload/check-reload!)
(check "fixed, it loads" "w385-hi" (get-in @t/keymaps [:normal (t/parse-keys "SPC z z")]))
(write-init! "(ns user.config (:require [tern.api :as t]))\n(t/bind! :normal \"SPC z z\" \"save-buffer\")\n(t/command! \"w385-hi\" \"\" nil)\n(\n")
(reload/check-reload!)
(check "an unclosed form fails at its line, and the key it rebound comes back" ["w385-hi" true]
       [(get-in @t/keymaps [:normal (t/parse-keys "SPC z z")]) (boolean (re-find #"init\.clj:4: " (str (:error @reload/status))))])

;; reload-on-save off: a save waits for SPC h r r.
(write-init! "(ns user.config (:require [tern.api :as t]))\n(t/reload-on-save! false)\n(def loaded 3)\n")
(reload/check-reload!)
(check "loaded, with reload-on-save off" [3 false] [(loaded) (:reload-on-save @t/settings)])
(write! 4)
(reload/check-reload!)
(check "with it off, a save does not load" 3 (loaded))
(tern.reload/load-config! :key)
(check "SPC h r r loads it" 4 (loaded))
(check "and the config that set it off is gone: on again" true (:reload-on-save @t/settings))

;; watch!: a file init.clj loads reloads the config when saved.
(def extra (java.io.File. (.getParentFile init) "keys.clj"))
(spit extra "(def user.config/extra 1)")
(write-init! (str "(ns user.config (:require [tern.api :as t]))\n(load-file (t/watch! " (pr-str (str extra)) "))\n"))
(reload/check-reload!)
(check "init.clj loads a watched file" 1 @(resolve 'user.config/extra))
(spit extra "(def user.config/extra 2)")
(touch! extra)
(reload/check-reload!)
(check "saving the watched file reloads the config" 2 @(resolve 'user.config/extra))

;; Every Tern: this one is registered; a request from another reloads it once.
(def reg (java.io.File. (reload/run-dir) (str (:pid @reload/me) ".edn")))
(check "registered in XDG_RUNTIME_DIR/tern" true (.exists reg))
(check "the registry says the last load went well" true (get-in (read-string (slurp reg)) [:config :ok?]))
(write! 5)
(swap! t/settings assoc :reload-on-save false)
(spit (reload/request-file) (pr-str {:id "other-1" :op :reload :from 1}))
(touch! (java.io.File. (reload/request-file)))
(reload/check-requests! nil)
(check "a request from another Tern reloads this one" 5 (loaded))
(check "and is recorded as handled" "other-1" (:handled (read-string (slurp reg))))
(write! 6)
(touch! (java.io.File. (reload/request-file)))
(reload/check-requests! nil)
(check "the same request is handled once" 5 (loaded))
(def id (reload/request! :reload))
(check "SPC h r r's own request is not handled again here" [id 5] [(do (reload/check-requests! nil) @reload/handled) (loaded)])

;; Restart refuses to lose typed text, and make refresh waits for Normal mode.
(tern.core/scratch! "*typed*" "")
(tern.core/feed-keys "ihello")
(check "typed text in a buffer without a file refuses a restart" true
       (boolean (re-find #"unsaved text in \*typed\*" (str (reload/refusal false nil)))))
(tern.core/kill-buffer! (:handle (t/buffer)))
(check "make refresh does not restart a Tern with keys pending" "busy: not idle in Normal mode" (reload/refusal true true))
(swap! reload/me assoc :launcher "/nonexistent/tern")
(check "nor one whose launcher is gone" "no Tern at /nonexistent/tern" (reload/refusal false nil))
(t/run-hook :quit)
(check "quitting unregisters" false (.exists reg))
(.delete init)
(.delete extra)
(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (println (str "config reload: " @n-checks " checks pass")))
