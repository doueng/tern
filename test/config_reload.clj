; Config reload (T265): ~/.config/tern/init.clj loads when it changes, the
; first one too, made after Tern started (as M-x open-config makes it).
;   XDG_CONFIG_HOME=$(mktemp -d) TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/config_reload.clj")'
(require '[tern.api :as t] '[tern.main])
(def fails (atom []))
(defn check [what want got]
  (when-not (= want got) (swap! fails conj [what :want want :got got])))
(def init (java.io.File. (str (tern.main/config-dir) "/init.clj")))
(when (.exists init) (println "FAIL: run with an empty XDG_CONFIG_HOME, not" (str init)) (System/exit 2))
(defn loaded [] (some-> (resolve 'user.config/loaded) deref))
(defn write! [n]
  (.mkdirs (.getParentFile init))
  (spit init (str "(ns user.config)\n(def loaded " n ")\n"))
  ;; A later mtime than the last write, however fast the two come.
  (.setLastModified init (+ (System/currentTimeMillis) (* n 1000))))
(tern.main/load-config!)
(check "no init.clj: nothing loaded" nil (loaded))
(write! 1)
(tern.main/check-reload!)
(check "the first init.clj, made after start, loads when saved" 1 (loaded))
(write! 2)
(tern.main/check-reload!)
(check "a change loads again" 2 (loaded))
(.delete init)
(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (println "config reload: 3 checks pass"))
