;; Program resume (OSC 7577, tern.resume) on a pty, as a terminal that
;; supports it runs Tern: with a token Tern reports `tern --resume FILE` and
;; its directory, signed as the spec says; FILE follows its files and cursor;
;; a hang-up (the terminal ending) sends no clear and keeps FILE; tern
;; --resume FILE brings the files back at their cursors and reports FILE
;; again; :q sends clear and deletes FILE. Without a token nothing is sent.
;; Also the spec's own examples, through tern.resume/sequence-for.
;;     snabb test/resume_test.clj rel/tern
(ns resume-test
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [snabb.pty :as pty]))

(def tern (str (fs/absolutize (or (first *command-line-args*) "rel/tern"))))
(def fails (atom 0))
(defn- check! [what ok & [detail]]
  (println (if ok "PASS" "FAIL") what (if (and (not ok) detail) (str "- " (pr-str detail)) ""))
  (when-not ok (swap! fails inc))
  ok)

(defn- hex-sha256 [^String s]
  (let [d (.digest (java.security.MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) d))))
(defn- unb64 [s] (String. (.decode (java.util.Base64/getDecoder) ^String s) "UTF-8"))

(defn- reports
  "Each OSC 7577 report in OUT whose mac TOKEN signed, parsed:
  {:pid :argv :cwd :clear}; :bad-mac for one it did not."
  [out token]
  (for [[_ body mac] (re-seq #"\u001b\]7577;([^\u001b\u0007]*):mac=([0-9a-f]{64})\u001b\\" out)
        :let [kv (into {} (map #(vec (str/split % #"=" 2)) (str/split body #":")))]]
    (if (not= mac (hex-sha256 (str body ":" token)))
      {:bad-mac body}
      (cond-> {:pid (parse-long (kv "pid")) :time (parse-long (kv "time"))}
        (kv "argv") (assoc :argv (mapv unb64 (str/split (kv "argv") #",")))
        (kv "cwd") (assoc :cwd (unb64 (kv "cwd")))
        (kv "clear") (assoc :clear true)))))

(defn- run [root token args]
  (let [env (cond-> {"HOME" (str root "/home") "XDG_STATE_HOME" (str root "/state")
                     "XDG_CONFIG_HOME" (str root "/cfg") "XDG_RUNTIME_DIR" (str root "/run")
                     "TERM" "xterm-256color" "TERN_LEADER" "/dev/null" "PATH" (System/getenv "PATH")}
              token (assoc "OSC7577_TOKEN" token))]
    {:p (pty/spawn (into [tern] args) {:rows 20 :cols 70 :env env :dir (str root "/proj")}) :out (atom "")}))

(defn- pump! [{:keys [p out]} ms]
  (let [end (+ (System/currentTimeMillis) ms)]
    (loop []
      (let [b (try (pty/read p {:timeout-ms 50}) (catch Exception _ nil))]
        (when (seq b) (swap! out str (String. ^bytes b "ISO-8859-1")))
        (when (and b (< (System/currentTimeMillis) end)) (recur))))))

(defn- until [t ms f]
  (let [end (+ (System/currentTimeMillis) ms)]
    (loop [] (pump! t 100) (or (f) (when (< (System/currentTimeMillis) end) (recur))))))

(defn- type! [{:keys [p]} s] (pty/write p s))

(defn- session [f] (try (edn/read-string (slurp f)) (catch Exception _ nil)))

(def token "t3rn-resume-test-token-0123456789")

(defn spec-examples []
  (let [out (:out (babashka.process/shell {:out :string :err :string} tern "--eval"
                   (pr-str '(do (require 'tern.resume)
                                (println (tern.resume/sequence-for {:pid 74877 :time 1795543200 :argv ["nvim" "-S" "/home/user/.local/state/nvim/sessions/8f2c1d.vim"]} "dummy-token-replace-me"))
                                (println (tern.resume/sequence-for {:pid 74877 :time 1795543200 :clear true} "dummy-token-replace-me"))
                                (println (tern.resume/sequence-for {:pid 74877 :time 1795543200 :argv ["lazygit"] :cwd "/home/user/src/project"} "dummy-token-replace-me"))
                                (println (pr-str (tern.resume/sequence-for {:pid 1 :time 1 :argv ["tern" "a\nb"]} "dummy-token-replace-me")))
                                (println (pr-str (tern.resume/sequence-for {:pid 1 :time 1 :argv ["tern"] :cwd "proj"} "dummy-token-replace-me")))))))
        ls (str/split-lines out)]
    (check! "spec example: Neovim's report" (str/ends-with? (nth ls 0 "") ":mac=9dbb99bfb856749a87563839d7ce9062818d78cf25909db93f309e0cd3b1909b\u001b\\") (nth ls 0 nil))
    (check! "spec example: Neovim's clear" (str/ends-with? (nth ls 1 "") ":mac=c30603369f98fef581a4098be889175b0c74f0641e49f8b25f4326cb38f97c93\u001b\\") (nth ls 1 nil))
    (check! "spec example: lazygit with cwd" (str/ends-with? (nth ls 2 "") ":mac=35cb909805c380336efd3689a125acc774a9dec8422a1d21492ebec06ca758e1\u001b\\") (nth ls 2 nil))
    (check! "an argument with a newline cannot be reported" (= "nil" (nth ls 3 nil)))
    (check! "a relative cwd cannot be reported" (= "nil" (nth ls 4 nil)))))

(defn pty-walk []
  (let [root (str (fs/create-temp-dir {:prefix "tern-resume-"}))
        proj (str root "/proj")
        rdir (str root "/state/tern/resume")]
    (fs/create-dirs proj)
    (spit (str proj "/a.txt") (str/join "\n" (map #(str "alpha" %) (range 1 10))))
    (spit (str proj "/b.txt") (str/join "\n" (map #(str "beta" %) (range 1 10))))
    (try
      ;; 1. Report and save.
      (let [t (run root token ["a.txt" "b.txt"])
            rep (until t 10000 #(first (filter :argv (reports @(:out t) token))))
            f (get-in rep [:argv 2])]
        (check! "with a token Tern reports tern --resume FILE in its directory"
                (and (= ["tern" "--resume"] (take 2 (:argv rep))) (= proj (:cwd rep)) (= (:pid (:p t)) (:pid rep))
                     (str/starts-with? (str f) (str rdir "/")))
                rep)
        (check! "every report is signed with the pane's token" (not-any? :bad-mac (reports @(:out t) token)))
        (check! "the state file holds both files"
                (until t 5000 #(= #{(str proj "/a.txt") (str proj "/b.txt")} (set (map :path (:files (session f))))))
                (session f))
        (check! "the state file is private" (= "rw-------" (subs (:out (babashka.process/shell {:out :string} "stat" "-c" "%A" f)) 1 10)))
        (type! t ":e b.txt\r")
        (type! t "jj")
        (let [s (until t 5000 #(let [s (session f)] (when (and (= (str proj "/b.txt") (:current s))
                                                               (pos? (:cursor (first (filter (fn [x] (= (:current s) (:path x))) (:files s))) 0)))
                                                       s)))]
          (check! "moving in b.txt updates the state file's current file and cursor" s (session f))
          ;; 2. The terminal ends: SIGHUP, no clear, the file stays.
          (pty/hangup (:p t))
          (pty/wait (:p t) {:timeout-ms 5000})
          (check! "a hang-up sends no clear and keeps the state file"
                  (and (not-any? :clear (reports @(:out t) token)) (fs/exists? f)))
          ;; 3. The terminal resumes it, with a new token.
          (let [tok2 "second-token-for-the-resumed-tern-xyz"
                t2 (run root tok2 ["--resume" f])
                rep2 (until t2 10000 #(first (filter :argv (reports @(:out t2) tok2))))]
            (check! "tern --resume FILE reports the same FILE again" (= ["tern" "--resume" f] (:argv rep2)) rep2)
            (check! "the resumed Tern shows b.txt" (until t2 5000 #(str/includes? @(:out t2) "beta1")))
            (type! t2 "j")
            (let [cur-b (fn [s] (:cursor (first (filter #(= (str proj "/b.txt") (:path %)) (:files s)))))
                  before (cur-b s)
                  after (until t2 5000 #(let [c (cur-b (session f))] (when (and c (> c before)) c)))]
              (check! "its cursor came back where it was (j moves on from there)"
                      (and after (= after (+ before (count "beta3\n")))) {:before before :after after}))
            (check! "both files are open again" (= 2 (count (:files (session f)))) (session f))
            ;; 4. :q: clear, and the file goes.
            (type! t2 "\u001b")
            (pump! t2 300)
            (type! t2 ":qa!\r")
            (until t2 5000 #(some :clear (reports @(:out t2) tok2)))
            (pty/wait (:p t2) {:timeout-ms 5000})
            (check! ":q sends clear" (some :clear (reports @(:out t2) tok2)))
            (check! ":q deletes the state file" (not (fs/exists? f)))
            (pty/close (:p t2)))))
      ;; 5. No token: nothing.
      (let [t (run root nil ["a.txt"])]
        (pump! t 1500)
        (type! t ":q\r")
        (pump! t 500)
        (check! "without a token Tern sends no OSC 7577" (not (str/includes? @(:out t) "\u001b]7577")))
        (pty/close (:p t)))
      (finally (fs/delete-tree root)))))

(spec-examples)
(pty-walk)
(println (if (zero? @fails) "resume: all passed" (str "resume: " @fails " failed")))
(System/exit (if (zero? @fails) 0 1))
