(ns tern.mod.jj
  "jj in place of magit: a status buffer with keys, log, diff, annotate,
  describe, new, commit, squash, undo, and the gutter of changed lines
  against the working copy's parent (Doom's vc-gutter). jjui stays in a
  Rex pane (tern.mod.rex)."
  (:require [clojure.string :as str]
            [tern.api :as t :refer [defcommand]]))

(defn jj [& args]
  (apply t/sh (t/project-root) "jj" "--no-pager" "--color" "never" args))

(defn- out-or-err [{:keys [exit out err]}]
  (if (zero? exit) out (str out err)))

(defn status-text []
  (str (out-or-err (jj "status"))
       "\n" (out-or-err (jj "log" "-r" "::@ | @+" "-n" "15"))
       "\nr refresh  d describe  n new  c commit  s squash  u undo  D diff  RET open  q quit\n"))

(defcommand jj-status "Show jj status and log in *jj*, with keys to act on them." []
  (t/show-text! "*jj*" (status-text)))

(defn- refresh! [] (t/show-text! "*jj*" (status-text)))

(defn- run-and-refresh! [& args]
  (let [r (apply jj args)]
    (if (zero? (:exit r))
      (t/message (str/trim (str (:out r) (:err r))))
      (t/error-message (str/trim (:err r))))
    (when (= "*jj*" (:name (t/buffer))) (refresh!))))

(defcommand jj-describe "Set the working copy's description." []
  (let [cur (str/trim (:out (jj "log" "-r" "@" "--no-graph" "-T" "description")))]
    (when-let [m (t/read-line* "Describe @: " cur)]
      (run-and-refresh! "describe" "-m" m))))

(defcommand jj-new "Start a new change on top of the working copy." []
  (run-and-refresh! "new"))

(defcommand jj-commit "Describe the working copy and start a new change (jj commit)." []
  (when-let [m (t/read-line* "Commit message: ")]
    (run-and-refresh! "commit" "-m" m)))

(defcommand jj-squash "Move the working copy's changes into its parent." []
  (when (t/yes? "Squash @ into @-?") (run-and-refresh! "squash")))

(defcommand jj-undo "Undo the last jj operation." []
  (when (t/yes? "jj undo?") (run-and-refresh! "undo")))

(defcommand jj-log "Show jj log in *jj-log*." []
  (t/show-text! "*jj-log*" (out-or-err (jj "log" "-n" "60"))))

(defn- rel-path []
  (when-let [p (t/buffer-path)]
    (let [root (t/project-root)]
      (if (str/starts-with? p (str root "/")) (subs p (inc (count root))) p))))

(defcommand jj-diff "Show the working copy's diff of this file (all files from *jj*)." []
  (let [p (when-not (= "*jj*" (:name (t/buffer))) (rel-path))]
    (t/show-text! "*jj-diff*" (out-or-err (if p (jj "diff" "--git" "--" p) (jj "diff" "--git"))))))

(defcommand jj-annotate "Show who last changed each line of this file (jj file annotate)." []
  (when-let [p (rel-path)]
    (t/show-text! "*jj-annotate*" (out-or-err (jj "file" "annotate" "--" p)))))

(defcommand jj-open-at-point "In *jj*, open the file named on this line." []
  (let [[l _] (tern.core/line-col)
        s (tern.core/line-text l)]
    (when-let [[_ f] (re-find #"^[MAD] (.+)$" (str/trim s))]
      (tern.core/open! (str (t/project-root) "/" f)))))

;; The gutter: hunks of jj diff --git --context 0 against @-.

(defn parse-hunks
  "[[line kind] ...] from a unified diff with no context: + added,
  ~ changed, - deleted below the line."
  [diff]
  (vec (mapcat (fn [[_ _ old-n new-start new-n]]
                 (let [old-n (if (str/blank? old-n) 1 (parse-long old-n))
                       new-n (if (str/blank? new-n) 1 (parse-long new-n))
                       s (dec (parse-long new-start))]
                   (cond (zero? new-n) [[(max 0 s) \-]]
                         (zero? old-n) (for [i (range new-n)] [(+ s i) \+])
                         :else (for [i (range new-n)] [(+ s i) \~]))))
               (re-seq #"@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@" diff))))

(defonce gutter-state (atom {}))

(defn update-gutter!
  "Recomputes the current file's gutter on a fiber; the main loop sets it."
  []
  (let [b (t/buffer)
        p (rel-path)]
    (when (and p (not (:dirty b)))
      (let [f (java.io.File. (:path b))
            m (.lastModified f)]
        (when (not= m (get @gutter-state (:path b)))
          (swap! gutter-state assoc (:path b) m)
          (let [h (:handle b) root (t/project-root)]
            (future
              (let [r (t/sh root "jj" "--no-pager" "--color" "never" "diff" "--git" "--context" "0" "--" p)]
                (when (zero? (:exit r))
                  (let [marks (parse-hunks (:out r))]
                    (t/post! #(tern.core/set-gutter! h marks))))))))))))

(defn init! []
  (doseq [[ks cmd] [["SPC g g" "jj-status"] ["SPC g l" "jj-log"] ["SPC g d" "jj-diff"] ["SPC g b" "jj-annotate"]
                    ["SPC g c" "jj-commit"] ["SPC g D" "jj-describe"] ["SPC g n" "jj-new"] ["SPC g s" "jj-squash"]
                    ["SPC g u" "jj-undo"]]]
    (t/bind! [:normal :visual] ks cmd))
  (doseq [[ks cmd] [["r" "jj-status"] ["d" "jj-describe"] ["n" "jj-new"] ["c" "jj-commit"] ["s" "jj-squash"]
                    ["u" "jj-undo"] ["D" "jj-diff"] ["RET" "jj-open-at-point"] ["q" "kill-buffer"]]]
    (t/bind! [:buffer "*jj*"] ks cmd))
  (doseq [b ["*jj-log*" "*jj-diff*" "*jj-annotate*" "*Help*"]]
    (t/bind! [:buffer b] "q" "kill-buffer"))
  (t/every! ::gutter 2000 update-gutter!)
  (t/add-hook! :buffer-visited ::gutter (fn [_] (update-gutter!))))

(t/module! :jj "jj status, log, diff, annotate, describe, new, commit, squash, undo, and the gutter." init!)
