(ns tern.mod.rex
  "Terminals stay Rex panes (the design's choice over a terminal emulator
  inside Tern): a shell or jjui opens in a pane beside Tern's, through
  rexctl. Outside Rex these say so."
  (:require [clojure.string :as str]
            [cheshire.core :as json]
            [tern.api :as t :refer [defcommand]]))

(defn rexctl [& args]
  (apply t/sh (t/project-root) "rexctl" args))

(defn- split! [dir]
  (let [{:keys [exit out err]} (rexctl "split" "--dir" dir "--cwd" (t/project-root) "--focus")]
    (if (zero? exit)
      (let [r (try (json/parse-string out true) (catch Throwable _ nil))]
        (if (:error r) (do (t/error-message "rexctl:" (:error r)) nil) (:pane r)))
      (do (t/error-message "rexctl:" (str/trim (str out err))) nil))))

(defcommand terminal "Open a shell in a Rex pane below, in this project." []
  (future (when-let [p (split! "below")] (t/post! #(t/message "terminal in" p)))))

(defcommand jjui "Open jjui in a Rex pane to the right, in this project." []
  (future (when-let [p (split! "right")]
            (rexctl "run" p "jjui"))))

(defcommand rex-run "Run a shell command in a Rex pane below and keep it open." []
  (when-let [c (t/read-line* "Run in Rex: ")]
    (future (let [r (rexctl "exec" "--dir" "below" "--" "sh" "-c" c)]
              (t/post! #(t/message (str/trim (:out r))))))))

(defn init! []
  (t/bind! [:normal] "SPC o t" "terminal")
  (t/bind! [:normal] "SPC o T" "rex-run")
  (t/bind! [:normal] "SPC o g" "jjui"))

(t/module! :rex "Rex panes for terminals, jjui and commands." init!)
