(ns tern.pair
  "A pair (T415): this Tern also draws into a Rex pane split below its own,
  so a view shows as two windows that segel can tile with a gap, each its
  own glass pane. The new pane runs `tern --attach SOCKET`, which hands its
  terminal to this Tern (ui/pair.zig); Tern then treats the two terminals as
  one screen cut where its own ends: the layout's root split into rows puts
  its top part in this pane and the rest, with the command line, in the new
  one. One process, so selection, scroll, drafts and keys need no syncing.

  Focus: a key typed in the other pane moves Tern's focus to a window
  there; a command that moves to a window in the other pane (C-j, C-k, TAB)
  asks Rex to focus that pane, which brygga turns into the window's focus.
  The bottom pane's block label is tern-pair:ROWS:BLOCK, the rows it wants
  and the block of the Tern it belongs to, which brygga reads to stack it
  under that one at that height and to close one a restart left behind (Rex
  brings blocks back as bare shells); this Tern closes such a leftover of
  its own before it splits again. Closing either pane closes the other: Tern's exit
  ends the attach, and the attach's end runs the :pair-closed hook (the
  Inbox quits on it). A view opens its pane with sync!, which names it the
  pane's owner, and leaves any other owner's alone.

  Outside Rex, or when the split fails, nothing changes: the view keeps
  its in-process split."
  (:require [clojure.string :as str]
            [tern.api :as t]
            [tern.pair.owner :as owner]
            [tern.reload :as reload]))

(defonce state
  ;; nil, or {:listen fd :path socket :conn fd :block the pane's Rex block
  ;; :rows the rows asked for :focused the terminal (0, 1) Rex last focused
  ;; :owner the view that opened it (:varv, :utkik), nil for :pair}.
  (atom nil))

(defn info "tern.core/pair: nil, or {:rows :split :screen :key-from}." [] (tern.core/pair))

(defn attached? [] (some? (:conn @state)))

(defn rex-block [] (not-empty (System/getenv "REX_BLOCK")))

(defn kaj-pane [] (not-empty (System/getenv "KAJ_PANE")))

(defn available? [] (boolean (or (rex-block) (kaj-pane))))

(defn- rex!
  "The rex CLI on ARGS; {:exit :out :err}."
  [& args]
  (apply t/sh "/" "rex" "--autostart=false" args))

(defn- kaj!
  "The kaj CLI on ARGS; {:exit :out :err}."
  [& args]
  (apply t/sh "/" "kaj" "ctl" args))

(defn- in-session [args]
  (if-let [s (not-empty (System/getenv "REX_SESSION"))] (into (vec args) ["-s" s]) args))

(defn- exe []
  (str (.toRealPath (.toPath (java.io.File. "/proc/self/exe")) (make-array java.nio.file.LinkOption 0))))

(defn label
  "The bottom pane's label: the ROWS it wants, under block OWNER."
  [rows owner]
  (str "tern-pair:" rows ":" owner))

(defn- json [s] (try ((requiring-resolve 'cheshire.core/parse-string) (str s)) (catch Throwable _ nil)))

(defn- leftovers
  "Blocks of this Rex session labelled as a pair of block OWNER: a pane a
  restart brought back without its program."
  [owner]
  (let [{:keys [exit out]} (apply rex! (in-session ["block" "ls" "--json"]))]
    (when (zero? exit)
      (for [b (get (json out) "blocks")
            :let [l (str (get b "label"))]
            :when (and (str/starts-with? l "tern-pair:") (str/ends-with? l (str ":" owner)))]
        (get b "block_id")))))

(defn- block-of
  "The new block's id in rex split --json's answer."
  [out]
  (first (get (json out) "block_ids")))

(defn- kaj-pane-of
  "The new pair pane's id in kaj ctl pair.open's JSON answer."
  [out]
  (or (some-> (get (json out) "pane_id") str)
      (second (re-find #"\"pane_id\"\s*:\s*(\d+)" (str out)))))

(declare closed!)

(defn- serve!
  "Accept attaches on the listening socket, for as long as it is open:
  each makes its terminal the bottom of the screen, read by its own fiber."
  [l]
  (future
    (loop []
      (when-let [c (try (tern.core/pair-accept! l) (catch Throwable _ nil))]
        (when-let [old (:conn @state)] (when (not= old c) (try (tern.core/pair-detach! old) (catch Throwable _ nil))))
        (swap! state assoc :conn c)
        (future (loop [] (when (and (= c (:conn @state)) (tern.core/pair-input!)) (recur))))
        (future (loop [] (if (tern.core/pair-conn! c) (recur) (t/post! #(closed! c)))))
        (when (= l (:listen @state)) (recur))))))

(defn start!
  "Split a pane of ROWS rows below this one in Rex or Kaj and draw into it. Does
  nothing outside Rex/Kaj or when a pair is already there; ON-DONE runs on the
  main loop with true once the pane attached, false when it failed. OWNER
  names the view it is for (see sync!)."
  [rows & [on-done owner]]
  (let [done (fn [ok] (when on-done (t/post! #(on-done ok))))]
    (cond
      (attached?) (done true)
      (or (:listen @state) (not (available?))) (done false)
      :else
      (let [backend (if (rex-block) :rex :kaj)
            path (str (reload/run-dir) "/pair-" (or (:pid @reload/me) (rand-int 1000000)) ".sock")
            _ (.mkdirs (java.io.File. (reload/run-dir)))
            l (tern.core/pair-listen! path)]
        (reset! state {:listen l :path path :rows rows :focused 0 :backend backend :owner owner})
        (serve! l)
        (future
          (let [{:keys [exit out err]}
                (if (= :rex backend)
                  (do
                    (doseq [b (leftovers (rex-block))] (apply rex! (in-session ["block" "close" b])))
                    (apply rex! (concat (in-session ["split" "-b" (rex-block) "--split=below" "--ratio" "25" "--focus=false"
                                                     "--shell=none" "--label" (label rows (rex-block)) "--json"])
                                        ["--" (exe) "--attach" path])))
                  (kaj! "pair.open" (kaj-pane) (str rows) "--" (exe) "--attach" path))
                b (when (zero? exit)
                    (if (= :rex backend) (block-of out) (kaj-pane-of out)))]
            (if b
              (do (swap! state assoc :block b)
                  ;; Wait for the attach, up to 5 s.
                  (loop [i 0]
                    (cond (attached?) (done true)
                          (< i 50) (do (Thread/sleep 100) (recur (inc i)))
                          :else (done false))))
              (do (t/post! #(t/error-message (str "pair: " (name backend) " split: " (str/trim (str err out)))))
                  (done false)))))))))

(defn- release!
  "Let pair state ST go: its terminal back as it was, the attach's
  connection and the listening socket closed, the socket's file removed."
  [{:keys [conn listen path]}]
  (tern.core/pair-detach! conn)
  (when listen (try (tern.core/pair-close! listen) (catch Throwable _ nil)))
  (when path (.delete (java.io.File. (str path)))))

(defn stop!
  "Detach the pair: its pane's process ends and Rex closes the pane."
  []
  (when-let [st @state]
    (reset! state nil)
    (release! st)))

(defn- closed!
  "The attach on connection C ended (its pane closed): the screen is one
  terminal again, and :pair-closed runs with the pane's owner."
  [c]
  (when (= c (:conn @state))
    (let [owner (:owner @state)]
      (stop!)
      (t/run-hook :pair-closed owner))))

(defn want-rows!
  "Ask for a bottom pane ROWS high (its mode line and the command line
  included): brygga or kaj tells segel to size the window."
  [rows]
  (let [{:keys [block backend] :as st} @state]
    (when (and block (not= rows (:rows st)))
      (swap! state assoc :rows rows)
      (if (= :kaj backend)
        (future (kaj! "pair.rows" block (str rows)))
        (future (apply rex! (in-session ["block" "rename" block (label rows (rex-block))])))))))

(defn sync!
  "The pane as view OWNER wants it: ROWS high, or none when ROWS is nil.
  A pane another owner opened is left alone, so two views in one Tern (the
  varv Inbox and utkik's) never close or resize each other's: one closes
  its own when it goes, then the other opens its own."
  [who rows]
  (let [st @state]
    (case (owner/step (when st (or (:owner st) ::pair)) who rows)
      :stop (stop!)
      :start (start! rows nil who)
      :resize (want-rows! rows)
      nil)))

(defn- focus-pane!
  "Ask Rex or Kaj to focus terminal T's pane: 0 this Tern's, 1 the pair's."
  [t]
  (let [{:keys [block backend]} @state]
    (if (= :kaj backend)
      (when-let [p (if (zero? t) (kaj-pane) block)]
        (swap! state assoc :focused t)
        (future (kaj! "pair.focus" p)))
      (when-let [b (if (zero? t) (rex-block) block)]
        (swap! state assoc :focused t)
        (future (apply rex! (in-session ["block" "focus" b])))))))

(defn- first-window-on
  "A window on terminal T of the screen cut at row SPLIT."
  [t split]
  (let [on? (fn [w] (= t (if (>= (:y w) split) 1 0)))
        ws (filter on? (tern.core/windows))]
    (or (some #(when (= (:index %) (get-in @state [:last t])) %) ws) (first ws))))

(defn before-key!
  "A key came from terminal :key-from: when Tern's focus is in the other
  pane, the person moved to this one, so a window here takes the focus, as
  C-j and C-k move it: a box left in Insert there does not leave this
  window's keys dead."
  []
  (when (attached?)
    (when-let [{:keys [screen key-from split]} (info)]
      (swap! state assoc :focused key-from)
      (when (not= screen key-from)
        (when-let [w (first-window-on key-from split)]
          ((requiring-resolve 'tern.default/switch-window!) #(tern.core/select-window! (:index w))))))))

(defn after-key!
  "After a command: when it moved Tern's focus into the other pane, Rex
  focuses that pane too; each terminal remembers its window."
  []
  (when (attached?)
    (when-let [{:keys [screen]} (info)]
      (swap! state assoc-in [:last screen] (tern.core/window))
      (when (not= screen (:focused @state))
        (focus-pane! screen)))))

(t/command! "pair" "Draw the screen's bottom windows in a Rex pane below this one (:pair ROWS)."
            #(start! (or (some-> t/*args* str/trim parse-long) 12)))
(t/command! "pair-stop" "Close the pair's pane: one terminal again." stop!)
