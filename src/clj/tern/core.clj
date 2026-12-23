(ns tern.core
  "Tern's natives, defined in Zig (src/natives.zig), plus the central
  window-switch path that keeps Insert/Replace mode consistent across every
  window and pane switch.")

;; Insert/Replace state is the buffer's, as in evil: switching away from a box
;; you type in leaves Insert cleanly, and returning via navigation/select-window!
;; restores the mode and cursor you left.
(defonce left-in-insert (atom {}))

(defn- prune-left-in-insert!
  "Drop handles of closed buffers so left-in-insert stays bounded."
  []
  (let [live (into #{} (map :handle) (buffers))]
    (swap! left-in-insert (fn [m] (into {} (filter (fn [[h _]] (live h))) m)))))

(defn- resume-insert!
  "Back in Insert or Replace at the cursor this buffer had when focus left it."
  []
  (let [h (:handle (current-buffer))]
    (when-let [{:keys [cursor mode]} (get @left-in-insert h)]
      (swap! left-in-insert dissoc h)
      (when-not (= mode (tern.core/mode))
        (feed-keys (if (= mode :replace) "R" "i"))
        (set-cursor! (min cursor (buf-len)))))))

(defn switch-window!
  "Runs GO, which moves focus to another window or buffer: leaves Insert or
  Replace mode cleanly (saving it on the left buffer when SAVE? is true),
  and restores any saved Insert/Replace state on the arrived-at buffer when
  RESTORE? is true."
  ([go] (switch-window! go {:save? true :restore? true}))
  ([go {:keys [save? restore?] :or {save? true restore? true}}]
   (let [m (mode)
         h (:handle (current-buffer))]
     (prune-left-in-insert!)
     (if (#{:insert :replace} m)
       (do (if save?
             (swap! left-in-insert assoc h {:cursor (cursor) :mode m})
             (swap! left-in-insert dissoc h))
           (feed-keys "<Esc>"))
       (swap! left-in-insert dissoc h))
     (go)
     (if restore?
       (resume-insert!)
       (swap! left-in-insert dissoc (:handle (current-buffer)))))))

(defn select-window!
  "Focus window I, leaving Insert/Replace cleanly (saving it on the left
  buffer and restoring any saved state on window I's buffer). With :raw
  (for temporary in-window reads), switches without disturbing mode."
  ([i]
   (if (= i (window))
     nil
     (switch-window! #(select-window-raw! i))))
  ([i opt]
   (if (= :raw opt)
     (select-window-raw! i)
     (select-window! i))))
