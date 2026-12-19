;; Who a pair's pane belongs to (T607): every Tern loads both the varv Inbox
;; and utkik's, and each would keep the one pane as its view wants it. The
;; pane is the view's that opened it, and a view acts only on its own, so
;; neither closes nor resizes the other's. Pure, so plain snabb tests it.
(ns tern.pair.owner)

(defn step
  "What view OWNER does to the pane, held by HELD (an owner, or nil with no
  pane), when it wants ROWS (nil: no pane): :stop, :start, :resize or nil."
  [held owner rows]
  (cond (nil? rows) (when (and (some? held) (= owner held)) :stop)
        (nil? held) :start
        (= owner held) :resize))
