;; A file's name in Tern drawn as GNU ls draws it (tern.lscolors): the
;; colour an SGR code names, as a Tern face for the 16 palette colours, so
;; the theme (Doom One, or the design tokens) picks the shade as a
;; terminal's palette does for ls, and as RGB for 256 and true colours.
(ns tern.filecolor
  (:require [tern.lscolors :as ls]))

(def palette-faces
  "The Tern face each terminal palette colour (0..15) draws in. Black
  shows as comment: a dark theme hides black text, as ls's black
  needs the background the paint leaves out."
  ["comment" "err" "string" "type_" "keyword" "def" "builtin" "text"
   "comment" "err" "string" "type_" "keyword" "def" "builtin" "text"])

(defn- cube [n] (if (zero? n) 0 (+ 55 (* 40 n))))

(defn index-rgb
  "The RGB of xterm's 256-colour index n (16..255)."
  [n]
  (if (>= n 232)
    (let [g (+ 8 (* 10 (- n 232)))] (+ (* g 65536) (* g 256) g))
    (let [n (- n 16)] (+ (* 65536 (cube (quot n 36))) (* 256 (cube (mod (quot n 6) 6))) (cube (mod n 6))))))

(defn color
  "An SGR code as [colour bold?] for set-paints! and popup!, nil when it
  sets no foreground and no bold."
  [code]
  (let [{:keys [fg bold? dim?]} (ls/style code)
        c (cond (int? fg) (palette-faces fg)
                (and (vector? fg) (= :index (first fg))) (let [n (second fg)] (if (< n 16) (palette-faces n) (index-rgb n)))
                (vector? fg) (let [[_ r g b] fg] (+ (* 65536 r) (* 256 g) b))
                dim? "comment"
                bold? "text")]
    (when c [c (boolean bold?)])))

(defn of-file
  "[colour bold?] for the file at path, shown as name; nil for no colour
  or no file."
  ([path name] (of-file (ls/table) path name))
  ([tbl path name]
   (some->> (ls/entry path name) (ls/code tbl) color)))
