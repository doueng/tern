(ns tern.mod.lisp
  "Lisp buffers: structural editing keys, as vim-sexp's mappings for
  regular people (the keys Doom users of lispyville know: >) <) >( <(),
  plus M-r raise, M-s splice and the wrap and drag keys. Parinfer itself
  runs in Zig after every edit (src/lisp)."
  (:require [tern.api :as t]))

(def lisps [:clojure :scheme :elisp])

(defn init! []
  (doseq [[n doc] (partition 2 (tern.core/sexp-commands))]
    (t/command! n doc #(tern.core/sexp n) :module "tern.mod.lisp"))
  (doseq [l lisps
          [ks cmd] [["> )" "sexp-slurp-forward"] ["< )" "sexp-barf-forward"]
                    ["< (" "sexp-slurp-backward"] ["> (" "sexp-barf-backward"]
                    ["M-r" "sexp-raise"] ["M-s" "sexp-splice"]
                    ["SPC m w (" "sexp-wrap-round"] ["SPC m w [" "sexp-wrap-square"] ["SPC m w {" "sexp-wrap-curly"]
                    ["M-l" "sexp-drag-forward"] ["M-h" "sexp-drag-backward"]
                    ["SPC m s" "sexp-split"] ["SPC m j" "sexp-join"] ["SPC m r" "sexp-raise"]
                    ["SPC m @" "sexp-splice"]]]
    (t/bind! {:lang l :mode :normal} ks cmd))
  (t/group! "SPC m w" "Wrap"))

(t/module! :lisp "Structural editing keys for Clojure, Scheme and Emacs Lisp." init!)
