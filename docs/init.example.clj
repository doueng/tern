; ~/.config/tern/init.clj: Tern loads this at start and again when you save it.
(ns user.config
  (:require [tern.api :as t :refer [defcommand]]))

; Options, as Vim's :set. Line numbers are off until you turn them on:
; :absolute, :relative or :off; SPC t l toggles them in one buffer.
(t/line-numbers! :relative)
(t/ex! "set scrolloff=5")
; Soft wrap at the window edge, on word boundaries, is off; SPC t w toggles
; it in one buffer, and (t/wrap! true) turns it on everywhere.
(t/wrap! false)

; A command: M-x finds it, SPC h f describes it.
(defcommand insert-date "Insert today's date at the cursor." []
  (tern.core/insert! (tern.core/cursor) (str (java.time.LocalDate/now))))

; Keys in Doom notation, for :normal, :visual, :insert, a language
; ({:lang :clojure :mode :normal}) or a buffer ([:buffer "*jj*"]).
(t/bind! :normal "SPC i d" "insert-date" "Insert date")
(t/bind! {:lang :python :mode :normal} "SPC m t" #(t/ex! "!pytest"))
(t/group! "SPC i" "Insert")

; Hooks: :startup, :quit, :buffer-visited, :after-command, :file-changed.
; Each runs with a 50 ms limit, so a mistake cannot hang the editor.
(t/add-hook! :buffer-visited ::greet (fn [b] (when (= :markdown (:lang b)) (t/line-numbers! :off :local) (t/wrap! true :local))))

; bbh's Inbox (SPC i): the thread list's height over the selected thread,
; its mode line included (10 by default).
(tern.mod.bbh/list-rows! 10)

; Faces, as RGB (Doom One by default).
(tern.core/set-face! "comment" 0x7f848e)
