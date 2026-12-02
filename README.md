# Tern

A Doom-style modal editor: a Zig core (persistent piece tree, a Vim engine
checked against headless Neovim, parinfer, line lexers, a damage-tracked
terminal renderer) with fastbb embedded in the same process, so keymaps,
commands, modules and your config are Clojure (T252).

    docs/design.html       the design: why a piece tree, zero copy, the plan
    docs/decisions.html    every decision taken while building it, and when to revisit it
    docs/explained.html    how Tern works, from the ground up

## Build and run

    ln -s ~/path/to/fastbb deps/fastbb      # the checkout with the embed hook
    guix shell zig@0.15 -- zig build -p build --release -Dstrip=true
    build/tern FILE...
    guix build -f guix.scm                  # the package, bin/tern

`zig build test` runs the unit, model and parinfer tests (parinfer.js's
154 cases). `bb test/nvim/diff.clj 2000 7` is the Neovim differential
gate; `build/tern --eval '(load-file "test/bench.clj")'` measures the
other gates (TERN_BENCH_TTY=1 in a terminal includes drawing).
`TERN_AS_FBB=1 build/tern` is fastbb's command line, so fastbb's corpus
runs against Tern's binary. specs/quint holds Quint specs of the modes
and the undo tree; `test/bombadil/run.sh 60` sends Bombadil's random keys
at rel/tern; `python3 -I test/compare.py FILE rel/tern` times Tern
against Neovim and Doom Emacs. `python3 -I test/screen.py wrap rel/tern` reads Tern's screen
through a pty. `./check.sh` runs all of these but the
comparison, which `COMPARE=1 ./check.sh` adds.

## Using it

Vim keys everywhere. SPC opens the leader (read from
~/guix/desktop/configs/keybindings/leader.edn, else Doom's defaults);
pause and which-key shows what follows. M-x or SPC : runs any command;
SPC h k, SPC h f, SPC h v and SPC h m describe keys, commands, options and
modules. C-h C-j C-k C-l move between windows and on into Rex panes and
Hyprland windows at the edge.

    SPC SPC / SPC p f   find a file in the project (fd)     SPC f r  recent files
    SPC ,  / SPC b b    switch buffer                       SPC s b  jump to a line
    SPC /  / SPC s p    search the project (rg)             SPC p p  switch project
    SPC g g             jj status (r d n c s u D RET q)     SPC g d/l/b  diff, log, annotate
    SPC c d/D/r/a/f/x   LSP definition, references, rename, code action, format, diagnostics
    SPC c X / SPC c k   every open file's diagnostics / the documentation in *hover*
    K, gd, gr, C-SPC    hover at the cursor, definition, references, completion popup (C-n C-p TAB)
    (  in Insert mode   the call's signature, in the echo area
    s / S               jump: two characters, then a home-row label (avy, below / above)
    SPC o t / SPC o g   a shell or jjui in a Rex pane       SPC i  bbh Inbox
    > ) < ) > ( < (     slurp and barf in Lisp buffers; M-r raise, M-s splice, M-h M-l drag

Org files (tern.mod.org, T262) take Doom's and evil-org's keys:

    TAB / S-TAB         cycle the heading (folded, children, subtree) / the file (overview, contents, all)
    za zc zo zR zM      fold here, close, open, open all, show only the top headings
    gj gk gh gl ]h [h   next and previous heading at this level, parent, first child, next and previous
    M-h M-l, << >>      promote and demote (an item: outdent and indent; a table: move the column)
    M-j M-k             move the subtree, item or table row; M-RET a new heading or item below
    S-<right> SPC m t   next TODO keyword / choose one; SPC m x ticks a checkbox; RET does what fits
    TAB in a table      align and go to the next field (S-TAB back, RET in Insert: next row); SPC m b table edits
    RET / gx            follow a link: URLs in the browser, files (::line, ::*heading) in Tern, id:, *heading
    SPC m e / SPC m v   export (make, pandoc or Emacs in batch) / preview in Chrome

Links show their description except on the cursor's line, and tables align
as org-table-align does, so files stay byte-identical with what Emacs
writes. test/org/org_test.clj and org.zig's property tests check that.

Parinfer runs after every edit in Clojure, Scheme and Emacs Lisp buffers
(SPC t p toggles it). Changed files are saved after 5 s (Doom's
auto-save-visited) and the cursor's place in each file is remembered.
Line numbers are off: SPC t l cycles this buffer's (absolute, relative,
off), SPC t L every buffer's, and (t/line-numbers! :relative) in init.clj
turns them on everywhere. Long lines run past the window's edge: SPC t w
wraps this buffer's at word boundaries (Doom's visual-line-mode), and j and
k then move by visual rows; SPC t W, or (t/wrap! true) in init.clj, wraps
every buffer's. Wrapping only changes the display, never the file.

SPC i opens bbh's Inbox: the thread list on top, 10 rows, and the selected
thread under it in the rest. Any move in the list (j, k, gg, a search)
shows the thread it lands on, and the list scrolls to keep it in view; o or
TAB switches between the two, and the Inbox's keys work in both.
(tern.mod.bbh/list-rows! 14) in init.clj sets the list's height.

## Other programs

Each Tern listens on a loopback port named in `$XDG_RUNTIME_DIR/tern/PID.edn`
(`:control`, beside `:rex-block`, the Rex pane it runs in). One EDN map per
line lists its windows, buffers and views or shows one (src/clj/tern/control.clj);
Cmd+F's window chooser in ~/guix uses it to reach inside Tern, and bbh's
module offers its Inbox, Router, Docs, Images and Worker views there. Work a
request needs runs on the main loop, which `tern.core/wake!` (and so
`t/post!`) wakes at once. `test/control.clj` checks it.

## Config

~/.config/tern/init.clj is loaded at start and again whenever it changes.
See docs/init.example.clj.
