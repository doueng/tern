# Tern

A fast modal text editor for the terminal: Vim keys, a Doom Emacs-style
leader key, and configuration in Clojure.

**Site:** https://doueng.github.io/tern/ covers what it is, why it exists,
how to use it and how it works.

## Install

Tern runs on Linux on 64-bit ARM (aarch64) for now. It needs Zig 0.17.1
(snabb's zig.scm packages it for Guix) and [snabb](https://github.com/doueng/snabb), the Clojure runtime it
embeds.

    git clone https://github.com/doueng/snabb
    git clone https://github.com/doueng/tern
    snabb/deps.sh                      # PCRE2, SQLite and zlib sources, once
    cd tern
    mkdir -p deps && ln -s "$PWD/../snabb" deps/snabb
    zig build -p build --release
    build/tern README.md

With Guix: `guix build -f guix.scm`.

## A taste

    SPC SPC   find a file         SPC /   search the project
    SPC ,     switch buffer       SPC g g version control status (jj)
    SPC e     file tree: edit its lines and :w to rename, move, create, delete
    s         jump: two letters, then a label
    SPC h k   what does this key do?

Your config is `~/.config/tern/init.clj`. Tern reloads it when you save it:

```clojure
(ns user.config (:require [tern.api :as t :refer [defcommand]]))

(t/line-numbers! :relative)
(defcommand insert-date "Insert today's date." []
  (tern.core/insert! (tern.core/cursor) (str (java.time.LocalDate/now))))
(t/bind! :normal "SPC i d" "insert-date" "Insert date")
```

More in docs/init.example.clj.

In a terminal that supports program resume (OSC 7577, such as Rex), Tern
reports `tern --resume FILE`, so after the terminal or the machine restarts
it comes back on the same files at the same places; `:q` clears it
(src/clj/tern/resume.clj). `./check.sh` runs the tests; the timing
gates (microbenchmarks against bench/baseline.json, key latency, open and RSS
budgets, and with COMPARE=1 the race against Neovim and Doom Emacs) are left
out of it, since a loaded machine fails them, and run by hand on a quiet
machine with `./check.sh --perf`.

## Licence

MIT, see LICENSE.
