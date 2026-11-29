;; Tern for Guix: guix build -f guix.scm builds bin/tern from this checkout
;; and the fastbb checkout deps/fastbb points at (the one with the embed
;; hook, change xkyrwpys). A static aarch64 musl binary for baseline
;; aarch64 (the build runs it to dump its image, and the offload builder
;; is not an M1, so -Dcpu=apple_m1 would fault there), with
;; PCRE2, SQLite and zlib's compressor compiled in from Guix's sources, as fastbb's own
;; guix.scm does. Installing it puts tern on PATH and changes nothing
;; else: no EDITOR, no keybinding, no service.
(use-modules (guix packages)
             (guix gexp)
             (guix build-system zig)
             ((guix licenses) #:prefix license:)
             (gnu packages pcre)
             (gnu packages sqlite)
             (gnu packages compression)
             (gnu packages zig)
             (ice-9 match))

(define %source-dir (dirname (current-filename)))
;; fastbb: deps/fastbb when the checkout links one (a workspace), else
;; FASTBB_DIR, else the fastbb checkout beside this one in the owner's
;; ~/projects (not HOME: Guix Home evaluates this under sudo).
(define %fastbb-dir
  (canonicalize-path
   (let ((linked (string-append %source-dir "/deps/fastbb")))
     (cond ((file-exists? linked) linked)
           ((getenv "FASTBB_DIR") => identity)
           (else (string-append (passwd:dir (getpwuid (stat:uid (stat %source-dir))))
                                "/projects/fastbb"))))))

(define (source-file? file stat)
  (not (member (basename file) '(".zig-cache" "zig-out" "build" "rel" "deps" "results" ".jj" ".git"))))

(define-public tern
  (package
    (name "tern")
    (version "0.1.0")
    (source (local-file %source-dir "tern-checkout" #:recursive? #t #:select? source-file?))
    (build-system zig-build-system)
    (arguments
     (list
      #:zig zig-0.15
      #:zig-build-target "aarch64-linux-musl"
      #:zig-release-type "safe"
      #:install-source? #f
      #:zig-build-flags
      #~(list "-Dstrip=true" "-Dpcre2=/tmp/pcre2-src/pcre2-10.47" "-Dsqlite=/tmp/sqlite-src" "-Dzlib=/tmp/zlib-src")
      #:zig-test-flags
      #~(list "-Dpcre2=/tmp/pcre2-src/pcre2-10.47" "-Dsqlite=/tmp/sqlite-src" "-Dzlib=/tmp/zlib-src")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'add-fastbb
            (lambda _
              (mkdir-p "deps")
              (copy-recursively #$(local-file %fastbb-dir "fastbb-checkout" #:recursive? #t
                                              #:select? source-file?)
                                "deps/fastbb")))
          (add-after 'unpack 'unpack-pcre2
            (lambda _
              (mkdir-p "/tmp/pcre2-src")
              (invoke "tar" "xf" #$(package-source pcre2) "-C" "/tmp/pcre2-src")))
          (add-after 'unpack 'unpack-zlib
            (lambda _
              (mkdir-p "/tmp/zlib-src")
              (invoke "tar" "xf" #$(package-source zlib) "-C" "/tmp/zlib-src" "--strip-components=1")))
          (add-after 'unpack 'unpack-sqlite
            (lambda _
              (mkdir-p "/tmp/sqlite-src")
              (invoke "tar" "xf" #$(package-source sqlite-next) "-C" "/tmp/sqlite-src" "--strip-components=1")))
          (add-after 'configure 'use-zig-musl
            (lambda _ (unsetenv "ZIG_LIBC")))
          ;; The core image is appended to the binary; strip would cut it off.
          (delete 'strip)
          (add-after 'install 'move-to-bin
            (lambda _
              (mkdir-p (string-append #$output "/bin"))
              (rename-file (string-append #$output "/tern")
                           (string-append #$output "/bin/tern")))))))
    (supported-systems '("aarch64-linux"))
    (home-page "https://github.com/doueng/tern")
    (synopsis "Doom-style modal editor in Zig, configured in Clojure on an embedded fastbb")
    (description
     "Tern is a terminal text editor: a persistent piece tree, a Vim engine
checked against Neovim, parinfer and structural editing for Lisps, and a
Clojure layer (leader keys, which-key, M-x, describe, modules, live config
reload, jj, LSP, Rex panes, a bbh bridge) running on fastbb in the same
process.")
    (license license:epl1.0)))

tern
