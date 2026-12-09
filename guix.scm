;; Tern for Guix: guix build -f guix.scm builds bin/tern from this checkout
;; and a snabb checkout (one with its embed hook, snabb.embed). A static aarch64 musl binary for baseline
;; aarch64 (the build runs it to dump its image, and the offload builder
;; is not an Apple M1, so -Dcpu=apple_m1 would fault there), with
;; PCRE2, SQLite and zlib's compressor compiled in from Guix's sources, as snabb's own
;; guix.scm does. Installing it puts tern on PATH and changes nothing
;; else: no EDITOR, no keybinding, no service.
(use-modules (guix packages)
             (guix gexp)
             (guix git-download)
             (guix build-system zig)
             ((guix licenses) #:prefix license:)
             (gnu packages pcre)
             (gnu packages sqlite)
             (gnu packages compression)
             (ice-9 match))

(define %source-dir (dirname (current-filename)))
;; snabb: deps/snabb when the checkout links one, else SNABB_DIR,
;; else a snabb checkout beside this one (../snabb).
(define %snabb-dir
  (canonicalize-path
   (let ((linked (string-append %source-dir "/deps/snabb")))
     (cond ((file-exists? linked) linked)
           ((getenv "SNABB_DIR") => identity)
           (else (string-append (dirname %source-dir) "/snabb"))))))

;; Zig 0.17.1, which Guix does not package yet: snabb's zig.scm, and its
;; build runner compiled once (snabb's zig-cache.scm).
(define zig-0.17 (primitive-load (string-append %snabb-dir "/zig.scm")))
(define zig-cache (primitive-load (string-append %snabb-dir "/zig-cache.scm")))

;; virke (github.com/doueng/virke), the Zig modules Tern shares with snabb, segel and skal,
;; at the commit build.zig.zon pins: its source under src/zig, where
;; zig-build-system's unpack-dependencies finds it and points build.zig.zon
;; at the store copy. virke's own guix.scm runs its tests.
(define virke
  (let ((commit "c6329026d0fa8f0aec6c1a96422534fced71a9c0"))
    (package
      (name "virke")
      (version "0.3.0")
      (source (origin
                (method git-fetch)
                (uri (git-reference (url "https://github.com/doueng/virke") (commit commit)))
                (file-name (git-file-name name version))
                (sha256 (base32 "0c1g5ijabd73pvpbvi5d94pvwwwpr2nhc1jcxs18gr805bkj1pcr"))))
      (build-system zig-build-system)
      (arguments (list #:zig zig-0.17 #:skip-build? #t #:tests? #f))
      (home-page "https://github.com/doueng/virke")
      (synopsis "Zig modules shared by snabb, Tern, segel and skal")
      (description "virke's source, for zig-build-system.")
      (license license:expat))))

;; What the build reads from a checkout, and nothing else, so a commit to
;; the docs, tests, specs or spikes rebuilds nothing.
(define (checkout-files dir names)
  (lambda (file stat)
    (or (string=? file dir)
        (let ((rel (string-drop file (+ 1 (string-length dir)))))
          (and (member (car (string-split rel #\/)) names)
               (not (member (basename file) '(".zig-cache" "zig-out"))))))))

(define source-file?
  (checkout-files %source-dir '("build.zig" "build.zig.zon" "src" "LICENSE")))
(define snabb-file?
  (checkout-files %snabb-dir '("build.zig" "build.zig.zon" "runtime" "LICENSE")))

;; PCRE2, SQLite and zlib, compiled once for Tern's target (snabb's cdeps.scm).
(define snabb-cdeps
  ((primitive-load (string-append %snabb-dir "/cdeps.scm")) virke '()))

(define-public tern
  (package
    (name "tern")
    (version "0.1.0")
    (source (local-file %source-dir "tern-checkout" #:recursive? #t #:select? source-file?))
    (build-system zig-build-system)
    (arguments
     (list
      #:zig zig-0.17
      #:zig-build-target "aarch64-linux-musl"
      #:zig-release-type "safe"
      #:install-source? #f
      #:zig-build-flags
      #~(list "-Dstrip=true" "-Dpcre2=/tmp/pcre2-src/pcre2-10.47" "-Dsqlite=/tmp/sqlite-src" "-Dzlib=/tmp/zlib-src"
              (string-append "-Dcdeps=" #$(file-append snabb-cdeps "/lib/libsnabbc.a")))
      ;; check.sh runs zig build test, and more, before a commit lands.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'add-snabb
            (lambda _
              (mkdir-p "deps")
              (copy-recursively #$(local-file %snabb-dir "snabb-checkout" #:recursive? #t
                                              #:select? snabb-file?)
                                "deps/snabb")))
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
          (add-after 'configure 'warm-zig-cache
            (lambda _
              (copy-recursively #$zig-cache "/tmp/zig-cache" #:log (%make-void-port "w"))
              (for-each make-file-writable (find-files "/tmp/zig-cache" #:directories? #t))))
          ;; The core image is appended to the binary; strip would cut it off.
          (delete 'strip)
          ;; patch-shebangs follows the install in both zig-build-systems:
          ;; 'install until Guix merged it into 'build+install (3 Nov 2026).
          (add-before 'patch-shebangs 'move-to-bin
            (lambda _
              (mkdir-p (string-append #$output "/bin"))
              (rename-file (string-append #$output "/tern")
                           (string-append #$output "/bin/tern")))))))
    (native-inputs (list virke))
    (supported-systems '("aarch64-linux"))
    (home-page "https://github.com/doueng/tern")
    (synopsis "Doom-style modal editor in Zig, configured in Clojure on an embedded snabb")
    (description
     "Tern is a terminal text editor: a persistent piece tree, a Vim engine
checked against Neovim, parinfer and structural editing for Lisps, and a
Clojure layer (leader keys, which-key, M-x, describe, modules, live config
reload, jj, LSP, Org) running on snabb in the same process.")
    (license license:expat)))

tern
