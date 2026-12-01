; Tern's gates, measured inside Tern: tern --eval '(load-file "test/bench.clj")'
; Writes EDN to $TERN_BENCH_OUT (default /tmp/tern-bench.edn). With
; TERN_BENCH_TTY=1 it draws to the terminal, so key-to-screen includes
; drawing; run it in a terminal then.
(require '[tern.api :as t] '[tern.main] '[tern.default])
(defn now [] (System/nanoTime))
(defn ms [t0 t1] (/ (- t1 t0) 1e6))
(defn pct [xs p] (let [v (vec (sort xs))] (nth v (min (dec (count v)) (int (* p (count v)))))))
(def tty? (= "1" (System/getenv "TERN_BENCH_TTY")))
(def out (or (System/getenv "TERN_BENCH_OUT") "/tmp/tern-bench.edn"))
(def big "/tmp/tern-100mb.txt")
(when-not (.exists (java.io.File. big))
  (let [line "the quick brown fox jumps over the lazy dog 0123456789 abcdefghijklmnopqrstuvwxyz\n"
        chunk (apply str (repeat 10000 line))]
    (spit big "")
    (dotimes [_ (quot (* 100 1024 1024) (count chunk))] (spit big chunk :append true))))
(when tty? (tern.core/enter-terminal!))
(def t-init (let [t0 (now)] (tern.default/init!) (ms t0 (now))))
(def cfg "/tmp/tern-bench-init.clj")
(spit cfg "(ns user.config (:require [tern.api :as t]))\n(t/bind! :normal \"SPC z z\" \"save-buffer\")\n(t/command! \"hello\" \"Say hello.\" #(t/message \"hello\"))\n(tern.core/ex \"set relativenumber\")\n")
(def t-config (let [t0 (now)] (load-file cfg) (ms t0 (now))))
; Memory with 21 files open, before the key loops add their garbage.
(doseq [i (range 20)]
  (let [p (str "/tmp/tern-bench-" i ".clj")]
    (spit p (apply str (repeat 200 "(defn f [x] (+ x 1))\n")))
    (tern.core/open! p)))
(tern.core/open! "/tmp/tern-bench-small.txt")
(def rss-kb (some->> (slurp "/proc/self/status") (re-find #"VmRSS:\s+(\d+)") second parse-long))
(tern.core/feed-keys "ihello world<Esc>")
(def keys-lat
  (vec (for [i (range 2000)]
         (let [k (tern.core/parse-key (if (even? i) "x" "u"))
               t0 (now)]
           (tern.main/handle-key k)
           (tern.core/redraw)
           (ms t0 (now))))))
(def typing
  (do (tern.core/feed-keys "o")
      (vec (for [i (range 2000)]
             (let [t0 (now)]
               (tern.core/feed (int \a))
               (tern.core/redraw)
               (ms t0 (now)))))))
(tern.core/feed-keys "<Esc>")
; s and S: each key of s, two characters and a label, drawn, with a screen
; full of matches (s a d labels every add on screen; a lands on the first).
(spit "/tmp/tern-bench-jump.clj" (apply str (repeat 400 "(defn add [a b] (+ a b)) (def x (add 1 2))\n")))
(tern.core/open! "/tmp/tern-bench-jump.clj")
(def jump-lat
  (vec (mapcat (fn [_]
                 (tern.core/feed-keys "gg")
                 (tern.core/redraw)
                 (for [k ["s" "a" "d" "a"]]
                   (let [k (tern.core/parse-key k)
                         t0 (now)]
                     (tern.main/handle-key k)
                     (tern.core/redraw)
                     (ms t0 (now)))))
               (range 500))))
(def jump-landed (tern.core/cursor))
; Soft wrap: j and k by visual rows, each drawn, over a 1 MB line of words
; (from its start, middle and end) and prose lines around it.
(spit "/tmp/tern-bench-wrap.txt"
      (str (apply str (repeat 200 "a line of prose that is long enough to wrap twice at eighty columns, or so it seems\n"))
           (apply str (repeat 200000 "word ")) "\n"
           (apply str (repeat 200 "more prose after the long line, wrapping again and again on word boundaries\n"))))
(tern.core/open! "/tmp/tern-bench-wrap.txt")
(t/wrap! true :local)
(def wrap-lat
  (vec (mapcat (fn [start]
                 (tern.core/feed-keys start)
                 (tern.core/redraw)
                 (for [i (range 300)]
                   (let [k (tern.core/parse-key (if (< (mod i 100) 50) "j" "k"))
                         t0 (now)]
                     (tern.main/handle-key k)
                     (tern.core/redraw)
                     (ms t0 (now)))))
               ["gg" "201G" "201G$" "201G500000|" "G"])))
; A runaway hook is stopped by the 50 ms deadline.
(t/add-hook! :bench ::runaway (fn [] (loop [i 0] (recur (inc i)))))
(def t-hook (let [t0 (now)] (t/run-hook :bench) (ms t0 (now))))
(def t-open (let [t0 (now)] (tern.core/open! big) (ms t0 (now))))
(def t-end (let [t0 (now)] (tern.core/feed-keys "G") (ms t0 (now))))
(def t-draw-big (let [t0 (now)] (tern.core/redraw) (ms t0 (now))))
(when tty? (tern.core/leave-terminal!))
(def result {:tty tty?
             :defaults-init-ms t-init
             :config-load-ms t-config
             :open-100mb-ms t-open
             :jump-to-end-of-100mb-ms t-end
             :normal-key-p50-ms (pct keys-lat 0.5) :normal-key-p99-ms (pct keys-lat 0.99)
             :typed-letter-p50-ms (pct typing 0.5) :typed-letter-p99-ms (pct typing 0.99)
             :jump-key-p50-ms (pct jump-lat 0.5) :jump-key-p99-ms (pct jump-lat 0.99) :jump-landed jump-landed
             :wrap-key-p50-ms (pct wrap-lat 0.5) :wrap-key-p99-ms (pct wrap-lat 0.99)
             :runaway-hook-stopped-after-ms t-hook
             :draw-100mb-end-ms t-draw-big
             :rss-mb-with-21-buffers (/ rss-kb 1024.0)})
(spit out (pr-str result))
(println (pr-str result))
