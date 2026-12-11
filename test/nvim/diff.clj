(ns nvim-diff
  "The Vim gate: generated key sequences run in headless Neovim and in
  Tern, compared on lines and cursor (the goal: 99% of 2,000 sequences
  agree).

    bb test/nvim/diff.clj [N] [SEED]      N cases (2000), seed (1)
    TERN=build/tern                       the binary under test
    NVIM_DIFF_MIN=0.95                    the share that must agree (0.99)

  Neovim runs each case fresh (--clean, the options below), so no
  register, search or dot state leaks between cases. Tern runs every case
  in one --batch process. Mismatches go to test/nvim/out/mismatches.edn.
  With no nvim on PATH it exits 2 and writes nothing, so no caller reads
  an earlier run's summary as this one's (check.sh brings nvim through
  test/nvim/manifest.scm)."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]))

(def opts
  "The same options on both sides: Doom-like defaults Tern starts with."
  "set ignorecase smartcase startofline shiftwidth=2 expandtab autoindent nojoinspaces wrapscan nohlsearch noswapfile")

(def vocab
  ["foo bar baz" "  (defn add [a b] (+ a b))" "" "one, two; three." "x = {a: [1, 2], b: \"str\"}"
   "    indented line here" "caf\u00e9 \u00fcber na\u00efve" "42 -7 100 3" "it's \"quoted\" text" "end."
   "alpha_beta gamma-delta" "  if (x) { return y; }" "word" "a b c d e f" "<tag attr='v'>body</tag>"])

(defn gen-text [^java.util.Random r]
  (let [n (+ 2 (.nextInt r 7))]
    (str (str/join "\n" (repeatedly n #(nth vocab (.nextInt r (count vocab))))) "\n")))

(defn pick [^java.util.Random r xs] (nth xs (.nextInt r (count xs))))

(def motions ["h" "j" "k" "l" "w" "b" "e" "W" "B" "E" "ge" "0" "^" "$" "gg" "G" "{" "}" "%" ";" "," "<BS>" "<Space>" "+" "-" "_" "|" "g_"])
(def finds ["f" "t" "F" "T"])
(def chars ["a" "o" "e" " " "," "(" ")" "x" "." "b"])
(def objects ["iw" "aw" "iW" "aW" "i(" "a(" "ib" "ab" "i{" "a{" "i[" "a[" "i\"" "a\"" "i'" "a'" "ip" "ap" "i<" "a<"])
(def ops ["d" "c" "y" ">" "<" "g~" "gu" "gU"])
(def words ["x" "hi" "foo " " " "<CR>" "<BS>" "ab" "(z)" "\u00e9"])

(defn count-prefix [r] (if (< (.nextInt r 10) 2) (str (inc (.nextInt r 3))) ""))

(defn motion [r]
  (if (< (.nextInt r 10) 2)
    (str (pick r finds) (pick r chars))
    (str (count-prefix r) (pick r motions))))

(defn insert-text [r] (str/join (repeatedly (inc (.nextInt r 3)) #(pick r words))))

(defn command [r]
  (case (.nextInt r 22)
    ;; % right after an operator with an f or t motion acts oddly in Neovim
    ;; 0.12 (it deletes from the line's start); 0% avoids that adjacency.
    (0 1 2 3) (let [m (motion r)] (if (= m "%") "0%" m))
    (4 5) (str (count-prefix r) (pick r ops) (if (< (.nextInt r 2) 1) (motion r) (pick r objects)) (if false "" ""))
    6 (let [o (pick r ops)] (str (count-prefix r) o (if (str/starts-with? o "g") (subs o 1) o)))
    7 (str (count-prefix r) (pick r ["x" "X" "D" "J" "gJ" "~" "p" "P" "Y" "u" "<C-r>" "." "<C-a>" "<C-x>"]))
    8 (str (count-prefix r) (pick r ["i" "a" "I" "A" "o" "O" "cl" "cc" "C"]) (insert-text r) "<Esc>")
    9 (str "r" (pick r chars))
    10 (str "v" (motion r) (pick r ["d" "y" "c" "~" "u" "U" ">" "J" "x" "p"]))
    11 (str "V" (motion r) (pick r ["d" "y" ">" "<" "J" "~" "p"]))
    12 (str "\"" (pick r ["a" "b"]) (pick r ["yy" "dd" "yw" "p" "P" "diw"]))
    13 (str "qa" (motion r) (pick r ["x" "ix<Esc>" "dw"]) "q" (pick r ["@a" "2@a" "@@" ""]))
    14 (pick r [":s/o/0/g<CR>" ":%s/a/A/<CR>" ":g/foo/d<CR>" ":2d<CR>" ":m0<CR>" ":t.<CR>" ":%s/\\<\\w/X/g<CR>" ":1,2j<CR>"])
    15 (str "m" (pick r ["a" "b"]) (motion r) (pick r ["`a" "'a" "d`a" "y'a"]))
    16 (str (pick r ["/" "?"]) (pick r ["o" "a" "foo" "e"]) "<CR>" (pick r ["n" "N" "" "dn"]))
    17 (pick r ["*" "#" "*n" "d*"])
    18 (str "<C-v>" (motion r) (motion r) (pick r ["d" "y" "Ix<Esc>" "Ay<Esc>" "c-<Esc>" "r#"]))
    19 (str "R" (insert-text r) "<Esc>")
    20 (str (pick r ["d" "c" "y"]) (pick r ["/" "?"]) (pick r ["o" "a"]) "<CR>" (if (= 1 (.nextInt r 2)) "x<Esc>" ""))
    21 (str "v" (pick r objects) (pick r ["d" "y" "c-<Esc>" "~"]))))

(defn gen-case [r]
  {:text (gen-text r)
   :keys (str/join (repeatedly (+ 1 (.nextInt r 5)) #(command r)))})

(def lua "
local path = _G.arg[1]
local f = io.open(path); local case = vim.json.decode(f:read('*a')); f:close()
vim.api.nvim_win_set_cursor(0, {1, 0})
local keys = vim.api.nvim_replace_termcodes(case.keys, true, false, true)
local ok, err = pcall(vim.api.nvim_feedkeys, keys, 'xt', false)
local m = vim.api.nvim_get_mode().mode
local c = vim.api.nvim_win_get_cursor(0)
local out = io.open(path .. '.out', 'w')
out:write(vim.json.encode({lines = vim.api.nvim_buf_get_lines(0, 0, -1, false), line = c[1], col = c[2], mode = m, err = ok and vim.NIL or tostring(err)}))
out:close()
")

(defn nvim-run [dir i {:keys [text] :as c}]
  (let [f (str (fs/path dir (str "case" i ".txt")))
        j (str (fs/path dir (str "case" i ".json")))]
    (spit f text)
    (spit j (json/generate-string c))
    (p/shell {:out :string :err :string :continue true :timeout 20000}
             "nvim" "--clean" "--noplugin" "--headless" "-n" "-i" "NONE" "--cmd" opts f
             "-l" (str (fs/path dir "run.lua")) j)
    (let [o (str j ".out")]
      (if (fs/exists? o) (json/parse-string (slurp o) true) {:error "nvim gave nothing"}))))

(defn tern-run [tern cases]
  (let [in (str/join "\n" (map json/generate-string cases))
        r (p/shell {:in in :out :string :err :string :continue true} tern "--batch" opts)]
    (when-not (zero? (:exit r)) (binding [*out* *err*] (println "tern --batch failed:" (:err r))))
    (mapv #(json/parse-string % true) (str/split-lines (:out r)))))

(defn same? [n t]
  (and (= (:lines n) (:lines t)) (= (:line n) (:line t)) (= (:col n) (:col t))))

(defn -main [& [n seed]]
  (when-not (fs/which "nvim")
    (binding [*out* *err*] (println "FAIL: no nvim on PATH (guix shell -m test/nvim/manifest.scm)"))
    (System/exit 2))
  (let [n (parse-long (or n "2000"))
        seed (parse-long (or seed "1"))
        r (java.util.Random. seed)
        cases (vec (repeatedly n #(gen-case r)))
        dir (str (fs/create-temp-dir {:prefix "tern-nvim"}))
        _ (spit (str (fs/path dir "run.lua")) lua)
        tern (or (System/getenv "TERN") "build/tern")
        t0 (System/nanoTime)
        nv (vec (pmap (fn [[i c]] (nvim-run dir i c)) (map-indexed vector cases)))
        t1 (System/nanoTime)
        tr (tern-run tern cases)
        t2 (System/nanoTime)
        results (map vector cases nv tr)
        bad (vec (keep (fn [[c nvr tr]] (when-not (same? nvr tr) {:case c :nvim (dissoc nvr :err) :tern tr})) results))
        ok (- n (count bad))
        out-dir "test/nvim/out"]
    (fs/create-dirs out-dir)
    (let [sort-maps (fn [x] (walk/postwalk #(if (map? %) (into (sorted-map) %) %) x))]
      (spit (str out-dir "/mismatches.edn") (with-out-str (doseq [b bad] (prn (sort-maps b))))))
    (println (format "nvim diff: %d of %d agree (%.2f%%), seed %d; nvim %.1f s, tern %.3f s"
                     ok n (* 100.0 (/ ok n)) seed (/ (- t1 t0) 1e9) (/ (- t2 t1) 1e9)))
    (fs/delete-tree dir)
    (spit (str out-dir "/summary.edn") (pr-str {:agree ok :total n :seed seed}))
    (System/exit (if (>= (/ ok n) (parse-double (or (System/getenv "NVIM_DIFF_MIN") "0.99"))) 0 1))))

(apply -main *command-line-args*)
