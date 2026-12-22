(ns tern.default
  "Doom's defaults as Tern commands and keys: the leader (read from
  leader.edn when there is one), which-key groups, M-x, describe, files,
  buffers, windows, projects, search, auto-save, save-place, and the
  modules."
  (:require [clojure.string :as str]
            [clojure.edn :as edn]
            [tern.api :as t :refer [defcommand]]
            [tern.reload]
            [tern.lscolors]
            [tern.filecolor]))

(defn state-dir []
  (let [d (str (or (System/getenv "XDG_STATE_HOME") (str (System/getenv "HOME") "/.local/state")) "/tern")]
    (.mkdirs (java.io.File. d))
    d))

(defn- read-state [file default]
  (let [f (java.io.File. (str (state-dir) "/" file))]
    (if (.exists f) (try (edn/read-string (slurp f)) (catch Throwable _ default)) default)))

(defn- write-state! [file v] (spit (str (state-dir) "/" file) (pr-str v)))

;; M-x and describe.

(defcommand execute-command "Run a command by name (M-x)." []
  (when-let [c (t/select "M-x " (keys @t/commands)
                         :display (fn [n] (str n "  " (first (str/split-lines (or (:doc (get @t/commands n)) ""))))))]
    (t/run-command c)))

(defn- bindings-of [cmd]
  (for [[m km] @t/keymaps [ks target] km :when (= target cmd)]
    (str (t/key-names ks) "  (" (if (keyword? m) (name m) (str/join " " (map str m))) ")")))

(defn describe-command* [n]
  (let [{:keys [doc module]} (get @t/commands n)]
    (t/show-text! "*Help*" (str n "\n\n" doc "\n\nDefined in " module ".\n\nKeys:\n  "
                                (str/join "\n  " (or (seq (bindings-of n)) ["none"])) "\n"))))

(defcommand describe-command "Show a command's documentation and keys." []
  (when-let [c (t/select "Describe command: " (keys @t/commands))]
    (describe-command* c)))

(defcommand describe-key "Read a key sequence and show what it runs." []
  (loop [ks []]
    (tern.core/popup! (str "Describe key: " (t/key-names ks)) [] nil false)
    (tern.core/redraw)
    (let [k (tern.core/read-key -1)
          ks (conj ks k)
          {:keys [exact prefix?]} ((resolve 'tern.main/lookup) ks)]
      (cond prefix? (recur ks)
            :else (do (tern.core/popup! nil [] nil false)
                      (cond (string? exact) (if (get @t/commands exact) (describe-command* exact) (t/message (t/key-names ks) "runs" exact))
                            exact (t/message (t/key-names ks) "runs a function")
                            :else (t/message (t/key-names ks) "is the Vim engine's")))))))

(defcommand describe-variable "Show an option's value." []
  (let [opts ["number" "relativenumber" "ignorecase" "smartcase" "hlsearch" "incsearch" "expandtab" "shiftwidth" "tabstop" "autoindent" "scrolloff" "cursorline" "list" "parinfer" "clipboard" "wrapscan" "signcolumn"]]
    (when-let [o (t/select "Describe option: " opts)]
      (t/message o "=" (pr-str (tern.core/option o)) "  (:set" (str o "!") "toggles, :set" (str o "=N") "sets)"))))

(defcommand messages "SPC h e, :messages: the messages the echo line showed, newest last; errors marked E." []
  (let [log @t/message-log
        fmt (java.time.format.DateTimeFormatter/ofPattern "HH:mm:ss")
        at #(.format fmt (java.time.LocalDateTime/ofInstant (java.time.Instant/ofEpochMilli %) (java.time.ZoneId/systemDefault)))]
    (t/show-text! "*messages*" (if (empty? log)
                                  "no messages yet"
                                  (str/join "\n" (for [{:keys [text error] t :at} log] (str (at t) (if error " E " "   ") text)))))
    (t/keys! "G")))

(defcommand describe-module "Show the modules and which are on." []
  (t/show-text! "*Help*" (str/join "\n" (for [[k {:keys [doc]}] @t/module-table]
                                            (str (if (@t/enabled k) "[x] " "[ ] ") (name k) "  " doc)))))

(defcommand reload-config "SPC h r r: load ~/.config/tern/init.clj again, here and in every other running Tern. A config that fails keeps the one before it." []
  (tern.reload/load-config! :key)
  (tern.reload/request! :reload))

(defcommand restart "SPC q r: restart Tern on the build installed now, in place, reopening its files at their cursors (Doom's restart-and-restore). Saves files first; refuses while a buffer without a file has typed text." []
  (tern.reload/restart!))

(defcommand open-config "Open ~/.config/tern/init.clj." []
  (let [d (tern.reload/config-dir)]
    (.mkdirs (java.io.File. d))
    (tern.core/open! (str d "/init.clj"))))

;; Files and buffers.

(defonce recent (atom nil))

(defn- remember-file! [p]
  (when (and p (not (str/starts-with? p "/tmp/")))
    (swap! recent (fn [r] (vec (take 200 (distinct (cons p (or r (read-state "recent.edn" []))))))))
    (write-state! "recent.edn" @recent)
    (let [root (t/project-root (.getParent (java.io.File. p)))
          ps (read-state "projects.edn" [])]
      (when-not (= root (first ps))
        (write-state! "projects.edn" (vec (take 50 (distinct (cons root ps)))))))))

(defn file-paint
  "A :paint for t/select over paths, path-of making each one a file
  name: its colour in GNU ls, read from LS_COLORS once per picker."
  [path-of]
  (let [tbl (tern.lscolors/table)]
    (fn [p] (let [f (path-of p)] (tern.filecolor/of-file tbl f (.getName (java.io.File. ^String f)))))))

(defn find-file-in [root]
  (let [{:keys [out exit]} (t/sh root "fd" "--type" "f" "--hidden" "--exclude" ".git" "--exclude" ".jj" "--color" "never")
        files (if (zero? exit)
                (str/split-lines out)
                (:out (t/sh root "find" "." "-type" "f" "-not" "-path" "*/.git/*")))]
    (when-let [f (t/select (str "Find file (" (.getName (java.io.File. root)) "): ") (remove str/blank? (if (string? files) (str/split-lines files) files))
                           :paint (file-paint #(str root "/" %)))]
      (tern.core/open! (str root "/" (str/replace f #"^\./" ""))))))

(defcommand project-find-file "Find a file in this project (fd)." []
  (find-file-in (t/project-root)))

(defcommand find-file "Open a file by path, from this buffer's directory." []
  (let [dir (or (some-> (t/buffer-path) java.io.File. .getParent) (tern.core/cwd))]
    (when-let [p (t/read-line* "Find file: " (str dir "/"))]
      (tern.core/open! p))))

(defcommand recent-files "Open a recently visited file." []
  (when-let [f (t/select "Recent: " (or @recent (read-state "recent.edn" [])) :paint (file-paint identity))]
    (tern.core/open! f)))

(defcommand switch-project "Switch to a known project and find a file in it." []
  (when-let [p (t/select "Project: " (read-state "projects.edn" []) :paint (file-paint identity))]
    (find-file-in p)))

(defcommand switch-buffer "Choose a buffer." []
  (let [cur (:handle (t/buffer))
        bs (sort-by #(if (= cur (:handle %)) 1 0) (tern.core/buffers))]
    (when-let [b (t/select "Buffer: " bs :display (fn [b] (str (:name b) (when (:dirty b) " ●") "  " (or (:path b) ""))))]
      (tern.core/show-buffer! (:handle b)))))

(defcommand save-buffer "Write this buffer." [] (t/ex! "w"))
(defcommand save-all "Write every changed buffer." [] (t/ex! "wa"))
(defcommand kill-buffer "Close this buffer." [] (t/ex! "bd"))
(defcommand next-buffer "The next buffer." [] (t/ex! "bn"))
(defcommand previous-buffer "The previous buffer." [] (t/ex! "bp"))
(defcommand last-buffer "The buffer shown before this one." [] (t/ex! "b#"))
(defcommand quit "Quit, asking about unsaved buffers." [] (t/ex! "qa"))
(defcommand quit-force "Quit without saving." [] (t/ex! "qa!"))

(defcommand search-buffer "Jump to a line of this buffer by matching (consult-line)." []
  (let [n (tern.core/line-count)
        lines (vec (for [i (range (min n 200000))] [i (tern.core/line-text i)]))
        start (tern.core/cursor)]
    (if-let [[i _] (t/select "Line: " lines
                             :display (fn [[i s]] (str (inc i) ": " s))
                             :preview (fn [[i _]] (tern.core/set-cursor! (tern.core/pos i 0))))]
      (tern.core/set-cursor! (tern.core/pos i 0))
      (tern.core/set-cursor! start))))

(defn grep-in [root q]
  (let [{:keys [out]} (t/sh root "rg" "--vimgrep" "--smart-case" "--max-count" "200" "--max-columns" "300" "--" q)
        hits (vec (keep (fn [l] (when-let [[_ f ln col s] (re-matches #"([^:]+):(\d+):(\d+):(.*)" l)]
                                  {:file f :line (dec (parse-long ln)) :col (dec (parse-long col)) :text s}))
                        (str/split-lines (or out ""))))]
    (if (empty? hits)
      (t/message "no matches for" q)
      (when-let [h (t/select (str "rg " q ": ") hits :display (fn [h] (str (:file h) ":" (inc (:line h)) ": " (str/trim (:text h)))))]
        (tern.core/open! (str root "/" (:file h)))
        (tern.core/set-cursor! (tern.core/pos (:line h) (:col h)))))))

(defcommand search-project "Search the project with ripgrep." []
  (when-let [q (or t/*args* (t/read-line* "Search project: "))]
    (when-not (str/blank? q) (grep-in (t/project-root) q))))

(defcommand search-project-at-point "Search the project for the word at the cursor." []
  (tern.core/feed-keys "\"zyiw")
  (grep-in (t/project-root) (tern.core/register "z")))

(defcommand search-directory "Search this file's directory." []
  (when-let [q (t/read-line* "Search directory: ")]
    (grep-in (or (some-> (t/buffer-path) java.io.File. .getParent) (tern.core/cwd)) q)))

;; Windows: inside Tern first, then Kaj panes and segel windows at the
;; edge, through keyleader when it is installed.

;; Insert/Replace state is the buffer's, as in evil: C-k from a box you type in
;; leaves Insert there, and C-j back returns to the mode and cursor you left.
(defonce left-in-insert (atom {}))

(defn- prune-left-in-insert!
  "Drop handles of closed buffers so left-in-insert stays bounded."
  []
  (let [live (into #{} (map :handle) (tern.core/buffers))]
    (swap! left-in-insert (fn [m] (into {} (filter (fn [[h _]] (live h))) m)))))

(defn- resume-insert!
  "Back in Insert or Replace at the cursor this buffer had when focus left it."
  []
  (let [h (:handle (t/buffer))]
    (when-let [{:keys [cursor mode]} (get @left-in-insert h)]
      (swap! left-in-insert dissoc h)
      (when-not (= mode (tern.core/mode))
        (tern.core/feed-keys (if (= mode :replace) "R" "i"))
        (tern.core/set-cursor! (min cursor (tern.core/buf-len)))))))

(defn keyleader
  "The desktop's keyleader, which Tern's window keys fall through to at its
  edge: TERN_KEYLEADER, where empty turns it off (check.sh, so no test moves
  your windows or raises a notification), else ~/.local/bin/keyleader; nil when
  there is none."
  []
  (let [p (or (System/getenv "TERN_KEYLEADER") (str (System/getenv "HOME") "/.local/bin/keyleader"))]
    (when (and (seq p) (.exists (java.io.File. ^String p))) p)))

(defn switch-window!
  "Runs GO, which moves the focus to another window: the buffer left keeps
  its Insert or Replace, and the one arrived at gets back its own."
  [go]
  (let [m (tern.core/mode)]
    (prune-left-in-insert!)
    ;; <C-w> in Insert/Replace edits the buffer: leave it first.
    ;; Leaving a buffer in Normal/Visual clears any stale saved Insert/Replace state.
    (if (#{:insert :replace} m)
      (do (swap! left-in-insert assoc (:handle (t/buffer)) {:cursor (tern.core/cursor) :mode m})
          (tern.core/feed-keys "<Esc>"))
      (swap! left-in-insert dissoc (:handle (t/buffer))))
    (go)
    (resume-insert!)))

(defn navigate [dir]
  (let [before (tern.core/window)
        cmd ({"left" "h" "down" "j" "up" "k" "right" "l"} dir)
        n-before (count (tern.core/buffers))]
    (switch-window! #(tern.core/feed-keys (str "<C-w>" cmd)))
    (when (= before (tern.core/window))
      (when-let [kl (keyleader)]
        (future (try (t/sh "/" kl "nav" dir "from Tern edge") (catch Throwable _ nil)))))
    n-before))

(doseq [d ["left" "down" "up" "right"]]
  (t/command! (str "focus-" d) (str "Focus the window " d ", falling through to Kaj panes and segel windows.") #(navigate d)))

(defcommand split-below "Split the window, the new one below." [] (t/ex! "split"))
(defcommand split-right "Split the window, the new one right." [] (t/ex! "vsplit"))
(defcommand close-window "Close this window." [] (t/ex! "close"))
(defcommand only-window "Keep only this window (maximize)." [] (t/ex! "only"))
(defcommand next-window "The next window." [] (tern.core/feed-keys "<C-w>w"))
(defcommand balance-windows "Make the windows the same size (they always are)." [] (t/message "windows split evenly"))

;; Line numbers start off. SPC t l cycles this
;; buffer's, as Doom's doom/toggle-line-numbers does; the -global command
;; and (t/line-numbers! ...) in init.clj set the default for every buffer.

(def ^:private next-numbers {:off :absolute :absolute :relative :relative :off})

(defcommand toggle-line-numbers "This buffer's line numbers: absolute, relative, off." []
  (let [m (next-numbers (:line-numbers (t/buffer)))]
    (t/line-numbers! m :local)
    (t/message "line numbers here:" (name m))))

(defcommand toggle-line-numbers-global "Every buffer's line numbers: absolute, relative, off." []
  (let [now (cond (tern.core/option "relativenumber") :relative (tern.core/option "number") :absolute :else :off)
        m (next-numbers now)]
    (t/line-numbers! m)
    (t/message "line numbers everywhere:" (name m) "(buffers with their own keep it)")))

;; Soft wrap starts off. SPC t w toggles this
;; buffer's, as Doom's visual-line-mode; the -global command and
;; (t/wrap! true) in init.clj set the default for every buffer.

(defcommand toggle-wrap "Soft-wrap this buffer's lines at the window edge (visual-line-mode)." []
  (let [on (not (:wrap (t/buffer)))]
    (t/wrap! on :local)
    (t/message "wrap here:" (if on "on" "off"))))

(defcommand toggle-wrap-global "Soft-wrap every buffer's lines at the window edge." []
  (let [on (not (tern.core/option "wrap"))]
    (t/wrap! on)
    (t/message "wrap everywhere:" (if on "on" "off") "(buffers with their own keep it)")))

(defcommand toggle-parinfer "Parinfer on or off in Lisp buffers." [] (t/ex! "set parinfer!"))

(defcommand show-diagnostic "Show the diagnostics on this line." []
  (let [ds (tern.core/diags-here)]
    (if (seq ds) (t/message (str/join " | " ds)) (t/message "no diagnostics here"))))

;; Auto-save (Doom's auto-save-visited), auto-revert, save-place.

(defonce places (atom nil))

(defn- save-place! []
  (when-let [p (t/buffer-path)]
    (swap! places (fn [m] (assoc (or m (read-state "places.edn" {})) p (tern.core/cursor))))))

(defn- restore-place! []
  (when-let [p (t/buffer-path)]
    (when-let [c (get (or @places (reset! places (read-state "places.edn" {}))) p)]
      (when (zero? (first (tern.core/line-col)))
        (tern.core/set-cursor! c)))))

(defonce last-buffer (atom nil))

(defn- buffer-changed! []
  (let [b (t/buffer)]
    ;; If focus reached this buffer in Normal mode by any path other than
    ;; navigate (e.g. :b, o, <C-w>w), drop any stale saved insert state.
    (when (= :normal (tern.core/mode))
      (swap! left-in-insert dissoc (:handle b)))
    (when (not= (:handle b) @last-buffer)
      (reset! last-buffer (:handle b))
      (when (:path b)
        (remember-file! (:path b))
        (restore-place!)
        (t/run-hook :buffer-visited b)))))

;; Leader: leader.edn's bindings, by the Doom command each names.

(def doom->tern
  {"+vertico/switch-workspace-buffer" "switch-buffer"
   "evil-switch-to-windows-last-buffer" "last-buffer"
   "eng/project-find-file" "project-find-file"
   "split-window-below" "split-below"
   "split-window-right" "split-right"
   "delete-window" "close-window"
   "doom/window-maximize-buffer" "only-window"
   "balance-windows" "balance-windows"
   "switch-to-buffer" "switch-buffer"
   "next-buffer" "next-buffer"
   "previous-buffer" "previous-buffer"
   "kill-current-buffer" "kill-buffer"
   "save-buffer" "save-buffer"
   "recentf-open-files" "recent-files"
   "consult-line" "search-buffer"
   "eng/lsp-find-definition" "lsp-definition"
   "eng/lsp-find-references" "lsp-references"
   "eng/lsp-rename" "lsp-rename"
   "eng/lsp-code-actions" "lsp-code-action"
   "eng/lsp-diagnostics" "lsp-diagnostics"
   "+ghostel/toggle" "terminal"
   "projectile-switch-project" "switch-project"
   "doom/toggle-line-numbers" "toggle-line-numbers"
   "visual-line-mode" "toggle-wrap"})

(def rex->tern
  {:mx/describe-command "describe-command"
   :pane/close "close-window"
   :pane/next "next-window"
   :varv/inbox "varv-inbox"
   :utkik/inbox "utkik-inbox"
   :layer/jjui "jjui"
   :agent/pick "varv-inbox"})

(defn leader-file
  "The leader map: TERN_LEADER, else tern/leader.edn in the config dir, else
  keybindings/leader.edn there (keyleader's, so one map serves every
  program). None: Doom's defaults."
  []
  (let [config (or (System/getenv "XDG_CONFIG_HOME") (str (System/getenv "HOME") "/.config"))]
    (if-let [p (System/getenv "TERN_LEADER")]
      (when (.exists (java.io.File. p)) p)
      (some #(when (.exists (java.io.File. %)) %)
            [(str config "/tern/leader.edn") (str config "/keybindings/leader.edn")]))))

(defn load-leader! []
  (when-let [p (leader-file)]
    (let [{:keys [groups bindings]} (edn/read-string (slurp p))]
      (doseq [[k label] groups] (t/group! (str "SPC " k) label))
      (doseq [{:keys [keys label doom nav rex desktop tern]} bindings
              :let [cmd (or tern
                            (when nav (str "focus-" nav))
                            (doom->tern doom)
                            (rex->tern rex)
                            (when desktop (str "keyleader-run:" (str/join " " keys))))]
              :when cmd]
        (t/bind! [:normal :visual] (str "SPC " (str/join " " keys))
                 (if (str/starts-with? cmd "keyleader-run:")
                   (let [ks (subs cmd 14)]
                     #(when-let [kl (keyleader)] (future (t/sh "/" kl "run" ks))))
                   cmd)
                 label))
      (swap! t/watched assoc p (.lastModified (java.io.File. p))))))

(defn default-keys! []
  (doseq [[ks label] [["SPC f" "Files"] ["SPC b" "Buffers"] ["SPC w" "Windows"] ["SPC s" "Search"]
                      ["SPC p" "Projects"] ["SPC c" "Code"] ["SPC g" "jj"] ["SPC h" "Help"]
                      ["SPC t" "Toggle"] ["SPC o" "Open"] ["SPC q" "Quit"] ["SPC h r" "Reload"] ["SPC m" "Local"]]]
    (t/group! ks label))
  (doseq [[ks cmd] [["SPC :" "execute-command"] ["M-x" "execute-command"] ["SPC SPC" "project-find-file"]
                    ["SPC ." "find-file"] ["SPC ," "switch-buffer"] ["SPC `" "last-buffer"]
                    ["SPC f f" "find-file"] ["SPC f r" "recent-files"] ["SPC f s" "save-buffer"] ["SPC f S" "save-all"]
                    ["SPC f p" "open-config"] ["SPC b b" "switch-buffer"] ["SPC b d" "kill-buffer"] ["SPC b k" "kill-buffer"]
                    ["SPC b n" "next-buffer"] ["SPC b p" "previous-buffer"] ["SPC b s" "save-buffer"]
                    ["SPC w s" "split-below"] ["SPC w v" "split-right"] ["SPC w d" "close-window"] ["SPC w c" "close-window"]
                    ["SPC w o" "only-window"] ["SPC w m" "only-window"] ["SPC w w" "next-window"] ["SPC w =" "balance-windows"]
                    ["SPC w h" "focus-left"] ["SPC w j" "focus-down"] ["SPC w k" "focus-up"] ["SPC w l" "focus-right"]
                    ["SPC s b" "search-buffer"] ["SPC s p" "search-project"] ["SPC s d" "search-directory"] ["SPC /" "search-project"]
                    ["SPC *" "search-project-at-point"] ["SPC p p" "switch-project"] ["SPC p f" "project-find-file"]
                    ["SPC h k" "describe-key"] ["SPC h f" "describe-command"] ["SPC h v" "describe-variable"]
                    ["SPC h m" "describe-module"] ["SPC h e" "messages"] ["SPC h r r" "reload-config"] ["SPC t l" "toggle-line-numbers"] ["SPC t L" "toggle-line-numbers-global"]
                    ["SPC t w" "toggle-wrap"] ["SPC t W" "toggle-wrap-global"]
                    ["SPC t p" "toggle-parinfer"] ["SPC q q" "quit"] ["SPC q Q" "quit-force"] ["SPC q r" "restart"] ["SPC c x" "show-diagnostic"]]]
    (t/bind! [:normal :visual] ks cmd))
  ;; C-h C-j C-k C-l move between windows in every mode, and on into Kaj panes and segel windows at the edge.
  (doseq [[k d] [["C-h" "left"] ["C-j" "down"] ["C-k" "up"] ["C-l" "right"]]]
    (t/bind! [:normal :visual :insert] k (str "focus-" d)))
  (t/bind! :global "M-x" "execute-command"))

(defn init! []
  (default-keys!)
  (load-leader!)
  ;; q closes any *special* buffer, as in Doom's popups.
  (t/bind! [:buffer "*"] "q" "kill-buffer")
  (t/add-hook! :after-command ::visit buffer-changed!)
  (t/add-hook! :file-changed ::leader #(when (= % (leader-file)) (load-leader!) (t/message "leader.edn reloaded")))
  (t/every! ::visit 250 buffer-changed!)
  (t/every! ::places 5000 #(do (save-place!) (when @places (write-state! "places.edn" @places))))
  (t/add-hook! :quit ::places #(do (save-place!) (when @places (write-state! "places.edn" @places))))
  ;; Doom's auto-save-visited: changed file buffers are written after 5 s.
  (t/every! ::auto-save 5000 #(when (some (fn [b] (and (:dirty b) (:path b))) (tern.core/buffers))
                                (when (= :normal (tern.core/mode)) (t/ex! "wa"))))
  (doseq [m '[tern.mod.lisp tern.mod.org tern.mod.jj tern.mod.lsp tern.mod.rex tern.mod.varv tern.mod.utkik tern.mod.notify]]
    (try (require m) (catch Throwable e (t/error-message (str "module " m ": " (ex-message e))))))
  (apply t/modules! (keys @t/module-table)))
