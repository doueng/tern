;; LS_COLORS, the table GNU ls colours names by: which code an entry
;; gets, and what that code means. skal's ls reads the same table with the
;; same rules (skal.lscolors keeps this file's body), so a name looks the
;; same in Tern's file tree, its pickers and skal; setting LS_COLORS changes
;; both. test/lscolors_test.clj holds it to GNU ls itself.
(ns tern.lscolors
  (:require [clojure.string :as str]
            [babashka.process]))

(def gnu-default
  "What `dircolors -b` gives without a ~/.dircolors (coreutils 9.1): the
  colours a distribution's ls shows, archives red, pictures magenta."
  "rs=0:di=01;34:ln=01;36:mh=00:pi=40;33:so=01;35:do=01;35:bd=40;33;01:cd=40;33;01:or=40;31;01:mi=00:su=37;41:sg=30;43:ca=00:tw=30;42:ow=34;42:st=37;44:ex=01;32:*.tar=01;31:*.tgz=01;31:*.arc=01;31:*.arj=01;31:*.taz=01;31:*.lha=01;31:*.lz4=01;31:*.lzh=01;31:*.lzma=01;31:*.tlz=01;31:*.txz=01;31:*.tzo=01;31:*.t7z=01;31:*.zip=01;31:*.z=01;31:*.dz=01;31:*.gz=01;31:*.lrz=01;31:*.lz=01;31:*.lzo=01;31:*.xz=01;31:*.zst=01;31:*.tzst=01;31:*.bz2=01;31:*.bz=01;31:*.tbz=01;31:*.tbz2=01;31:*.tz=01;31:*.deb=01;31:*.rpm=01;31:*.jar=01;31:*.war=01;31:*.ear=01;31:*.sar=01;31:*.rar=01;31:*.alz=01;31:*.ace=01;31:*.zoo=01;31:*.cpio=01;31:*.7z=01;31:*.rz=01;31:*.cab=01;31:*.wim=01;31:*.swm=01;31:*.dwm=01;31:*.esd=01;31:*.avif=01;35:*.jpg=01;35:*.jpeg=01;35:*.mjpg=01;35:*.mjpeg=01;35:*.gif=01;35:*.bmp=01;35:*.pbm=01;35:*.pgm=01;35:*.ppm=01;35:*.tga=01;35:*.xbm=01;35:*.xpm=01;35:*.tif=01;35:*.tiff=01;35:*.png=01;35:*.svg=01;35:*.svgz=01;35:*.mng=01;35:*.pcx=01;35:*.mov=01;35:*.mpg=01;35:*.mpeg=01;35:*.m2v=01;35:*.mkv=01;35:*.webm=01;35:*.webp=01;35:*.ogm=01;35:*.mp4=01;35:*.m4v=01;35:*.mp4v=01;35:*.vob=01;35:*.qt=01;35:*.nuv=01;35:*.wmv=01;35:*.asf=01;35:*.rm=01;35:*.rmvb=01;35:*.flc=01;35:*.avi=01;35:*.fli=01;35:*.flv=01;35:*.gl=01;35:*.dl=01;35:*.xcf=01;35:*.xwd=01;35:*.yuv=01;35:*.cgm=01;35:*.emf=01;35:*.ogv=01;35:*.ogx=01;35:*.aac=00;36:*.au=00;36:*.flac=00;36:*.m4a=00;36:*.mid=00;36:*.midi=00;36:*.mka=00;36:*.mp3=00;36:*.mpc=00;36:*.ogg=00;36:*.ra=00;36:*.wav=00;36:*.oga=00;36:*.opus=00;36:*.spx=00;36:*.xspf=00;36:*~=00;90:*#=00;90:*.bak=00;90:*.old=00;90:*.orig=00;90:*.part=00;90:*.rej=00;90:*.swp=00;90:*.tmp=00;90:*.dpkg-dist=00;90:*.dpkg-old=00;90:*.ucf-dist=00;90:*.ucf-new=00;90:*.ucf-old=00;90:*.rpmnew=00;90:*.rpmorig=00;90:*.rpmsave=00;90:")

(def builtin-kinds
  "GNU ls 9.1's own colours for kinds of file (ls.c's color_indicator):
  what an LS_COLORS that leaves a kind out keeps for it."
  {"di" "01;34" "ln" "01;36" "pi" "33" "so" "01;35" "bd" "01;33" "cd" "01;33"
   "ex" "01;32" "do" "01;35" "su" "37;41" "sg" "30;43" "st" "37;44" "ow" "34;42"
   "tw" "30;42"})

(defn parse
  "An LS_COLORS string as {:kinds {\"di\" \"01;34\" ...} :suffixes [[\".tar\" \"01;31\"] ...]},
  suffixes lower-cased in the order given. A kind left out keeps GNU's
  own colour, as in GNU ls."
  [s]
  (reduce (fn [acc entry]
            (let [[k v] (str/split entry #"=" 2)]
              (cond (or (str/blank? k) (nil? v)) acc
                    (str/starts-with? k "*") (update acc :suffixes conj [(str/lower-case (subs k 1)) v])
                    :else (assoc-in acc [:kinds k] v))))
          {:kinds builtin-kinds :suffixes []}
          (str/split (or s "") #":")))

(defn table
  "The table in use: LS_COLORS when set, else GNU's default. Empty counts
  as unset, as GNU ls takes an empty LS_COLORS for its built-in table."
  ([] (table (System/getenv "LS_COLORS")))
  ([env] (parse (if (str/blank? env) gnu-default env))))

(defn- no-colour? [code] (or (nil? code) (re-matches #"0*" code)))

(defn- suffix-code
  "The code of the last suffix name ends with, case ignored: GNU ls 9.1
  keeps them in a list it prepends to and takes the first match of."
  [{:keys [suffixes]} name]
  (let [lower (str/lower-case name)]
    (some (fn [[sfx code]] (when (str/ends-with? lower sfx) code)) (rseq suffixes))))

(defn code
  "The SGR code GNU ls draws entry's name in, nil for none. entry:
  {:name :type (:file :dir :link :fifo :socket :block :char) :exec?
  :setuid? :setgid?, for a directory :sticky? :other-writable?, and for a
  link :orphan? when its target is missing}."
  [tbl {:keys [name type exec? orphan? setuid? setgid? sticky? other-writable?]}]
  (let [kinds (:kinds tbl)
        kind (fn [k] (let [c (get kinds k)] (when-not (no-colour? c) c)))
        c (case type
            :dir (or (when (and sticky? other-writable?) (kind "tw"))
                     (when other-writable? (kind "ow"))
                     (when sticky? (kind "st"))
                     (kind "di"))
            :link (if orphan? (or (kind "or") (kind "ln")) (kind "ln"))
            :fifo (kind "pi")
            :socket (kind "so")
            :block (kind "bd")
            :char (kind "cd")
            (or (when setuid? (kind "su"))
                (when setgid? (kind "sg"))
                (when exec? (kind "ex"))
                (suffix-code tbl name)
                (kind "fi")))]
    (when-not (no-colour? c) c)))

(def ^:private no-follow
  (into-array java.nio.file.LinkOption [java.nio.file.LinkOption/NOFOLLOW_LINKS]))

(defn- unix-mode
  "path's st_mode, or nil where the platform has no unix: view."
  [p]
  (try (long (java.nio.file.Files/getAttribute p "unix:mode" no-follow)) (catch Exception _ nil)))

(defn- stat-mode
  "path's whole st_mode from stat(1): snabb's and bb's unix:mode leave out
  the file type, which only a fifo, socket or device needs, so only those
  pay for a process."
  [p]
  (try (let [{:keys [out]} @(babashka.process/process ["stat" "-c" "%f" (str p)] {:out :string :err :string})]
         (Long/parseLong (str/trim out) 16))
       (catch Exception _ nil)))

(defn entry
  "The entry code takes for the file at path, a link not followed, as
  name; nil when nothing is there."
  [path name]
  (let [p (.toPath (java.io.File. ^String (str path)))]
    (when-let [a (try (java.nio.file.Files/readAttributes p java.nio.file.attribute.PosixFileAttributes no-follow)
                      (catch Exception _ nil))]
      (let [perms (set (map str (.permissions a)))
            mode (unix-mode p)
            bit (fn [b] (boolean (and mode (pos? (bit-and mode b)))))
            fmt (when (.isOther a) (some-> (stat-mode p) (bit-and 0170000)))
            type (cond (.isSymbolicLink a) :link
                       (.isDirectory a) :dir
                       (.isRegularFile a) :file
                       (= fmt 0010000) :fifo
                       (= fmt 0140000) :socket
                       (= fmt 0060000) :block
                       (= fmt 0020000) :char
                       :else :other)]
        (cond-> {:name name :type type}
          (= type :file) (assoc :exec? (boolean (some perms ["OWNER_EXECUTE" "GROUP_EXECUTE" "OTHERS_EXECUTE"]))
                                :setuid? (bit 04000) :setgid? (bit 02000))
          (= type :dir) (assoc :sticky? (bit 01000) :other-writable? (contains? perms "OTHERS_WRITE"))
          (= type :link) (assoc :orphan? (not (.exists (.toFile p)))))))))

(defn style
  "What an SGR code asks for: {:fg colour :bold? :dim?}, a colour being
  0..15 (the terminal's palette, 8..15 bright), [:index n] (256 colours)
  or [:rgb r g b]; background codes are left out."
  [code]
  (loop [ps (mapv #(or (parse-long %) 0) (str/split (or code "") #";")) acc {}]
    (if-let [p (first ps)]
      (cond (= p 1) (recur (subvec ps 1) (assoc acc :bold? true))
            (= p 2) (recur (subvec ps 1) (assoc acc :dim? true))
            (<= 30 p 37) (recur (subvec ps 1) (assoc acc :fg (- p 30)))
            (<= 90 p 97) (recur (subvec ps 1) (assoc acc :fg (+ 8 (- p 90))))
            (and (= p 38) (= 5 (get ps 1)) (get ps 2)) (recur (subvec ps 3) (assoc acc :fg [:index (get ps 2)]))
            (and (= p 38) (= 2 (get ps 1)) (get ps 4)) (recur (subvec ps 5) (assoc acc :fg [:rgb (get ps 2) (get ps 3) (get ps 4)]))
            (and (#{38 48} p) (= 5 (get ps 1))) (recur (subvec ps (min 3 (count ps))) acc)
            (and (#{38 48} p) (= 2 (get ps 1))) (recur (subvec ps (min 5 (count ps))) acc)
            :else (recur (subvec ps 1) acc))
      acc)))
