; SPC n through Tern's keymaps, over a fake segel: the list newest first,
; RET opens a varv thread or shows the item, d dismisses, c clears, and
; which-key names SPC n.
;   TERN_LEADER=/dev/null rel/tern --eval '(load-file "test/notify_test.clj")'
(require '[clojure.string :as str] '[tern.api :as t] '[tern.main] '[tern.default] '[tern.mod.notify :as n])
(tern.default/init!)
(def fails (atom []))
(defn check [what want got]
  (when-not (= want got) (swap! fails conj [what :want want :got got])))
(defn press [ks] (doseq [k (t/parse-keys ks)] (tern.main/handle-key k)))
(defn lines [] (mapv tern.core/line-text (range (tern.core/line-count))))
(defn row [] (first (tern.core/line-col)))

;; A fake segel: three items, the newest in the middle.
(def store (atom [{:id 1 :summary "Build done" :body "guix home" :urgency 1 :app "notify-send" :at 1000}
                  {:id 3 :summary "T428 needs you: SPC n" :body "pick one" :urgency 2 :app "varv" :at 3000}
                  {:id 2 :summary "Battery low" :body "10%\nplug in" :urgency 1 :app "obs" :at 2000}]))
(def gone (atom []))
(reset! n/source {:list (fn [] @store)
                  :dismiss (fn [{:keys [id]}] (swap! gone conj id) (swap! store (fn [s] (vec (remove #(= id (:id %)) s)))))
                  :clear (fn [] (reset! store []))})
(def opened (atom nil))
(intern 'tern.mod.varv 'open-view! (fn [s] (reset! opened s)))

(check "which-key names SPC n" "Notifications" (get @t/labels [:normal (t/parse-keys "SPC n")]))
(press "SPC n")
(check "SPC n opens *notifications*" "*notifications*" (:name (t/buffer)))
(check "the help line shows the keys" true (str/includes? (nth (lines) 1) "d dismiss"))
(check "newest first" ["T428" "Battery" "Build"] (mapv #(re-find #"T428|Battery|Build" %) (drop 3 (lines))))
(check "critical is marked" true (str/starts-with? (nth (lines) 3) "! "))
(check "rows line up" true (str/starts-with? (nth (lines) 4) "  "))
(check "a body's lines join on one row" true (str/includes? (nth (lines) 4) "10% · plug in"))
(check "the cursor starts on the newest" 3 (row))
(press "RET")
(check "RET on a varv item opens its thread" "goto T428" @opened)
(press "j")
(press "RET")
(check "RET on another shows it whole" "*notification*" (:name (t/buffer)))
(check "... with its body" true (boolean (some #(str/includes? % "plug in") (lines))))
(press "SPC n")
(press "j")
(press "d")
(check "d dismisses the item here" [2] @gone)
(check "... and the list redraws without it" 2 (count (remove str/blank? (drop 3 (lines)))))
(check "... keeping the cursor on its row" 4 (row))
(press "c")
(check "c clears them all" [] @store)
(check "... and says so" "  Nothing to show." (nth (lines) 3))
(press "d")
(check "d on no item does nothing" [2] @gone)

;; The pure view, directly.
(check "no :at keeps segel's order" [5 4] (mapv :id (n/newest-first [{:id 5} {:id 4}])))
(let [d (str (System/getProperty "java.io.tmpdir") "/tern-notify-socks")]
  (.mkdirs (java.io.File. d))
  (doseq [f ["segel-wayland-1.sock" "segel-wayland-0.sock" "other.sock"]] (spit (str d "/" f) ""))
  (check "the login segel before a nested one" [(str d "/segel-wayland-0.sock") (str d "/segel-wayland-1.sock")]
         (n/segel-sockets nil nil d))
  (check "WAYLAND_DISPLAY's first" [(str d "/segel-wayland-1.sock") (str d "/segel-wayland-0.sock")]
         (n/segel-sockets nil "wayland-1" d))
  (check "SEGEL_SOCKET alone when set" ["/s"] (n/segel-sockets "/s" "wayland-1" d)))
(check "a non-varv T-summary shows" :show (first (n/action {:summary "T1000 rpm" :app "fan"})))

(if (seq @fails)
  (do (println "FAIL" (pr-str @fails)) (System/exit 1))
  (println "notifications: all checks pass"))
