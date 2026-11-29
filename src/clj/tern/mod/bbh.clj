(ns tern.mod.bbh
  "A bridge to bbh super, the Inbox the person reads in Emacs today: the
  sections and threads, a thread's asks and their options, replies, and
  saying something to the Router. It calls the bbh super CLI, so the
  Inbox's model stays bbh's; a later stage can load bbh's Clojure into
  Tern instead (design stage 6)."
  (:require [clojure.string :as str]
            [clojure.edn :as edn]
            [tern.api :as t :refer [defcommand]]))

(defn super [& args]
  (let [{:keys [exit out err]} (apply t/sh (System/getenv "HOME") "bbh" "super" args)]
    (if (zero? exit)
      (let [r (try (edn/read-string out) (catch Throwable _ {:error out}))]
        (if (contains? r :ok) (:ok r) (throw (ex-info (str "bbh: " (pr-str (or (:error r) r))) {}))))
      (throw (ex-info (str "bbh super " (first args) ": " (str/trim (str err out))) {})))))

(defonce shown (atom []))

(defn- inbox-text [sections]
  (let [rows (for [{:keys [title threads]} sections
                   :when (seq threads)
                   x (cons {:header title} threads)]
               x)]
    (reset! shown (vec (cons nil rows)))
    (str "bbh Inbox   RET open  a answer  s say  r refresh  q quit\n"
         (str/join "\n" (for [x rows]
                            (if (:header x)
                              (str "── " (:header x))
                              (format "  %-5s %s%-8s %s  %s" (:id x) (if (:unread x) "●" " ") (name (or (:status x) :none))
                                      (:title x) (if (seq (:asks x)) (str "[asks " (count (:asks x)) "]") ""))))))))

(defcommand bbh-inbox "Show bbh's Inbox: sections and threads." []
  (let [{:keys [sections]} (super "sections")]
    (t/show-text! "*bbh*" (inbox-text sections))))

(defn- thread-at-point []
  (let [[l _] (tern.core/line-col)]
    (when (< l (count @shown))
      (let [x (nth @shown l)] (when (:id x) x)))))

(defn- thread-text [x]
  (str (:id x) "  " (:title x) "\n\n" (:summary x) "\n\nstatus " (name (or (:status x) :none))
       "  worker " (or (:worker x) "none") "\n"
       (str/join (for [a (:asks x)]
                   (str "\nAsk " (:id a) ": " (:text a) "\n"
                        (str/join (for [o (:options a)] (str "  - " (:id o) ": " (:label o) "\n")))
                        (when-let [d (:details a)] (str "\n" d "\n")))))
       "\na answer  s say  q back\n"))

(defonce current (atom nil))

(defcommand bbh-open-thread "Show the thread on this line of *bbh*." []
  (when-let [x (thread-at-point)]
    (reset! current x)
    (t/show-text! "*bbh-thread*" (thread-text x))))

(defcommand bbh-answer "Answer the open ask of the thread at point: pick an option or write a note." []
  (when-let [x (or (when (= "*bbh*" (:name (t/buffer))) (thread-at-point)) @current)]
    (if-let [a (first (:asks x))]
      (let [choice (t/select (str (:text a) " ") (concat (:options a) [{:id ::note :label "Write a note instead"}])
                             :display :label)]
        (cond (nil? choice) nil
              (= ::note (:id choice))
              (when-let [n (t/read-line* "Note: ")]
                (super "reply!" (pr-str {:thread (:id x) :asks-version (:asks-version x) :note n}))
                (t/message "sent to" (:id x)))
              :else (do (super "reply!" (pr-str {:thread (:id x) :asks-version (:asks-version x) :picks {(:id a) (:id choice)}}))
                        (t/message "answered" (:id a) "with" (:label choice)))))
      (t/message (:id x) "has no open ask"))))

(defcommand bbh-say "Say something to bbh's Router (name a thread as T12 to aim it)." []
  (when-let [s (t/read-line* "Say: " (if-let [x (or (thread-at-point) @current)] (str (:id x) " ") ""))]
    (when-not (str/blank? s)
      (super "say!" (pr-str {:text s :origin :rex}))
      (t/message "said"))))

(defn init! []
  (t/bind! [:normal] "SPC i" "bbh-inbox" "bbh inbox")
  (t/bind! [:normal] "SPC o i" "bbh-say")
  (doseq [[ks cmd] [["RET" "bbh-open-thread"] ["a" "bbh-answer"] ["s" "bbh-say"] ["r" "bbh-inbox"] ["q" "kill-buffer"]]]
    (t/bind! [:buffer "*bbh*"] ks cmd))
  (doseq [[ks cmd] [["a" "bbh-answer"] ["s" "bbh-say"] ["q" "bbh-inbox"]]]
    (t/bind! [:buffer "*bbh-thread*"] ks cmd)))

(t/module! :bbh "bbh super's Inbox: threads, asks, replies, and the Router." init!)
