(ns webstar.core
  (:require [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
            [starfederation.datastar.clojure.api :as d*]
            [hiccup2.core :as h]
            [webstar.js :as js]))

(def sessions (atom {}))

(defn session-data [session]
  ((@sessions session) :session-data))

(defn switch!-session-data [session new-session-data]
  (swap! sessions assoc-in [session :session-data] new-session-data))

(defn switch-in!-session-data [session ks new-session-data]
  (swap! sessions assoc-in (into [session :session-data] ks) new-session-data))

(defn swap!-session-data [session & f-with-args]
  (apply swap! sessions update-in [session :session-data] f-with-args))

(defn swap-in!-session-data [session ks & f-with-args]
  (apply swap! sessions update-in (into [session :session-data] ks) f-with-args))

(comment
  (def sessions (atom {}))
  (switch!-session-data 12 {:a "ah" :b "be"})
  @sessions
  (switch!-session-data 12 {:a "ahh" :b "beh"})
  @sessions
  (switch-in!-session-data 12 [:b] {:c "ceh"})
  @sessions
  (switch-in!-session-data 12 [:b :c] "yes, ceh")
  @sessions
  (swap!-session-data 12 (fn [x] (update-keys x name)))
  @sessions
  (swap!-session-data 12 assoc :d "deh")
  @sessions
  (swap!-session-data 12 dissoc :d)
  @sessions
  (swap-in!-session-data 12 ["b" :c] clojure.string/upper-case)
  @sessions
  (swap-in!-session-data 12 ["b"] assoc :e "eh")
  )

; Todo: Sessions must be deleted after a timeout.

(defn create-sesssion [session]
  (swap! sessions assoc session {}))

(defn load [session page] 
  (list [:script (h/raw (js/js '(do (set! session ~session)
                                    (set! page ~page))))]
        [:script {:type :module :src "https://cdn.jsdelivr.net/gh/starfederation/datastar@v1.0.2/bundles/datastar.js"}]))

(defn sse-handler [request session page updated-element]
  (let [connection-id (str (gensym))]
    (hk-gen/->sse-response
     request
     {hk-gen/on-open (fn [sse-gen]
                       (swap! sessions assoc-in [session :connections connection-id] [page sse-gen])
                       (d*/patch-elements! page sse-gen (str (h/html updated-element))))
      hk-gen/on-close (fn [sse-gen status]
                        (swap! sessions update-in [session :connections] dissoc connection-id))})))

(defmethod js/translate 'ds-get [_ arg]
  (str "@get" "(" (js/js* arg) ")"))

(defn patch [session page updated-element]
  (if-let [connections (-> @sessions session :connections vals)]
    (doseq [[connected-page connection] connections]
      (if (= page connected-page)
        (d*/patch-elements! connection (str (h/html updated-element)))))))

(defn patch-for-everybody [page updated-element] 
  (doseq [session (keys @sessions)]
    (patch page session updated-element)))

(defmacro on-server [form]
  `(js/js* (list ~''ds-get (list ~''encodeURI (list ~''str "/eval?session=" ('<- "session") "&form=" ~(list 'cljgen/gen-clj form))))))
