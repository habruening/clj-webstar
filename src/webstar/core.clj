(ns webstar.core
  (:require [starfederation.datastar.clojure.adapter.http-kit :as hk-gen]
            [starfederation.datastar.clojure.api :as d*]
            [hiccup2.core :as h]
            [webstar.js :as js]
            [compojure.core :refer :all]
            [org.httpkit.server :as hk-server]
            [ring.middleware.params :refer [wrap-params]]))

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
  (swap-in!-session-data 12 ["b"] assoc :e "eh"))

; Todo: Sessions must be deleted after a timeout.

(defn create-sesssion [session]
  (swap! sessions assoc session {}))

(defn load
  ([page connection-url]
   (load (str (gensym "")) page connection-url))
  ([session page connection-url]
   (list
    [:script (h/raw (js/js '(do (set! session ~session)
                                (set! page ~page))))]
    [:script {:type :module :src "https://cdn.jsdelivr.net/gh/starfederation/datastar@v1.0.2/bundles/datastar.js"}]
    [:meta {:data-signals:session (js/js (str ~session))
            :data-init (js/js '(ds-get ~connection-url ~{"session" session "page" page}))}])))

(defn connect [request session page updated-element] 
  (let [connection-id (str (gensym))]
    (hk-gen/->sse-response
     request
     {hk-gen/on-open (fn [sse-gen]
                       (swap! sessions assoc-in [session :connections connection-id] [page sse-gen])
                       (d*/patch-elements! sse-gen (str (h/html ((updated-element page))))))
      hk-gen/on-close (fn [sse-gen status]
                        (swap! sessions update-in [session :connections] dissoc connection-id))})))

(defmethod js/translate 'ds-get [_ url & args]
  (let [args (first args)]
    (str "@get(" (js/js '(str ~url "?" (new URLSearchParams ~args))) ")")))

(defn update-html [session page updated-element]
  (if-let [connections (-> @sessions (get session) :connections vals)]
    (doseq [[connected-page connection] connections]
      (if (= page connected-page)
        (d*/patch-elements! connection (str (h/html updated-element)))))))

(defn update-html-for-everybody [page updated-element]
  (doseq [session (keys @sessions)]
    (update-html session page updated-element)))

(defn execute-script [session page script-text]
  (if-let [connections (-> @sessions (get session) :connections vals)]
    (doseq [[connected-page connection] connections]
      (if (= page connected-page)
        (d*/execute-script! connection (str (h/html script-text)))))))

(defn execute-script-for-everybody [page script-text]
  (doseq [session (keys @sessions)]
    (execute-script session page script-text)))

(defn html [contents]
  (str (h/html contents)))

(defn default-route [pages-connection-handler]
  (GET "/connect" [session page :as request] (connect request session page pages-connection-handler)))

(defn run-server [app port pages-connection-handler] 
  (hk-server/run-server (wrap-params (routes (default-route pages-connection-handler) app)) {:port port}))
