(ns examples.hello-world
  (:require [compojure.core :refer :all] 
            [webstar.js :as js] 
            [webstar.core :as ws]))

(defn connect [request]
  (ws/connect request "" "" [:div#example "connected"]))

(defn say_hello [msg]
  (ws/update-html "" "" [:div#example msg]))

(defn main-html []
  [:html
   (ws/load "" "") 
   [:body
    [:div#example {:data-init (js/js '(ds-get "/connect"))} "not-connected"]
    [:button {:data-on:click (js/js '(ds-get "/hello?" {"msg" "Hello World!"}))} "Say Hello!"]]])

(defroutes app
  (GET "/" [] (ws/html (main-html)))
  (GET "/connect" request (connect request))
  (GET "/hello" [msg] (say_hello msg)))

(comment
  (def my-server (ws/run-server app 8080))
  (my-server)
  )