(ns examples.chatroom
  (:require [compojure.core :refer :all] 
            [webstar.js :as js] 
            [webstar.core :as ws]
            [clojure.data.json :as json]))

(defn connect [request] 
  (ws/connect request "" "" [:span#example "connected "]))

(def messages (atom []))

(defn chat-message [{:keys [name message]}]
  [:table [:tr [:td {:style {:vertical-align :top}} [:b [:code name ": "]]  [:td [:pre message]]]]])

(defn chat-protocol []
  [:div#chat (map chat-message @messages)])

(defn send [args]
  (let [args (json/read-str args :key-fn keyword)] 
    (swap! messages conj args)
    (ws/update-html "" "" (chat-protocol)))) 

(defn main-html []
  [:html
   (ws/load "" "" "/connect")
   [:body 
    "as session " [:span {:data-text "$session"}]
    (chat-protocol)
    [:hr]
    [:div "Name: " [:input {:type :text :data-bind "name"}]]
    [:div [:textarea {:style {:width 500} :rows 3 :data-bind "message"}]]
    [:button {:data-on:click (js/js '(ds-get "/send"))} "send"]]])

(defroutes app
  (GET "/" [] (ws/html (main-html)))
  (GET "/connect" request (connect request))
  (GET "/send" [datastar] (send datastar)))


(comment
  (def my-server (ws/run-server app 8080))
  (my-server)
  )
