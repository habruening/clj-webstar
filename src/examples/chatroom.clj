(ns examples.chatroom
  (:require [compojure.core :refer :all]
            [webstar.js :as js]
            [webstar.core :as ws]
            [clojure.data.json :as json]))

(def messages (atom []))

(defn chat-message [{:keys [name message]}]
  [:table [:tr [:td {:style {:vertical-align :top}} [:b [:code name ": "]]  [:td [:pre message]]]]])

(defn chat-protocol []
  [:div#chat (map chat-message @messages)])

(defn send [args]
  (let [args (json/read-str args :key-fn keyword)]
    (swap! messages conj args)
    (ws/update-html-for-everybody "main-page" (chat-protocol))))

(defn main-html []
  [:html
   (ws/load "main-page" "/connect")
   [:body
    (chat-protocol)
    [:hr]
    [:div "Name: " [:input {:type :text :data-bind "name"}]]
    [:div [:textarea {:style {:width 500} :rows 3 :data-bind "message"}]]
    [:button {:data-on:click (js/js '(ds-get "/send"))} "send"]]])

(defn connect-route [page html-updater]
  (GET "/connect" [session :as request] (ws/connect request session page html-updater)))

(defroutes default 
  (GET "/" [] (ws/html (main-html)))
  (GET "/connect" [session :as request] (ws/connect request session "main-page" (chat-protocol)))
  #_(connect-route "main-page" chat-protocol))

(defroutes app 
  (GET "/send" [datastar] (send datastar)))

(comment
  (def my-server (ws/run-server (routes default app) 8080))
  (my-server))
