(ns scraper
  (:require [clojure.zip :as zip]
             [hickory.core :as hick]
             [hickory.zip :as hzip]
             [hickory.render :refer [hickory-to-html]]
             [org.httpkit.client :as hk-client]))

(defn doves-url
  ([] (doves-url 15054))
  ([tower-id] (str "https://dove.cccbr.org.uk/tower/" tower-id)))

(defn url->resource
  [url]
  (when (and url (string? url))
    (let [resp-atom (hk-client/get url)
          resp @resp-atom]
      (when (= 200 (:status resp))
        (hick/as-hickory (-> resp
                             :body
                             hick/parse))))))

(comment
  (doves-url)
  (doves-url 13963)                                         ;; exeter
  (doves-url 13502)                                         ;; bondleigh
  (doves-url 14891)                                         ;; bull ring
  ;;
  ;;
  (url->resource (doves-url))
  )