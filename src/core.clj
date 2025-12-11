(ns core
  (:require [scraper :as s]
            [html-parser :as h]
            [db :as db]))

(defn retrieve-tower
  [tower-id]
  (some->> tower-id
           (s/doves-url)
           (s/url->resource)
           (h/parse-tower))
  )

(comment

  (def hickup (retrieve-tower 15054))
  (def bell-path (h/path-bells hickup))
  (def tower-details (h/details-in-tables hickup))
  tower-details
  (clojure.pprint/pprint tower-details (clojure.java.io/writer "foo4.edn"))
  )