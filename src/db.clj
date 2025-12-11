(ns db)

(defonce conn (atom nil))

(defn drop-all-tables [conn] (reset! conn nil))

(defn create-table-from-data
  [conn table-name data]
  (swap! conn assoc table-name data))

(comment

  (create-table-from-data conn :test {:a 1 :b 2})
  @conn
  (drop-all-tables conn)

  )