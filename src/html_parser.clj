(ns html-parser
  (:require [clojure.string :as str]
            [hickory.select :as hsel])
  (:import (clojure.lang PersistentVector)))

(defn path-bells [hickup]
  (-> hickup
      :content
      (nth 2)
      :content
      second
      :content
      first
      :content
      first
      :content
      second
      :content))

(defn tower-details [bell-path]
  (hsel/select (hsel/child (hsel/id "tower"))
               bell-path))

(defn index-headers-with-value
  [header-hic-content]
  (let [index-atom (atom 0)]
    (reduce (fn [res m]
              (if-let [header-name (some-> m :content first)]
                (do
                  (swap! index-atom inc)
                  (conj res {:header header-name
                             :order  @index-atom}))
                res))
            []
            header-hic-content)))

(defn head-hic->headers
  [header-hic]
  (some->> header-hic
           first
           :content
           first
           :content
           (index-headers-with-value)
           (vec)))

(defn simple-table?
  [table-rows]
  (->> table-rows
       (map (fn [tbl]
              (->> tbl
                   :content
                   (every? map?))))
       (every? true?)))

(defn td [m] (some-> m :content first))

(defn te [m]
  (cond
    (string? m)
    (str/trim m)

    (and (map? m) (:content m) (map? (:content m)))
    (te m)

    (and (map? m) (:content m) (instance? PersistentVector (:content m)) (= 1 (count (:content m))))
    (te (first (:content m)))

    (and (map? m) (:content m) (instance? PersistentVector (:content m)))
    (mapv te (:content m))

    (and (map? m) (:content m))
    (:content m)

    (and (map? m) (contains? (-> m keys set) :content) (nil? (:content m)) (= "highlight-slot" (-> m :attrs :class)))
    (:content m)

    (and (map? m) (contains? (-> m keys set) :content) (nil? (:content m)))
    ""

    :else
    m))

(def bell-col-id 0)

(defn data-hic->data
  [data-hic]
  (let [i1 (atom 0)]
    (some->> data-hic
             first
             (hsel/select (hsel/tag :tr))
             (reduce
               (fn [res {:keys [content attrs]}]
                 (let [i2 (atom 0)
                       bell-id (when (-> attrs :class (= "bell"))
                                 (:id attrs))]
                   (swap! i1 inc)
                   (conj res
                         {:row-number @i1
                          :data       (->> content
                                           (reduce (fn [res m]
                                                     (let [data (te m)
                                                           data-override (when data
                                                                           (if (and bell-id (= @i2 bell-col-id))
                                                                             [data bell-id]
                                                                             data))]
                                                       (if data-override
                                                         (do
                                                           (swap! i2 inc)
                                                           (conj res {:col-number @i2
                                                                      :data       data-override}))
                                                         res)))
                                                   [])
                                           (vec))})))
               [])
             (vec))))

(defn table-type-header-row
  [table-hic]
  {:header (-> (hsel/select (hsel/tag :thead) table-hic)
               (head-hic->headers))
   :data   (-> (hsel/select (hsel/tag :tbody) table-hic)
               (data-hic->data))})

(defn str-content
  [{:keys [content]}]
  (cond
    (string? content)
    content

    (map? content)
    (str-content content)

    (and (sequential? content) (= 1 (count content)))
    (first content)

    (sequential? content)
    (->> content
         (map str-content)
         ;(filter string?)
         ;(first)
         )

    :else
    nil))

(defn parse-all-rings
  [{:keys [name data] :as y}]
  (if (= name "All rings")
    (->> data
         :content
         (first)
         :content
         (mapv
           (fn [ring]
             (->> ring
                  :content
                  (mapv
                    (fn [{:keys [content attrs] :as x}]
                      (cond
                        attrs
                        {:name "Bell-IDs"
                         :data (str/split (:data-bells attrs) #",")
                         :doc  (first content)}

                        (-> content first map?)
                        {:name "n"
                         :data (-> content first :content first)}

                        (-> content first string?)
                        {:name "Tenor"
                         :data (first content)})))))))
    y))

(defn table-type-header-col
  [table-hic]
  ;; this table has no headers
  (->> (hsel/select (hsel/tag :tbody) table-hic)
       (first)
       :content
       (filter (fn [x] (map? x)))
       (mapv (fn [m]
               (when-let [td (hsel/select (hsel/tag :td) m)]
                 (do
                   (when (-> td first :content first (= "Tenor"))
                     (prn :ggg m))
                   {:name (-> td first :content first)
                    :data (->> td second str-content)}))))
       (mapv parse-all-rings)))

(defn table->map
  [{:keys [header data]}]
  (mapv (fn [{:keys [row-number data]}]
          (mapv (fn [{:keys [col-number data]}]
                  {:name       (->> header (filter (fn [{:keys [order]}] (= order col-number))) set first :header)
                   :col-number col-number
                   :row-number row-number
                   :data       data})
                data))
        data))

(defn split-some-bell
  [tables]
  (->> tables
       (mapv
         (fn [row]
           (let [is-bell-fn (fn [{:keys [name data]}] (and (= name "Bell") (seq data)))]
             (if-let [is-bell (some->> row
                                       (filter is-bell-fn)
                                       (remove nil?)
                                       (seq)
                                       (first))]
               (let [{:keys [row-number data]} is-bell]
                 (some->> row
                          (remove is-bell-fn)               ;; not bell
                          (concat [(assoc is-bell :data (first data))
                                   (assoc is-bell :data (second data)
                                                  :name "Bell-ID"
                                                  :col-number 0
                                                  :row-number row-number)])))
               row))))))

(defn parse-header-and-data
  [table-hic]
  (let [table-type (-> table-hic :attrs :class)]
    (case table-type
      "stripe sidehead" (table-type-header-col table-hic)
      "stripe" (-> table-hic
                   (table-type-header-row)
                   (table->map)
                   (split-some-bell)))))

;(defn hic->tab [i table-hic]
;  (let [headers (hsel/select (hsel/tag :thead) table-hic)
;        parsed-headers (head-hic->headers headers)
;        data (hsel/select (hsel/tag :tbody) table-hic)]
;    {:table  i
;     :header parsed-headers
;     :data (data-hic->data data)}))

(defn hic->tab [i table-hic]
  (prn :i i :th table-hic)
  (assoc {:data (parse-header-and-data table-hic)}
    :table i))

(defn details-in-tables [bell-path]
  (->> bell-path
       (hsel/select (hsel/and
                      (hsel/class "stripe")
                      (hsel/child
                        (hsel/tag :table)
                        )))
       (map-indexed hic->tab)))

(defn parse-tower
  [tower-html]
  tower-html
  )