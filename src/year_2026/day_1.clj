(ns year-2026.day-1
  (:require aoc
            [clojure.java.io :as io]
            [clojure.string :as s])
  (:import
   [java.lang Integer]))

(def example (slurp (io/resource "2026/day-1-example")))
(def input (slurp (io/resource "2026/day-1")))

(defn convert [input]
  (let [lines (s/split-lines input)]
    (map #(Integer/parseInt %) lines)))

(defn solve [input comp]
  (->> input convert
       (reduce (fn [acc x] (update acc x #(inc (or % 0)))) {})
       (sort-by second comp)
       (map first)
       (take 3)
       (reduce *)))

(defn solve-1 [input]
  (solve input >))

(defn solve-2 [input]
  (solve input <))
