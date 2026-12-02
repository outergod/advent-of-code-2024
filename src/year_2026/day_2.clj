(ns year-2026.day-2
  (:require aoc
            [clojure.java.io :as io]
            [clojure.string :as s]))

(def input (s/trim-newline (slurp (io/resource "2026/day-2"))))
(def example-1 "roygbv")
(def example-2 "vbgyor")
(def example-3 "vvvvvv")
(def example-4 "rybryb")

(def waypoints "roygbv")
(def waypoints-map (reduce (fn [acc [i c]] (assoc acc c i)) {} (map-indexed (fn [i c] [i c]) waypoints)))
(def waypoints-size (count waypoints))

(defn solve [input]
  (second
   (reduce (fn [[idx distance] x]
             [x (+ distance
                   (if (= idx x)
                     waypoints-size
                     (mod (+ waypoints-size (- x idx)) waypoints-size)))])
           [0 0] input)))

(defn solve-1 [input]
  (solve (map waypoints-map input)))

(defn solve-2 [input]
  (solve (map
          #(if (= % waypoints-size) 0 %)
          (sort > (map (comp #(if (zero? %) waypoints-size %) waypoints-map) input)))))
