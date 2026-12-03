(ns year-2026.day-3
  (:require aoc
            [clojure.java.io :as io]
            [clojure.string :as s]))

(def input (s/trim-newline (slurp (io/resource "2026/day-3"))))
(def examples (map (fn [x] (-> (format "2026/day-3-example-%s" x) io/resource slurp s/trim-newline)) (range 1 8)))

(defn parse-layout [s]
  (mapv (fn [line] (mapv #(= \# %) line)) (s/split-lines s)))

(defn solve-1 [input]
  (let [layout (parse-layout input)
        extent (count (first layout))]
    (reduce (fn [acc [y0 x0]]
              (+ acc
                 (reduce (fn [acc n]
                           (if (and (get-in layout [y0 (+ x0 n)])
                                    (get-in layout [(+ y0 n) x0])
                                    (get-in layout [(+ y0 n) (+ x0 n)]))
                             (inc acc) acc))
                         0 (range 1 (- extent (max x0 y0))))))
            0 (for [x (range 0 extent) y (range 0 extent) :when (get-in layout [y x])] [y x]))))

(defn solve-2 [input]
  (let [layout (parse-layout input)
        extent (count (first layout))]
    (reduce (fn [acc [y0 x0]]
              (+ acc
                 (reduce (fn [acc n]
                           (reduce (fn [acc [y x]]
                                     (if (and (get-in layout [(+ y0 y) (+ x0 x)])
                                              (get-in layout [(+ y0 y x) (+ x0 x (* -1 y))])
                                              (get-in layout [(+ y0 x) (+ x0 (* -1 y))]))
                                       (inc acc) acc))
                                   acc (for [y (range 0 n)] [y (- n (abs y))])))
                         0 (range 1 extent))))
            0 (for [x (range 0 extent) y (range 0 extent) :when (get-in layout [y x])] [y x]))))

