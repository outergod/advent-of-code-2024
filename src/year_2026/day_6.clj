(ns year-2026.day-6
  (:require aoc
            [clojure.java.io :as io]
            [clojure.string :as s]
            [clojure.set :as set]))

(def input (s/trim-newline (slurp (io/resource "2026/day-6"))))
(def example (s/trim-newline (slurp (io/resource "2026/day-6-example"))))

(defn parse [input]
  (reduce (fn [g [a b]]
            (-> g (update a (fnil conj #{}) b) (update b (fnil conj #{}) a)))
          {}
          (for [line (s/split-lines input)
                :let [[from & tos] (map parse-long (re-seq #"\d+" line))]
                to tos]
            [from to])))

(defn trim [grid]
  (let [fringe (set (keep (fn [[k v]] (when (< (count v) 4) k)) grid))]
    (update-vals (apply dissoc grid fringe) #(set/difference % fringe))))

(defn solve-1 [input]
  (->> input parse (iterate trim) (drop-while #(> (count %) 1)) first keys first))

(defn measure [grid p0]
  (let [f (fn [frontier seen distance]
            (if (empty? frontier)
              seen
              (let [[new seen] (reduce (fn [[new seen] node]
                                         (reduce (fn [[new seen] neighbor]
                                                   (if (seen neighbor)
                                                     [new seen]
                                                     [(conj new neighbor) (assoc seen neighbor distance)]))
                                                 [new seen] (grid node)))
                                       [#{} seen] frontier)]
                (recur new seen (inc distance)))))]
    (f #{p0} {p0 0} 1)))

(def fixtures [[47 30] [29 59] [56 35]])
(def transformations
  [(fn [[x y]] [x y])
   (fn [[x y]] [(* -1 y) x])
   (fn [[x y]] [(* -1 x) (* -1 y)])
   (fn [[x y]] [y (* -1 x)])
   (fn [[x y]] [(* -1 x) y])
   (fn [[x y]] [y x])
   (fn [[x y]] [x (* -1 y)])
   (fn [[x y]] [(* -1 y) (* -1 x)])])

(defn solve-2 [input fixtures id]
  (let [grid (-> input parse)
        n (int (Math/sqrt (count grid)))
        corners (into {} (filter (fn [[_ v]] (= 2 (count v))) grid))
        c0 (ffirst corners)
        c0-distances (measure grid c0)
        c1 (first (second (sort-by (comp c0-distances first) corners)))
        c1-distances (measure grid c1)
        coordinates (fn [id]
                      (let [d0 (c0-distances id)
                            d1 (c1-distances id)]
                        [(/ (+ (- d0 d1) (- n 1)) 2)
                         (/ (- (+ d0 d1) (- n 1)) 2)]))
        lights (map coordinates [1 2 3])
        transform (some (fn [f]
                          (let [lights (map f lights)
                                shift (mapv - (first fixtures) (first lights))
                                shiftf (fn [a] (mapv + a shift))]
                            (and (= fixtures (map shiftf lights))
                                 (comp shiftf f))))
                        transformations)]
    (transform (coordinates id))))
