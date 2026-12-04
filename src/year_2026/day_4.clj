(ns year-2026.day-4
  (:require aoc
            [clojure.java.io :as io]
            [clojure.string :as s]))

(def input (s/trim-newline (slurp (io/resource "2026/day-4"))))
(def examples
  (map (fn [x] (-> (format "2026/day-4-example-%s" x) io/resource slurp s/trim-newline))
       (range 1 3)))

(defn parse [input]
  (->> input s/split-lines (map vec)))

(defn foldable? [code seq]
  (->> code
       (partition-all (count seq))
       (reduce (fn [seq snippet]
                 (and seq
                      (let [new (map (fn [a b]
                                       (cond
                                         (= a b) a
                                         (= a \?) b
                                         (= b \?) a
                                         :else false))
                                     seq snippet)]
                        (and (every? identity new)
                             (concat new
                                     (take-last (- (count seq) (count new)) seq))))))
               seq)))

(defn smallest-fold [code]
  (some (partial foldable? code)
        (map #(take % code) (range 1 (inc (count code))))))

(defn solve-1 [input]
  (->> input parse (map (comp count smallest-fold)) (reduce +)))

(defn solve-2 [input]
  (->> input parse (apply concat) smallest-fold count))
