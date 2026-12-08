(ns year-2026.day-8
  (:require aoc
            [clojure.java.io :as io]
            [clojure.string :as s]
            [clojure.set :as set]))

(def input (s/trim-newline (slurp (io/resource "2026/day-8"))))
(def example (s/trim-newline (slurp (io/resource "2026/day-8-example"))))

(defn parse [input]
  (let [coll (map second (re-seq #": ([^\n]+)" input))]
    (vec (conj (map parse-long (next coll)) (first coll)))))

(defn tri-step [r]
  (long (- (Math/sqrt (+ (* 2 r) 0.25)) 0.5)))

(defn tri [k]
  (quot (* k (inc k)) 2))

(defn lookup [seed x]
  (let [seed-length (count seed)]
    (if (< x seed-length)
      (nth seed x)
      (let [step (inc (tri-step (- x seed-length)))
            length (+ seed-length (tri step))]
        (recur seed (+ (dec step) (- (dec length) x)))))))

(defn solve [input offset]
  (let [[seed start length] (parse input)
        start (+ start offset)]
    (apply str
           (map (partial lookup seed) (range (dec start) (+ start (dec length)))))))

(defn solve-1 [input]
  (solve input 0))

(defn solve-2 [input]
  (solve input 100000000000000))
