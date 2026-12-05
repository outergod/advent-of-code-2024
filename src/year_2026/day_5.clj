(ns year-2026.day-5
  (:require aoc
            [clojure.java.io :as io]
            [clojure.string :as s]
            [clojure.math.combinatorics :as combo]))

(def input (s/trim-newline (slurp (io/resource "2026/day-5"))))
(def example (s/trim-newline (slurp (io/resource "2026/day-5-example"))))

(defn parse-button [s]
  (condp re-find s
    #"^\d+$" :>> (fn [n] (fn [s] (if (= "0" s) n (str s n))))
    #"^\*(\d+)$" :>> (fn [[_ n]] (fn [s] (str (* (Integer/parseInt s) (Integer/parseInt n)))))
    #"^/(\d+)$" :>> (fn [[_ n]] (fn [s] (str (quot (Integer/parseInt s) (Integer/parseInt n)))))
    #"^(\d+)->(\d+)$" :>> (fn [[_ a b]] (fn [s] (s/replace s a b)))
    #"^oct$" :>> (fn [_] (fn [s] (format "%o" (Integer/parseInt s))))
    #"^bksp$" :>> (fn [_] (fn [s] (if (= (count s) 1) "0" (subs s 0 (dec (count s))))))))

(defn parse [input]
  (->> input (re-seq #"\[([^\]]+)\]") (map (comp parse-button second))))

(defn solve-1 [input]
  (reduce (fn [acc s] (+ acc (Integer/parseInt s)))
          0
          (reduce (fn [acc fs] (conj acc (reduce (fn [acc f] (f acc)) "0" fs)))
                  #{} (combo/selections (parse input) 3))))

(defn solve-2 [input]
  (let [buttons (parse input)
        f (fn [open closed]
            (if-let [current (first open)]
              (let [closed (conj closed current)
                    next (->> (map #(% current) buttons) (remove closed) (filter (comp #(< % 5) count)))]
                (recur (disj (into open next) current) closed))
              closed))]
    (reduce + (map #(Integer/parseInt %) (f #{"0"} #{})))))
