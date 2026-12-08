(ns year-2026.day-7
  (:require aoc
            [clojure.java.io :as io]
            [clojure.string :as s]
            [clojure.set :as set]))

(def input (s/trim-newline (slurp (io/resource "2026/day-7"))))
(def example (s/trim-newline (slurp (io/resource "2026/day-7-example"))))

(defn parse [input]
  (let [location-re #"([A-Z]+) is at (\d+),(\d+)"
        offset-re #"([A-Z]+) is ([-+]\d+),([-+]\d+) from ([A-Z]+)"
        between-re #"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)"]
    (for [line (s/split-lines input)]
      (condp (comp next re-find) line
        location-re :>> (fn [[id x y]] [:location id [(parse-long x) (parse-long y)]])
        offset-re   :>> (fn [[id x y id1]] [:offset id [id1 (parse-long x) (parse-long y)]])
        between-re  :>> #(vector :between (first %) (vec (next %)))))))

(defmulti equation (fn [_ [op & _]] op))

(defmethod equation :location [axis [_ var pos]]
  {var 1 :k (- (nth pos axis))})

(defmethod equation :offset [axis [_ var0 [var1 & pos]]]
  {var0 1 var1 -1 :k (- (nth pos axis))})

(defmethod equation :between [_ [_ var0 [var1 var2]]]
  {var0 2 var1 -1 var2 -1})

(defn substitute [eq var expr]
  (into {}
        (remove (comp zero? second)
                (merge-with + (dissoc eq var) (update-vals expr #(* % (or (eq var) 0)))))))

(defn solve-for [eq v]
  (let [c (eq v)]
    (-> eq (dissoc v) (update-vals #(* % (/ -1 c))))))

(defn eliminate [eqs]
  (reduce (fn [store eq]
            (let [eq (reduce (fn [eq var] (substitute eq var (store var)))
                             eq (filter store (keys eq)))
                  ks (keys eq)]
              (cond
                (empty? ks) store
                (= [:k] ks) (throw (ex-info "Contradicting equations found" {}))
                :else
                (let [var (first (remove #{:k} ks))
                      expr (solve-for eq var)]
                  (-> store (assoc var expr) (update-vals #(substitute % var expr)))))))
          {} eqs))

(defn solve [input v]
  (let [inst (parse input)
        axes (map (fn [axis] (eliminate (map #(equation axis %) inst))) [0 1])]
    (mapv (fn [eqs]
            (let [expr (eqs v)]
              (if (and expr (set/subset? (keys expr) #{:k}))
                (long (or (expr :k) 0))
                (throw (ex-info "Could not solve for var" {:var v})))))
          axes)))

(defn solve-1 [input]
  (solve input "SHOVEL"))

(defn solve-2 [input]
  (solve input "X"))
