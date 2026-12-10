(ns aoc2026.d7
  (:require [clojure.string :as str]
            [utils :as u :refer [to-long]]
            [clj-async-profiler.core :as prof]))


(def test-instructions (str/split (slurp "resources/aoc2026/7t.txt") #"\n"))
(def instructions (str/split (slurp "resources/aoc2026/7.txt") #"\n"))


(defn parse [s]
  (cond 
    (.contains s " is at ") (let [[_ l a b] (re-matches #"(\w+) is at (\d+),(\d+)" s)] {l {:f :is  :a (to-long a) :b (to-long b)}})
    (.contains s " is between ") (let [[_ l a b] (re-matches #"(\w+) is between (\w+) and (\w+)" s)] {l {:f :between :a a :b b}})
    (.contains s " is ") (let [[_ l a b from] (re-matches #"(\w+) is (\+?-?\d+),(\+?-?\d+) from (\w+)" s)] {l {:f :from :a (to-long a) :b (to-long b) :src from}})
    ))

(defn run-fn [i v]
 (let [a (:a v)
       b (:b v)
       f (:f v)
       src (:src v)]
   (cond
     (= f :is) [a b]
     (= f :between) (let [[x1 y1] (run-fn i (get i a))
                          [x2 y2] (run-fn i (get i b))] [(/ (+ x1 x2) 2) (/ (+ y1 y2) 2)])
     (= f :from) (let [[x1 y1] (run-fn i (get i src))] [(+ x1 a) (+ y1 b)]))))

(defn calc [instructions]
  (run-fn instructions (get instructions "SHOVEL")))


(assert (= "10185,13797" (->> test-instructions
                              (map parse)
                              (apply merge)
                              calc
                              (str/join ","))))

(assert (= "15684,14878" (->> instructions
                              (map parse)
                              (apply merge)
                              calc
                              (str/join ","))))

