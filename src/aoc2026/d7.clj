(ns aoc2026.d7
  (:require [clojure.string :as str]
            [utils :as u :refer [to-long]]
            [clj-async-profiler.core :as prof]))


(def test-instructions (str/split (slurp "resources/aoc2026/7t.txt") #"\n"))
(def instructions (str/split (slurp "resources/aoc2026/7.txt") #"\n"))


(defn parse [s]
  (cond 
    (.contains s " is at ") (let [[_ l a b] (re-matches #"(\w+) is at (\d+),(\d+)" s)] {:f :is :l l :a (to-long a) :b (to-long b)})
    (.contains s " is between ") (let [[_ l a b] (re-matches #"(\w+) is between (\w+) and (\w+)" s)] {:f :between :l l :a a :b b})
    (.contains s " is ") (let [[_ l a b from] (re-matches #"(\w+) is (\+?-?\d+),(\+?-?\d+) from (\w+)" s)] {:f :is-from :l l :a (to-long a) :b (to-long b) :from from})
    ))


(parse "B is +17,-161 from A")



(->> test-instructions
     (map parse)
      (into {} (map (juxt :l identity))))