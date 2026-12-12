(ns aoc2026.d2
  (:require [clojure.string :as str]
            [utils :as u]
            [clj-async-profiler.core :as prof]))


(def string (slurp "resources/aoc2026/2.txt"))

(def colors "roygbv")

(.indexOf "roygbv" (int \r))

(defn calc [string]
  (loop [p 0 cs string s 0]
    (if (empty? cs) 
      s
      (let [index (.indexOf ^String colors (int (first cs)))]
        (recur index (next cs) (+ s (if (> index p) 
                                      (- index p)
                                      (+ index (- (count colors) p)))))))))

(assert (= 16 (->> "obbvb"
                   vec
                   calc)))

(assert (= 11 (->> "roygbv"
                    vec
                    calc)))

(assert (= 35 (->> "vvvvvv"
                   vec
                   calc)))

(assert (= 3660 (->> string
                   vec
                   calc)))


(defn calc2 [fr]
  (let [n (reduce + (vals fr))
        size (count colors)
        min-index (or (->> (range 1 size)
                           (filter #(contains? fr (get colors %))) 
                           first) size)]
    (+ (* size (dec n)) min-index)))

(assert (= 32 (->> "rybryb"
                    vec
                    frequencies
                    calc2)))

(assert (= 103 (->> "roygbvroygbvroygbv"
                    vec
                    frequencies
                    calc2)))

(assert (= 6067 (->> string
                     vec
                     frequencies
                     calc2)))



