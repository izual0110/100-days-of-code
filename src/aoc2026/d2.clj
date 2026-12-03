(ns aoc2026.d2
  (:require [clojure.string :as str]
            [utils :as u]
            [clj-async-profiler.core :as prof]))


(def chars (slurp "resources/aoc2026/2.txt"))

(def colors "roygbv")

(.indexOf "roygbv" (int \r))

(defn calc [chars]
  (loop [p 0 cs chars s 0]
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

(assert (= 3660 (->> chars
                   vec
                   calc)))


(defn calc2 [fr]
  (let [count-color (count colors)
        r (->> fr 
               (map second)
               (reduce (fn [acc n] (+ acc (* 6 (dec n)))) 0))
        sc (set (map first fr))
        offset (loop [indexes (range (dec count-color) -1 -1) p 0 s 0]
                 (if (empty? indexes) s
                     (let [i (first indexes)
                           color (get colors i)
                           ni (next indexes)]
                       (cond
                         (not (contains? sc color)) (recur ni p s)
                         (= color \r) (recur ni p (+ s 6))
                         (< p i) (recur ni i (+ s (- i p)))
                         :else (recur ni i (+ s i (- count-color p)))))))]
    (+ r offset)))

(assert (= 32 (->> "rybryb"
                    vec
                    frequencies
                    calc2)))

(assert (= 103 (->> "roygbvroygbvroygbv"
                    vec
                    frequencies
                    calc2)))

(assert (= 6067 (->> chars
                     vec
                     frequencies
                     calc2)))



