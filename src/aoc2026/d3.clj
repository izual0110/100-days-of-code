(ns aoc2026.d3
  (:require [clojure.string :as str]
            [utils :as u]
            [clj-async-profiler.core :as prof]))

(def test_grid 
  (->> (str/split (slurp "resources/aoc2026/3t.txt") #"\n")
       (mapv vec)))
(def grid
  (->> (str/split (slurp "resources/aoc2026/3.txt") #"\n")
       (mapv vec)))

(defn scount [g]
  (let [tree? (fn [i j] (= (get-in g [i j]) \#))
        lrows (count g)
        lcolls (count (first g))
        tcount (for [i (range lrows)
                     j (range lcolls)]
                 (loop [l 1 s 0]
                   (if (or (> (+ i l) lrows)
                           (> (+ j l) lcolls))
                     s
                     (let [p0 (tree? i j)
                           p1 (tree? (+ i l) j)
                           p2 (tree? i (+ j l))
                           p3 (tree? (+ i l) (+ j l))]
                       (recur (inc l) (+ s (if (and p0 p1 p2 p3) 1 0)))))))]
    (apply + tcount)))


(assert (= 30 (scount test_grid)))
(assert (= 398 (scount grid)))