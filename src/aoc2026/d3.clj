(ns aoc2026.d3
  (:require [clojure.string :as str]
            [utils :as u]
            [clj-async-profiler.core :as prof]))

(def test_grid
  (->> (str/split (slurp "resources/aoc2026/3t.txt") #"\n")
       (mapv vec)))

(def test_grid2
  (->> (str/split (slurp "resources/aoc2026/3t2.txt") #"\n")
       (mapv vec)))

(def grid
  (->> (str/split (slurp "resources/aoc2026/3.txt") #"\n")
       (mapv vec)))

(defn scount [g]
  (let [tree? (fn [i j] (= (get-in g [i j]) \#))
        lrows (count g)
        lcolls (count (first g))]
    (apply + 
     (for [i (range lrows)
           j (range lcolls)
           :let [r (loop [l 1 s 0]
                      (if (or (>= (+ i l) lrows)
                              (>= (+ j l) lcolls))
                        s
                        (let [square? (and (tree? i j)
                                           (tree? (+ i l) j)
                                           (tree? i (+ j l))
                                           (tree? (+ i l) (+ j l)))]
                          (recur (inc l) (if square? (inc s) s)))))]
           :when (pos? r)] r))))


(assert (= 30 (scount test_grid)))
(assert (= 398 (scount grid)))



(comment
  (do
    (vec (for [i (range 100)] (time (scount grid))))
    (println "start profiling")
    (prof/start)
    (time (scount grid))
    (println (prof/stop))
    (println "end profiling")))



(defn scount-part2 [g]
  (let [lrows (count g)
        lcolls (count (first g))
        trees (set (for [i (range lrows)
                         j (range lcolls)
                         :when (= \# (get-in g [i j]))] [i j]))]
    (-> (for [[y1 x1] trees
               [y2 x2] trees
               :let [dy (- y2 y1)
                     dx (- x2 x1)]
               :when (or (not= dy 0) (not= dx 0))
               :let [p1 [(- y1 dx) (+ x1 dy)]
                     p2 [(- y2 dx) (+ x2 dy)]]
               :when (and (contains? trees p1)
                          (contains? trees p2))] 1) 
        vec
        count
        (/ 4))))

(assert (= 1 (scount-part2 test_grid2)))
(assert (= 2076 (scount-part2 grid)))


(comment
  (do
    (vec (for [i (range 10)] (time (scount-part2 grid))))
    (println "start profiling")
    (prof/start)
    (time (scount-part2 grid))
    (println (prof/stop))
    (println "end profiling")))