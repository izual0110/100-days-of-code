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



(do
  (vec (for [i (range 10)] (time (scount grid))))
  (println "start profiling")
  (prof/start)
  (time (scount grid))
  (println (prof/stop))
  (println "end profiling"))