(ns  aoc2024.d20
  (:require [clojure.string :as str]
            [utils :as u]))


(def test-racetrack (str/split (slurp "resources/aoc2024/d20_t") #"\n"))
(def racetrack (str/split (slurp "resources/aoc2024/d20") #"\n"))


(defn dijkstra [m [si sj] [ei ej]]
  (let [find-neighbours (fn [i j r] (for [[oi oj] [[-1 0][1 0][0 1][0 -1]]
                                        :let [i' (+ i oi)
                                              j' (+ j oj)
                                              x (get-in m [i' j'])]
                                        :when (and (not (nil? x)) (not= x \#))] [i' j' (inc r)]))]
    (loop [points (sorted-set-by (fn [[a1 b1 r1] [a2 b2 r2]] (compare [r1 a1 b1] [r2 a2 b2])) [si sj 0]) v {}]
      (cond 
        (empty? points) v
        (contains? v [ei ej]) v
        :else (let [[i j r] (first points)
                    neighbours (filter (fn [[i j r]] (let [v' (v [i j])] (or (nil? v') (< r v')))) (find-neighbours i j r))
                    points' (disj points [i j r])
                    tmp (v [i j])]
                (recur (apply conj points' neighbours) (if (or (nil? tmp) (< r tmp)) (assoc v [i j] r) v)))))))

(defn hack [sp m]
  (let [ss (u/find-start m \S)
        ee (u/find-start m \E)
        ;; A faster route only uses distances shorter than the baseline.
        from-start (dijkstra m ss ee)
        from-end (dijkstra m ee ss)
        limit (- (from-start ee) sp)
        open? (fn [p outside] (not= \# (get-in m p outside)))]
    (count
     (for [[i j] (u/find-all m \#)
           :let [left [i (dec j)] right [i (inc j)]
                 up [(dec i) j] down [(inc i) j]
                 neighbours [left right up down]]
           ;; Preserve the original wall filter at the right and bottom edges.
           :when (or (and (open? left \#) (open? right nil))
                     (and (open? up \#) (open? down nil)))
           :when (or (not (pos? sp))
                     (seq (for [a neighbours
                                b neighbours
                                :let [da (from-start a) db (from-end b)]
                                :when (and da db (not= a b)
                                           (<= (+ da 2 db) limit))]
                            true)))]
       [i j]))))

(assert (= 5 (->> test-racetrack
  (mapv vec)
  (hack 20))))

(assert (= 1338 (->> racetrack
  (mapv vec)
  (hack 100))))

(defn hack2 [sp m]
  (let [mi (dec (count m))
        ss (u/find-start m \S)
        ee (u/find-start m \E)
        visited (dijkstra m ss ee)
        find-neighbours (fn [i j] (for [[oi oj] [[-1 0] [1 0] [0 1] [0 -1]]
                                        :let [i' (+ i oi)
                                              j' (+ j oj)
                                              r (visited [i j])
                                              x (visited [i' j'])]
                                        :when (= x (dec r))] [i' j']))
        all-points (loop [p [ee] r []]
                     (if (empty? p)
                       (vec (sort r))
                       (recur (apply conj (next p) (apply find-neighbours (first p))) (conj r (first p)))))]
    ((comp count flatten) (for [a (range (count all-points))]
                            (for [b (range a (count all-points))
                                  :let [[i1 j1] (get all-points a)
                                        [i2 j2] (get all-points b)
                                        d (+ (abs (- i2 i1)) (abs (- j2 j1)))]
                                  :when (and (<= d 20)
                                             (>= (- (abs (- (visited [i1 j1]) (visited [i2 j2]))) d) sp))] 1)))))


(assert (= 285 (->> test-racetrack
                    (mapv vec)
                    (hack2 50))))

(assert (= 975376 (->> racetrack
                       (mapv vec)
                       (hack2 100))))

