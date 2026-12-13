(ns aoc2026.d10
  (:require [clojure.string :as str]
            [utils :as u]
            [clj-async-profiler.core :as prof])
  (:import [java.util PriorityQueue]))

(def test-regions (str/split (slurp "resources/aoc2026/10t.txt") #"\n\n"))
(def regions (str/split (slurp "resources/aoc2026/10.txt") #"\n\n"))


(defn parse [r]
  (-> r
      (str/split #"\n")
      (->> (map vec))
      vec))

(defn find-paths [p]
  (loop [q (into clojure.lang.PersistentQueue/EMPTY (u/find-all p \@)) d {}]
    (if (empty? q)
      (->> (u/find-all p \S)
          (map #(get d %)))
      (let [f (first q)
            n (u/find-neighbours p f #{\. \S})
            min-n (->> n
                       (map #(get d %))
                       (filter #(some? %))
                       (reduce (fn
                                 ([] 0)
                                 ([acc x] (min acc x)))))
            n (remove #(contains? d %) n)]
        (recur (apply conj (pop q) n) (assoc d f (inc min-n)))))))

(assert (= 48384 (->> test-regions
                      (map parse)
                      (map find-paths)
                      (map #(apply + %))
                      (apply *))))

(assert (= 31473598464 (->> regions
                            (map parse)
                            (map find-paths)
                            (map #(apply + %))
                            (apply *))))


(defn- shelter-distances [p shelters walkable]
  (loop [q (into clojure.lang.PersistentQueue/EMPTY shelters)
         d (zipmap shelters (repeat 0))]
    (if-let [pos (peek q)]
      (let [n (remove #(contains? d %) (u/find-neighbours p pos walkable))
            steps (inc (d pos))]
        (recur (into (pop q) n) (into d (map #(vector % steps)) n)))
      d)))


;;created by AI =)
(defn find-paths-v2 [p]
  (let [start (u/find-all p \@)
        finish (u/find-all p \S)
        robot-count (count start)
        walkable #{\. \S \@}
        distances (shelter-distances p finish walkable)
        ;; One broadcast can move multiple robots, so sum would overestimate.
        estimate (fn [points] (reduce max 0 (map distances points)))
        find-neighbours (fn [points]
                          (for [[ox oy] u/directions]
                            (set (for [[x y :as pos] points
                                       :let [dest [(+ x ox) (+ y oy)]]]
                                   (if (walkable (get-in p dest)) dest pos)))))
        q (PriorityQueue. 11 (fn [[fa ga] [fb gb]]
                               (let [order (compare fa fb)]
                                 (if (zero? order) (compare gb ga) order))))]
    (when (and (= robot-count (count finish)) (every? distances start))
      (.add q [(estimate start) 0 start])
      (loop [d {start 0}]
        (when-let [[_ steps points] (.poll q)]
          (cond
            (not= steps (d points)) (recur d)
            (= points finish) steps
            :else
            (let [next-steps (inc steps)]
              (recur (reduce (fn [d candidate]
                               (if (and (= robot-count (count candidate))
                                        (< next-steps (get d candidate Long/MAX_VALUE)))
                                 (do (.add q [(+ next-steps (estimate candidate)) next-steps candidate])
                                     (assoc d candidate next-steps))
                                 d))
                             d
                             (find-neighbours points))))))))))



(assert (= [21 16 34] (->> test-regions
                           (map parse)
                           (pmap find-paths-v2))))


(assert (= 798033600 (->> regions
                          (map parse)
                          (map find-paths-v2)
                          (apply *))))

(comment
  (do
    (println "start profiling")
    (prof/start)
    (time (->> regions
               (map parse)
               first
               find-paths-v2))
    (println (prof/stop))
    (println "end profiling")))
