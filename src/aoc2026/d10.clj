(ns aoc2026.d10
  (:require [clojure.string :as str]
            [utils :as u]
            [clj-async-profiler.core :as prof]))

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


(defn find-paths-v2 [p]
  (let [start (u/find-all p \@)
        finish (u/find-all p \S)
        find-values #{\. \S \@}
        find-neighbours (fn [g points]
                          (for [[ox oy] u/directions]
                            (set (for [[x y] points
                                       :let [x' (+ x ox)
                                             y' (+ y oy)
                                             c (get-in g [x' y'])]]
                                   (if (contains? find-values c)
                                     [x' y']
                                     [x y])))))]
    (loop [q (into clojure.lang.PersistentQueue/EMPTY [start]) d {start 0}]
      (if (or (contains? d finish) (empty? q))
        (get d finish)
        (let [f (peek q)
              n (find-neighbours p f)
              current-step (inc (get d f))
              n (remove #(contains? d %) n)]
          (recur (into (pop q) n) (reduce (fn [acc x] (assoc acc x current-step)) d n)))))))



(assert (= [21 16 34] (->> test-regions
                           (map parse)
                           (pmap find-paths-v2))))


(->> regions
     (map parse)
     first 
     find-paths-v2)

(comment 
  (do
    (println "start profiling")
    (prof/start)
    (time (->> regions
               (map parse)
               first
               find-paths-v2))
    (println (prof/stop))
    (println "end profiling"))
  )


;; (assert (= 123 (->> regions
;;                 (map parse)
;;                 (map find-paths-v2)
;;                 (apply *))))


(+ 1 1)