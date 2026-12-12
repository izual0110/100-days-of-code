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
  (println "find-paths-v2")
  (let [find-neighbours (fn [g points f]
                        (vec (for [[ox oy] u/directions]
                               (set (for [[x y] points
                                          :let [x' (+ x ox)
                                                y' (+ y oy)
                                                c (get-in g [x' y'])]]
                                      (if (contains? f c)
                                        [x' y']
                                        [x y]))))))]
    (println "s: " (u/find-all p \S))
    (loop [q (into clojure.lang.PersistentQueue/EMPTY [(u/find-all p \@)]) d {}]
      ;;(println "d:" (count d))
      ;;(when (= (mod (count d) 1000) 0) (println "d:" d))
      (if (empty? q)
        (->> (u/find-all p \S)
             (get d))
        (let [f (first q)
              n (find-neighbours p f #{\. \S \@})
              min-n (->> n
                         (map #(get d %))
                         (filter #(some? %))
                         (reduce (fn
                                   ([] 0)
                                   ([acc x] (min acc x)))))
              n (remove #(contains? d %) n)]
          ;;(println "next n:" n)
          (recur (apply conj (pop q) n) (assoc d f (inc min-n))))))))



(->> test-regions
     (map parse)
     ;;first 
     ;;find-paths-v2
     (map find-paths-v2)
     
     )


(+ 1 1)