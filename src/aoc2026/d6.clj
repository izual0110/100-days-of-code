(ns aoc2026.d6
  (:require [clojure.string :as str]
            [utils :as u]
            [clj-async-profiler.core :as prof]))


(def test-instructions (str/split (slurp "resources/aoc2026/6t.txt") #"\n"))
(def instructions (str/split (slurp "resources/aoc2026/6.txt") #"\n"))

(defn parse-instruction [s]
  (let [[f o] (str/split s #"-")
                f (Long/parseLong f)
        o (->> (str/split o #",")
               (map Long/parseLong))]
    (reduce (fn [acc v]
              (-> acc
                  (update f (fnil conj #{}) v)
                  (update v (fnil conj #{}) f)))
            {} o)))

(defn remove-from-g [graph keys value]
  (reduce (fn [acc v] (if (contains? acc v)
                        (update acc v disj value)
                        acc)) graph keys))

(defn calc [g]
  (loop [g g]
    (if (= 1 (count g))
      (first g)
      (let [nodes-to-remove (filter #(<= (->> %1 second count) 3) g)
            new-g (apply dissoc g (keys nodes-to-remove))
            new-g (reduce (fn [acc [k v]] (remove-from-g acc v k)) new-g nodes-to-remove)]
        (recur new-g)))))

(assert (= {312 #{361 502 1088 1361}, 361 #{312}, 502 #{312}, 1088 #{312}, 1361 #{312}} (parse-instruction "312-502,1088,361,1361")))

(assert (= 6 (->> test-instructions
                  (map parse-instruction)
                  (apply merge-with into)
                  calc
                  first)))

(assert (= 1555 (->> instructions
                     (map parse-instruction)
                     (apply merge-with into)
                     calc
                     first)))

(defn find-distances [graph start]
  (loop [c [start] d {start 0}]
    (if (empty? c)
      d
      (let [f (first c)
            neighbors (->> (get graph f)
                           (remove #(contains? d %)))
            distance (inc (get d f))]
        (recur (concat (next c) neighbors) 
               (reduce #(assoc %1 %2 distance) d neighbors))))))

(defn coords [da db l]
  (let [y (/ (- (+ da db) l) 2)
        x (- da y)]
    [x y]))

(defn find-light [g]
  (let [[n1 n2 n3 _] (->> g
                          (filter #(= (->> %1 second count) 2))
                          (map first))
        distances (find-distances g n1)
        near-corner (if (> (get distances n2) (get distances n3)) n3 n2)
        da (find-distances g n1)
        db (find-distances g near-corner)
        l (get da near-corner)]
    (into {}
          (for [k (keys g)]
            [k (coords (get da k)
                       (get db k)
                       l)]))))
      

(->> test-instructions
     (map parse-instruction)
     (apply merge-with into)
     find-light)