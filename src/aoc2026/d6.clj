(ns aoc2026.d6
  (:require [clojure.string :as str]))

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

(defn- read-graph [path]
  (->> (str/split-lines (slurp path))
       (map parse-instruction)
       (apply merge-with into)))

(def test-graph (read-graph "resources/aoc2026/6t.txt"))
(def graph (read-graph "resources/aoc2026/6.txt"))

(defn calc [g]
  (if (= 1 (count g))
    (first g)
    (let [inside? #(> (count (g %)) 3)]
      (recur (into {} (for [[id neighbors] g :when (inside? id)]
                       [id (into #{} (filter inside?) neighbors)]))))))

(assert (= {312 #{361 502 1088 1361}, 361 #{312}, 502 #{312}, 1088 #{312}, 1361 #{312}} (parse-instruction "312-502,1088,361,1361")))

(assert (= 6 (first (calc test-graph))))
(assert (= 1555 (first (calc graph))))

(defn find-distances [g start]
  (loop [layer #{start} distance 0 distances {}]
    (if (empty? layer)
      distances
      (let [distances (reduce #(assoc %1 %2 distance) distances layer)
            next-layer (into #{} (comp (mapcat g) (remove distances)) layer)]
        (recur next-layer (inc distance) distances)))))

(defn coords [da db width]
  ;; From [0 0] and [width 0]: da = x + y, db = width - x + y.
  (let [y (/ (- (+ da db) width) 2)]
    [(- da y) y]))

(defn grid-positions [g]
  (let [[a & other-corners] (filter #(= 2 (count (g %))) (keys g))
        da (find-distances g a)
        b (apply min-key da other-corners)
        db (find-distances g b)
        width (da b)]
    (into {} (for [[id distance] da]
               [id (coords distance (db id) width)]))))

(def orientations
  (for [axis-order [identity reverse]
        sx [1 -1]
        sy [1 -1]]
    #(mapv * [sx sy] (axis-order %))))

(defn orient [points targets]
  (let [[anchor-id anchor] (first targets)]
    (some (fn [rotate]
            (let [offset (mapv - anchor (rotate (points anchor-id)))
                  transform #(mapv + offset (rotate %))]
              (when (every? (fn [[id target]] (= target (transform (points id))))
                            targets)
                (update-vals points transform))))
          orientations)))

(defn calc2 [g targets id]
  (-> g 
      grid-positions 
      (orient targets) 
      (get id)))

(assert (= [12 22] (calc2 test-graph {1 [11 20], 2 [10 22], 3 [12 20]} 7)))
(assert (= [30 50] (calc2 graph {1 [47 30], 2 [29 59], 3 [56 35]} 2026)))