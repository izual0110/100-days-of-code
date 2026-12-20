(ns aoc2026.d9
  (:require [clojure.string :as str]
            [utils :as u]))


(def test-mainboard (-> (slurp "resources/aoc2026/9t.txt")
                        (str/split  #"\n")
                        (->> (map vec))
                        vec))

(def test-mainboard2 (-> (slurp "resources/aoc2026/9t2.txt")
                        (str/split  #"\n")
                        (->> (map vec))
                        vec))

(def mainboard (-> (slurp "resources/aoc2026/9.txt")
                           (str/split  #"\n")
                           (->> (map vec))
                           vec))

(def pipes {\| #{:u :d}
            \- #{:l :r}
            \F #{:d :r}
            \7 #{:d :l}
            \L #{:u :r}
            \J #{:u :l}})

(defn fits? [pipe direction neighbor opposite]
  (or (= neighbor \.)
      (= (contains? (get pipes pipe) direction)
         (contains? (get pipes neighbor) opposite))))
                    
(defn calc [m]      
  (let [p (for [i (range (count m))
                j (range (count (first m)))] [i j])
        get-left (fn [m [i j]] (get-in m [i (dec j)]))
        get-right (fn [m [i j]] (get-in m [i (inc j)]))
        get-up (fn [m [i j]] (get-in m [(dec i) j]))
        get-down (fn [m [i j]] (get-in m [(inc i) j]))
        get-neighbour-points (fn [[i j]] [[i (dec j)] [i (inc j)] [(dec i) j] [(inc i) j]])]
    (loop [p p m m]
      (if (empty? p)
        m
        (let [f (first p)
              v (get-in m f)]
          (if (not= v \.) (recur (rest p) m)
              (let [l (get-left m f)
                    r (get-right m f)
                    u (get-up m f)
                    d (get-down m f)
                    candidates (for [pipe (keys pipes)
                                     :when (and (fits? pipe :l l :r)
                                                (fits? pipe :r r :l)
                                                (fits? pipe :u u :d)
                                                (fits? pipe :d d :u))]
                                 pipe)]
                (if (= (count candidates) 1)
                  (recur (apply conj (rest p) (get-neighbour-points f)) (assoc-in m f (first candidates)))
                  (recur (rest p) m)))))))))


(def print-times
  {\| 2
   \- 3
   \F 5
   \7 7
   \L 11
   \J 13})

(defn calc-print-time [board]
  (reduce +
          (for [y (range (count board))
                x (range (count (get board y)))
                :let [tile (get-in board [y x])]]
            (* (get print-times tile 0)
               (+ 1 y (* 1000 x))))))

(assert (= 290521 (->> test-mainboard
                       calc
                       (mapv #(apply str %))
                       calc-print-time)))

(assert (= 1853455 (->> test-mainboard2
                        calc
                        (mapv #(apply str %))
                        calc-print-time)))

(assert (= 7983854902 (->> mainboard
                       calc
                       (mapv #(apply str %))
                       calc-print-time)))
