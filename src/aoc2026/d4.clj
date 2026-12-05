(ns aoc2026.d4
  (:require [clojure.string :as str]
            [utils :as u]
            [clj-async-profiler.core :as prof]))


(def test_barcodes (str/split (slurp "resources/aoc2026/4t.txt") #"\n"))
(def barcodes (str/split (slurp "resources/aoc2026/4.txt") #"\n"))

(defn normalize [b]
  (loop [i 0 r (vec b) v {}]
    (let [c (get b i)]
      (if (>= i (count r))
        r
        (cond
          (= \? c) (recur (inc i) r v)
          (contains? v c) (recur (inc i) (assoc r i (get v c)) v)
          :else (recur (inc i) (assoc r i (count v)) (assoc v c (count v))))))))

(defn validate [s] 
  (loop [w (vec s) i 0 pi 1]
    (cond 
      (= (count w) i) pi
      (= (get w i) \?) (recur w (inc i) pi)
      (= (get w i) (get w (mod i pi))) (recur w (inc i) pi)
      (and (not= (get w i) (get w (mod i pi)))
           (= (get w (mod i pi)) \?)) (recur (assoc w (mod i pi) (get w i)) (inc i) pi)
      (and (not= (get w i) (get w (mod i pi)))
           (= (get w i) \?)) (recur (assoc w i (get w i)) (inc i) pi)
      :else (recur (vec s) 1 (inc pi)))))

(validate "?rv")

(assoc (vec "abc") 0 \z)
(normalize "g??ov?")
(normalize "yr??yy?")

(assoc [0 1 2] 1 6)

(defn calc-instructions [b]
  (cond
    (re-matches #"\?+" b) 1
    (re-matches #"\?*[roygbv]\?*" b) 1
    :else (validate b)))

(calc-instructions "??g?????")
(calc-instructions "????")
(calc-instructions "v?")
(calc-instructions "b??????")


(calc-instructions "?rv")




(->> test_barcodes
      (map calc-instructions)
     (apply +))

;;(3 + 2 + 5 + 4 + 1 + 1)

(assert (= 8101 (->> barcodes
     (map calc-instructions)
     (apply +))))

(do
  (vec (for [i (range 10)] (time (->> barcodes
                                      (map calc-instructions)
                                      (apply +)))))
  (println "start profiling")
  (prof/start)
  (time (->> barcodes
             (map calc-instructions)
             (apply +)))
  (println (prof/stop))
  (println "end profiling"))

(re-matches #"\?+" "a a ?")