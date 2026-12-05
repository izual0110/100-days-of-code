(ns aoc2026.d4
  (:require [clojure.string :as str]
            [utils :as u]
            [clj-async-profiler.core :as prof]))


(def test_barcodes (str/split (slurp "resources/aoc2026/4t.txt") #"\n"))
(def test_barcodes2 (str/split (slurp "resources/aoc2026/4t2.txt") #"\n"))
(def barcodes (str/split (slurp "resources/aoc2026/4.txt") #"\n"))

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

(defn calc-instructions [b]
  (cond
    (re-matches #"\?+" b) 1
    (re-matches #"\?*[roygbv]\?*" b) 1
    :else (validate b)))

(assert (= 1 (calc-instructions "??g?????")))
(assert (= 1 (calc-instructions "????")))
(assert (= 1 (calc-instructions "v?")))
(assert (= 1 (calc-instructions "b??????")))
(assert (= 2 (calc-instructions "?rv")))


(assert (= 16 (->> test_barcodes
                   (map calc-instructions)
                   (apply +))))


(assert (= 8101 (->> barcodes
     (map calc-instructions)
     (apply +))))


(assert (= 16 (->> test_barcodes2
                   (apply str)
                   calc-instructions)))

(assert (= 1628 (->> barcodes
                     (apply str)
                     calc-instructions)))