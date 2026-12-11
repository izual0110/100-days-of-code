(ns aoc2026.d8
  (:require [clojure.string :as str]
            [utils :as u :refer [to-long]]
            [clj-async-profiler.core :as prof]))

;;(\w+) is at (\d+),(\d+)
(defn parse [s] (let [[_ seed ps pl] (re-matches #"Seed: (\w+)\nPassword start: (\d+)\nPassword length: (\d+)" s)]
                  [seed (dec (to-long ps)) (to-long pl)]))

(def test-password (parse (slurp "resources/aoc2026/8t.txt")))
(def password  (parse (slurp "resources/aoc2026/8.txt")))

(defn lookup-pswd [[seed start length]]
  (loop [s (vec seed) lc 1]
    (if (< (count s) (+ start length))
      (recur (into s (reverse (subvec s (dec lc) (+ (dec lc) lc)))) (inc lc))
      (apply str (subvec s start (+ start length))))))


(assert (= "dceacbed" (-> test-password
                          lookup-pswd)))

(assert (= "kpthpshfkpscgfkp" (-> password
                                  lookup-pswd)))


;; Instead of generating the entire string, resolve each character independently.
;; 1. Find the step at which the character was appended by solving
;;    the quadratic equation: L(n) = seed-size + n * (n + 1) / 2.
;; 2. Calculate the character's offset within the appended block.
;; 3. Map the offset back to its original position, accounting for
;;    the reversed order of the copied characters.
;; 4. Repeat until the position falls within the original seed.
;;
;; All positions and offsets are zero-based.
(defn lookup-pswd2 [[seed start length]]
  (let [start (+ start 100000000000000)
        cs (count seed)]
    (for [p (range start (+ start length))] 
      (loop [p p]
        (if (< p cs)
          (nth seed p)
          (let [step (long (Math/ceil (/ (- (Math/sqrt (+ 1 (* 8 (- (inc p) cs)))) 1) 2)))
                offset (- p (+ cs (quot (* (dec step) step) 2)))]
            (recur (- (* 2 step) offset 2))))))))


(assert (= "edebcaac" (->> test-password
                           lookup-pswd2
                           (apply str))))

(assert (= "cgfkspthcgffhscg" (->> password
                           lookup-pswd2
                           (apply str))))

