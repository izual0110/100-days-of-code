(ns aoc2026.d11
  (:require [clojure.string :as str]
            [utils :as u :refer [to-long]]
            [clj-async-profiler.core :as prof]))


(def test-instructions (str/split (slurp "resources/aoc2026/11t.txt") #"\n"))
(def instructions (str/split (slurp "resources/aoc2026/11.txt") #"\n"))

(defn str->fn [s]
  (let [[_ e condition c-value] (re-matches #"acc = (.+?)(?: if acc ([><]) (-?\d+))?" s)
        [_ a sign b] (re-matches #"(.+) ([-\+]) (.+)" e)
        sign (if (= sign "-") - +)]
    (fn [x]
      (cond
        (and (= condition ">") (<= x (parse-long c-value))) x
        (and (= condition "<") (>= x (parse-long c-value))) x
        :else (if (= a "acc")
                (sign x (parse-long b))
                (sign (parse-long a) x))))))

(assert (= 45277 ((str->fn "acc = 47303 - acc") 2026)))

(assert (= 3545 (->> test-instructions
                     (map str->fn)
                     (reduce (fn [acc f] (f acc)) 2026))))

(assert (= 26325365 (->> instructions
                         (map str->fn)
                         (reduce (fn [acc f] (f acc)) 2026))))


(let [fns (->> test-instructions
               (map str->fn))
      locations [412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447,
                 448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477,
                 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507]]
  (map (fn [x] (reduce (fn [acc f] (f acc)) x fns)) locations))