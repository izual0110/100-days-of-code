(ns aoc2026.d11
  (:require [clojure.string :as str]
            [utils :as u :refer [to-long]]
            [clj-async-profiler.core :as prof]))


(def test-instructions (str/split (slurp "resources/aoc2026/11t.txt") #"\n"))
(def instructions (str/split (slurp "resources/aoc2026/11.txt") #"\n"))

(defn parse [s]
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

(assert (= 45277 ((parse "acc = 47303 - acc") 2026)))

(assert (= 3545 (->> test-instructions
                     (map parse)
                     (reduce (fn [acc f] (f acc)) 2026))))

(assert (= 26325365 (->> instructions
                         (map parse)
                         (reduce (fn [acc f] (f acc)) 2026))))