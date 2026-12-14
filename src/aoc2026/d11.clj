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
        (= a "acc") (sign x (parse-long b))
        :else (sign (parse-long a) x)))))

(assert (= 45277 ((str->fn "acc = 47303 - acc") 2026)))

(assert (= 3545 (->> test-instructions
                     (map str->fn)
                     (reduce (fn [acc f] (f acc)) 2026))))

(assert (= 26325365 (->> instructions
                         (map str->fn)
                         (reduce (fn [acc f] (f acc)) 2026))))

(defn str->reverse-fn [s]
  (let [[_ e condition c-value] (re-matches #"acc = (.+?)(?: if acc ([><]) (-?\d+))?" s)
        [_ a sign b] (re-matches #"(.+) ([-+]) (.+)" e)
        n (parse-long (if (= a "acc") b a))
        c (some-> c-value parse-long)
        reverse-op (fn [[l r]]
                     (cond
                       (= sign "+")  [(- l n) (- r n)]
                       (= a "acc")   [(+ l n) (+ r n)]
                       :else         [(- n r) (- n l)]))]
    (fn [[l r]]
      (let [[rl rr] (reverse-op [l r])]
        (->> (case condition
               ">" [[(max rl (inc c)) rr] [l (min r c)]]
               "<" [[rl (min rr (dec c))] [(max l c) r]]
               [[rl rr]]) 
             (filterv (fn [[l r]] (<= l r))))))))

(assert (= 40 (->> test-instructions
                   reverse
                   (map str->reverse-fn)
                   (reduce (fn [acc f] (mapcat f acc)) [[2026 2026]])
                   (map (fn [[l r]] (inc (- r l))))
                   (reduce + 0))))

(assert (= 151371638198060 (->> instructions
                                reverse
                                (map str->reverse-fn)
                                (reduce (fn [acc f] (u/merge-ranges (mapcat f acc))) [[2026 2026]])
                                (map (fn [[l r]] (inc (- r l))))
                                (reduce + 0))))