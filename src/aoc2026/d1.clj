(ns aoc2026.d1
  (:require [clojure.string :as str]
            [utils :as u]))


(def test_ids (str/split (slurp "resources/aoc2026/1t.txt") #"\n"))
(def ids (str/split (slurp "resources/aoc2026/1.txt") #"\n"))


(assert (= 186276 (->> test_ids
                       (map Long/parseLong)
                       frequencies
                       (sort-by second)
                       (take-last 3)
                       (map first)
                       (apply *))))
(assert (= 41573070 (->> ids
                       (map Long/parseLong)
                       frequencies
                       (sort-by second)
                       (take-last 3)
                       (map first)
                       (apply *))))

(assert (= 193050 (->> test_ids
                       (map Long/parseLong)
                       frequencies
                       (sort-by second)
                       (take 3)
                       (map first)
                       (apply *))))

(assert (= 171338496 (->> ids
                         (map Long/parseLong)
                         frequencies
                         (sort-by second)
                         (take 3)
                         (map first)
                         (apply *))))