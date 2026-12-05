(ns aoc2026.d5
  (:require [clojure.string :as str]
            [utils :as u]
            [clj-async-profiler.core :as prof]
            [clojure.set :refer [difference]]))


(def test-ops {"9" (fn [x] (+ (* x 10) 9))
               "*9" (fn [x] (* 9 x))
               "/2" (fn [x] (long (/ x 2)))
               "1->9" (fn [x] (-> x
                                  str
                                  (.replaceAll "1" "9")
                                  Long/parseLong))
               "oct" (fn [x] (-> x
                                 (Long/toString 8)
                                 Long/parseLong))
               "bksp" (fn [x] (long (/ x 10)))})

;;[1->9] [0->7] [bksp] [*6] [*9] [9] [2] [oct] [/3]
(def ops {"1->9" (fn [x] (-> x
                             str
                             (.replaceAll "1" "9")
                             Long/parseLong))
          "0->7" (fn [x] (-> x
                             str
                             (.replaceAll "0" "7")
                             Long/parseLong))
          "bksp" (fn [x] (long (/ x 10)))
          "*6" (fn [x] (* 6 x))
          "*9" (fn [x] (* 9 x))

          "9" (fn [x] (+ (* x 10) 9))
          "2" (fn [x] (+ (* x 10) 2))
          "oct" (fn [x] (-> x
                            (Long/toString 8)
                            Long/parseLong))
          "/3" (fn [x] (long (/ x 3)))})

(defn calc [ops] 
  (->> (for [o1 ops
             o2 ops
             o3 ops] (->> 0
                          (o1) (o2) (o3)))
       set
       (apply +)))



(assert (= 4268 (calc (vals test-ops))))
(assert (= 23815 (calc (vals ops))))


(defn calc2 [ops]
  (->> (loop [c #{0} v #{0}]
         (if (empty? c)
           v
           (let [values (for [t c
                              o ops] (o t))
                 new-c (->> values
                            (filter #(< %1 10000))
                            set)
                 new-c (difference new-c v)]
             (recur new-c (into v new-c)))))
       (apply +)))

(assert (= 35332647 (calc2 (vals test-ops))))

(assert (= 35332647 (calc2 (vals ops))))

(let [ops (vals test-ops)]
  (apply + (loop [c #{0} v #{0}]
             (if (empty? c)
               v
               (let [values (for [t c
                                  o ops] (o t))
                     new-c (->> values
                                (filter #(< %1 10000))
                                set)
                     new-c (difference new-c v)]
                 (recur new-c (into v new-c)))))))









(let [ops (vals ops)]
  (apply + (loop [c #{0} v #{0}]
             (if (empty? c)
               v
               (let [values (for [t c
                                  o ops] (o t))
                     new-c (->> values
                                (filter #(< %1 10000))
                                set)
                     new-c (difference new-c v)]
                 (recur new-c (into v new-c)))))))