(ns utils
  (:require [clj-async-profiler.core :as prof]))


(defn vec-insert [v i e] (vec (concat (take i v) [e] (drop i v))))
(defn vec-insertm [v i e] (vec (concat (take i v) e (drop i v))))
(defn vec-remove [v i] (into (subvec v 0 i) (subvec v (inc i))))

(defn find-start [a v]
  (let [c (count a)]
    (loop [j 0 i 0]
      (cond 
        (= j c) nil
        (= i (count (get a j))) (recur (inc j) 0)
        (= v (get-in a [j i])) [j i]
        :else (recur j (inc i))))))


(defn find-all [a v]
  (let [c (count a)]
    (loop [j 0 i 0 r #{}]
      (cond 
        (= j c) r
        (= i (count (get a j))) (recur (inc j) 0 r)
        (= v (get-in a [j i])) (recur j (inc i) (conj r [j i]))
        :else (recur j (inc i) r)))))


(defn permutations [s]
  (lazy-seq
   (if (seq (rest s))
     (apply concat (for [x s]
                     (map #(cons x %) (permutations (remove #{x} s)))))
     [s])))

(assert (= `([1 2] [2 1]) (permutations [1 2])))
(assert (= `([2 1] [1 2]) (permutations [2 1])))



(defn combinations [k coll]
  (cond
    (= k 0) (list '())
    (empty? coll) '()
    :else
    (concat
     (map #(cons (first coll) %) (combinations (dec k) (rest coll)))
     (combinations k (rest coll)))))


(defn full-combinations [coll]
  (mapcat #(combinations % coll) (range 1 (inc (count coll)))))

(assert (= `((1 2) (1 3) (2 3)) (combinations 2 [1 2 3])))
(assert (= `((1) (2) (3) (1 2) (1 3) (2 3) (1 2 3)) (full-combinations [1 2 3])))

;;use parse-long instead of to-long
(defn to-long [^String s] (parse-long s))

(assert (= 5 (to-long "5")))


(def directions [[0 -1] [0 1] [-1 0] [1 0]])

(defn find-neighbours [g [x y] f]
  (vec (for [[ox oy] directions
             :let [x' (+ x ox)
                   y' (+ y oy)
                   c (get-in g [x' y'])]
             :when (contains? f c)] [x' y'])))

(assert (= [[1 0] [1 2] [0 1] [2 1]]  (find-neighbours [[1 1 1] [1 5 1] [1 2 1]] [1 1] #{1 2})))


(defn merge-ranges [ranges]
  (let [r (sort-by first ranges)]
    (reduce (fn [acc [a b]]
              (let [l (peek acc)]
                (if (and (some? l) (>= (inc (second l)) a))
                  (assoc acc (dec (count acc)) [(first l) (max (second l) b)])
                  (conj acc [a b])))) [] r)))

(assert (= [[1 11]] (merge-ranges [[2 10] [1 2] [10 11]])))
(assert (= [[1 4]] (merge-ranges [[1 2] [3 4]])))
(assert (= [[1 2] [4 5]] (merge-ranges [[1 2] [4 5]])))
(assert (= [[1 10]] (merge-ranges [[1 10] [3 5]])))

(defmacro perf [warmup & body]
  `(try
     (dotimes [_# ~warmup] ~@body)
     (println "start profiling")
     (prof/start)
     (time (do ~@body))
     (finally
       (println (prof/stop))
       (println "stop profiling"))))


(assert (= 6 (perf 10 (+ 1 2 3))))