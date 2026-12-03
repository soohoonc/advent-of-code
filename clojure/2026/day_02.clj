(ns aoc.y2026.day-02
  (:require [clojure.string :as str]))

(defn one [input]
  (reduce
   (fn [distance target]
     (+ distance 1 (mod (- target distance 1) 6)))
   0
   (map #(str/index-of "roygbv" %) (str/trim input))))

(defn two [input]
  (one (str/join
        (sort-by #(str/index-of "rvbgyo" %) (str/trim input)))))
