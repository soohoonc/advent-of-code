(ns aoc.y2026.day-01
  (:require [clojure.string :as str]))

(defn one [input]
  (let [counter (->>
                 (str/split-lines input)
                 (map parse-long)
                 (reduce (fn [counts number]
                           (update counts number (fnil inc 0)))
                         {}))
        result (->> counter
                    (sort-by second >)
                    (take 3)
                    (mapv first))]
    (reduce * result)))

(defn two [input]
  (let [counter (->>
                 (str/split-lines input)
                 (map parse-long)
                 (reduce (fn [counts number]
                           (update counts number (fnil inc 0)))
                         {}))
        result (->> counter
                    (sort-by second <)
                    (take 3)
                    (mapv first))]
    (reduce * result)))

