(ns aoc.y2026.day-02
  (:require [clojure.string :as str]))
(def waypoints "roygbv")

;; at distance d, mod 6 gives you current waypoint you
;; calculate forward steps in target waypoint - current waypoint (negative mode handles) but we want to deal with distances 1-6 not 0-5 so we (+ 1 dstance (mod (- target distance 1) 6))
(defn one [input]
  (reduce
   (fn [distance target] ; acc is current distance, cur is the target index
     (+ distance 1 (mod (- target distance 1) 6)))
   0
   (map #(str/index-of waypoints %) (str/trim input))))

;; optimal rearangement is rvbgyo (to flow to opposite end)
(defn two [input]
  (one (str/join
        (sort-by #(str/index-of "rvbgyo" %) (str/trim input)))))
