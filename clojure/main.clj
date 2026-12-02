(ns main
  (:require [clojure.java.io :as io]
            [utils.input :as input]))

(defn- run [year-arg day-arg]
  (let [year (parse-long (or year-arg ""))
        day (parse-long (or day-arg ""))]
    (when-not (and year (<= 2015 year 9999) day (<= 1 day 25))
      (throw (ex-info "Usage: bb -m main YEAR DAY (day 1–25)" {})))
    (let [path (format "%d/day_%02d.clj" year day)
          solution-ns (symbol (format "aoc.y%d.day-%02d" year day))]
      (when-not (.isFile (io/file path))
        (throw (ex-info (str "Missing solution: " path) {})))
      (load-file path)
      (let [one (ns-resolve solution-ns 'one)
            two (ns-resolve solution-ns 'two)
            input (input/get-input year day)]
        (println "Part 1:" (one input))
        (println "Part 2:" (two input))))))

(defn -main [& args]
  (try
    (apply run args)
    (catch Exception error
      (binding [*out* *err*]
        (println (.getMessage error)))
      (System/exit 1))))
