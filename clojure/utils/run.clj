(require '[clojure.java.io :as io])

(load-file (.getPath (io/file (.getParent (io/file *file*)) "input.clj")))

(when-not (<= 2 (count *command-line-args*) 3)
  (throw (ex-info "Usage: bb clojure/utils/run.clj <year> <day> [input-file]" {})))

(let [[year day input-file] *command-line-args*
      day (parse-long day)
      solution-ns (symbol (format "aoc.y%s.day-%02d" year day))]
  (load-file (.getPath (io/file utils.input/clojure-dir year (format "day_%02d.clj" day))))
  (let [input (if input-file
                (utils.input/get-input input-file)
                (utils.input/get-input year day))]
    (doseq [[label part] [["Part 1:" 'one] ["Part 2:" 'two]]]
      (when-let [solve (ns-resolve solution-ns part)]
        (println label (solve input))))))
