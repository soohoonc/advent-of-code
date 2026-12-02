(ns utils.input
  (:require [clojure.java.io :as io]))

(def clojure-dir
  (.getCanonicalFile (io/file (.getParent (io/file *file*)) "..")))

(defn get-input
  ([path] (slurp path))
  ([year day]
   (get-input (io/file clojure-dir (str year) "inputs" (format "%02d.txt" day)))))
