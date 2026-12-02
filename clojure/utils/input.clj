(ns utils.input
  (:require [babashka.http-client :as http]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.nio.file Files StandardCopyOption]))

(defn- session-token []
  (let [env-file (io/file "../.env")]
    (or (not-empty (some-> (System/getenv "AOC_SESSION") str/trim))
        (when (.isFile env-file)
          (when-let [[_ value] (re-find #"(?m)^\s*(?:export\s+)?AOC_SESSION\s*=([^\r\n]*)"
                                       (slurp env-file))]
            (not-empty (str/replace (str/trim value) #"^(['\"])(.*)\1$" "$2")))))))

(defn get-input [year day]
  (let [file (io/file (format "%d/inputs/%02d.txt" year day))]
    (if (.isFile file)
      (slurp file)
      (let [session (or (session-token)
                        (throw (ex-info "Set AOC_SESSION in the environment or the root .env file." {})))
            url (format "https://adventofcode.com/%d/day/%d/input" year day)
            {:keys [status body]} (http/get url {:headers {"Cookie" (str "session=" session)}
                                                :throw false})]
        (when-not (= 200 status)
          (throw (ex-info (format "Input download failed for %d day %d (HTTP %d)." year day status) {})))
        (io/make-parents file)
        (let [temporary (java.io.File/createTempFile "aoc-input-" ".tmp" (.getParentFile file))]
          (try
            (spit temporary body)
            (Files/move (.toPath temporary) (.toPath file)
                        (into-array java.nio.file.CopyOption [StandardCopyOption/ATOMIC_MOVE
                                                              StandardCopyOption/REPLACE_EXISTING]))
            (finally
              (.delete temporary))))
        body))))
