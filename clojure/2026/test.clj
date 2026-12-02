(ns test)

(defn quicksort [xs]
  (if-let [[pivot & remaining] (seq xs)]
    (concat
     (quicksort (filter #(<= % pivot) remaining))
     [pivot]
     (quicksort (filter #(> % pivot) remaining)))
    xs))

(def expenses
  [{:category :food      :cents 1200}
   {:category :transport :cents 350}
   {:category :food      :cents 800}])

(defn total [expenses]
  (reduce #(+ %1 (:cents %2)) 0 expenses))

;; todo learn how apply works
;; also possible (reduce + 0 (map :cents expenses))

(defn for-category [expenses category]
  (filter #(category %) expenses))
