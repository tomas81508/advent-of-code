(ns advent-of-code.dec-2026.day-01
  (:require [advent-of-code.test :refer [is=]]
            [clojure.edn :as edn]
            [clojure.string :as string]))

(def input (->> (slurp "src/advent_of_code/dec_2026/day_01_input.txt")
                (string/split-lines)
                (map edn/read-string)))

(defn puzzle-solver
  [order]
  (->> input
       (frequencies)
       (seq)
       (sort-by second order)
       (take 3)
       (map first)
       (reduce *)))

(comment
  ; part a
  (puzzle-solver >)

  ; part b
  (puzzle-solver <)
  )