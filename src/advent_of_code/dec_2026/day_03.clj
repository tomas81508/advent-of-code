(ns advent-of-code.dec-2026.day-03
  (:require [advent-of-code.test :refer [is=]]
            [clojure.edn :as edn]
            [clojure.string :as string]))

; With Håkan Tyboni and Pontus Pettersson

(def input (->> (slurp "src/advent_of_code/dec_2026/day_03_input.txt")
                (string/split-lines)
                (map vec)
                (vec)))

(defn find-squares
  {:test (fn []
           (is= (find-squares [[\# \. \# \. \#]
                               [\. \. \. \. \.]
                               [\# \. \# \. \#]
                               [\. \. \. \. \.]
                               [\# \. \# \. \#]])
                5))}
  [input]
  (let [size (count input)]
    (->> (for [x (range size)
               y (range size)
               :when (= (get-in input [x y]) \#)
               s (range 1 (- size x))
               :when (and (= (get-in input [(+ x s) y]) \#)
                          (= (get-in input [x (+ y s)]) \#)
                          (= (get-in input [(+ x s) (+ y s)]) \#))]
           [x y s])
         (count))))


(comment
  ; part a
  (find-squares input)
  )

(defn find-rotated-squares
  {:test (fn []
           (is= (find-rotated-squares [[\. \# \. \. \.]
                                       [\. \. \. \. \#]
                                       [\. \. \. \. \.]
                                       [\# \. \. \. \.]
                                       [\. \. \. \# \.]])
                1))}
  [input]
  (let [size (count input)]
    (->> (for [x (range size)
               y (range size)
               :when (= (get-in input [x y]) \#)
               dx (range 1 (- size x))
               dy (range (- size y))
               :when (and (= (get-in input [(+ x dx) (+ y dy)]) \#)
                          (= (get-in input [(- x dy) (+ y dx)]) \#)
                          (= (get-in input [(+ (- x dy) dx) (+ y dx dy)]) \#))]
           [x y dx dy])
         (count))))

(comment
  ; part b
  (find-rotated-squares input)
  )