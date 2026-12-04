(ns advent-of-code.dec-2026.day-02
  (:require [advent-of-code.test :refer [is=]]
            [clojure.edn :as edn]
            [clojure.string :as string]))

; With Håkan Tyboni

(def input (slurp "src/advent_of_code/dec_2026/day_02_input.txt"))

(def waypoints (cycle "roygbv"))

(defn distance
  {:test (fn []
           (is= (distance "roygbv") 11)
           (is= (distance "vbgyor") 30)
           (is= (distance "vvvvvv") 35))}
  [program]
  (loop [[waypoint & waypoints] (drop 1 waypoints)
         [current & rest-program :as program] program
         steps 0]
    (cond (nil? current)
          steps

          (= current waypoint)
          (recur waypoints rest-program (inc steps))

          :else
          (recur waypoints program (inc steps)))))

(defn rearrange
  {:test (fn []
           (is= (rearrange "roygbvroygbvroygbv")
                "rrrvvvbbbgggyyyooo"))}
  [program]
  (let [fs (frequencies program)]
    (apply str (concat (repeat (get fs \r 0) "r")
                       (repeat (get fs \v 0) "v")
                       (repeat (get fs \b 0) "b")
                       (repeat (get fs \g 0) "g")
                       (repeat (get fs \y 0) "y")
                       (repeat (get fs \o 0) "o")))))

(comment
  ; part a
  (distance input)

  ; part b
  (->> input
       (rearrange)
       (distance))
  )