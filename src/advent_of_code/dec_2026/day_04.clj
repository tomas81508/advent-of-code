(ns advent-of-code.dec-2026.day-04
  (:require [advent-of-code.test :refer [is=]]
            [clojure.string :as string]))

; With Håkan Tyboni, Daniel Kihlgren, Pontus Pettersson and Therese Magnusson

(def input (->> (slurp "src/advent_of_code/dec_2026/day_04_input.txt")
                (string/split-lines)))

(defn conjoin
  {:test (fn []
           (is= (conjoin \? \? \b \g \? \v \? \?)
                #{\b \g \v}))}
  [& args]
  (-> (set (concat args))
      (disj \?)))

(defn find-pattern
  {:test (fn []
           (is= (find-pattern "??b?????")
                [\b])
           (is= (find-pattern "o??v???y")
                [\o nil \y \v nil])
           (is= (find-pattern "??bg?v??")
                [nil \v \b \g]))}
  [barcode]
  (loop [l 1]
    (let [extended-barcode (apply str barcode (repeat (dec l) \?))
          pattern-result (->> (seq extended-barcode)
                              (partition l)
                              (apply map conjoin))]
      (if (every? (fn [v] (<= (count v) 1)) pattern-result)
        (map first pattern-result)
        (recur (inc l))))))

(defn puzzle-a
  []
  (->> input
       (map (comp count find-pattern))
       (reduce +)))

(defn puzzle-b
  []
  (->> input
       (apply str)
       (find-pattern)
       (count)))

(comment
  (time (puzzle-b))
  )