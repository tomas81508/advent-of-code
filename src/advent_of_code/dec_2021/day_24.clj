(ns advent-of-code.dec-2021.day-24
  (:require [advent-of-code.test :refer [is= is is-not]]
            [clojure.test :refer [deftest]]
            [clojure.string :as string]
            [clojure.edn :as edn]))

(def instructions (->> (slurp "src/advent_of_code/dec_2021/day_24_input.txt")
                       (string/split-lines)))

(def variables #{"w" "x" "y" "z"})

(defn run-program
  [instructions input]
  (loop [[instruction & instructions] instructions
         input input
         memory {"w" 0 "x" 0 "y" 0 "z" 0}]
    (println memory instruction)
    (if (nil? instruction)
      memory
      (let [instruction (string/split instruction #" ")
            operation (first instruction)
            variable (second instruction)
            value (->> instruction
                       (drop 2)
                       (map (fn [c]
                              (if (contains? variables c)
                                (get memory c)
                                (edn/read-string c))))
                       (first))]
        (cond (= operation "inp")
              (recur instructions
                     (rest input)
                     (assoc memory variable (edn/read-string (str (first input)))))

              (or (and (= operation "mod")
                       (or (neg? (get memory variable))
                           (not (pos? value))))
                  (and (= operation "div")
                       (zero? value)))
              :error

              :else
              (recur instructions
                     input
                     (case operation
                       "add" (update memory variable + value)
                       "mul" (update memory variable * value)
                       "div" (update memory variable quot value)
                       "mod" (update memory variable mod value)
                       "eql" (assoc memory variable (if (= (get memory variable) value) 1 0)))))))))

(def test-instructions ["inp w" "add z w" "mod z 2" "div w 2" "add y w" "mod y 2" "div w 2" "add x w" "mod x 2" "div w 2" "mod w 2"])

(deftest binary
  (is= (run-program test-instructions "9")
       {"w" 1, "x" 0, "y" 0, "z" 1}))

(comment
  (loop [n 99999999999999]
    (when (zero? (rem n 10000)) (println n))
    (let [n-string (str n)]
      (if (some (comp zero? edn/read-string str) n-string)
        (recur (dec n))
        (let [result (run-program instructions n-string)]
          (if (zero? (get result "z"))
            n
            (recur (dec n)))))))
  ; Do not run this loop!

  (run-program instructions "99999999999999")
  )


