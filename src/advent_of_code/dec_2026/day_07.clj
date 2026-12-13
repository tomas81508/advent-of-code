(ns advent-of-code.dec-2026.day-07
  (:require [advent-of-code.test :refer [is= is is-not]]))

;; With Daniel Gullberg (https://github.com/gulllberg/advent-of-code-clojure)

(def input (->> (slurp "src/advent_of_code/dec_2026/day_07_input.txt")
                (clojure.string/split-lines)))
(def test-input ["A is at 10606,13707"
                 "B is +17,-161 from A"
                 "C is -91,+60 from D"
                 "E is at 10379,13888"
                 "G is +0,-0 from H"
                 "SHOVEL is between F and C"
                 "F is at 9960,13817"
                 "D is between E and B"])

(def is-at #"(\w+) is at (-?\d+),(-?\d+)")
(def is-from #"(\w+) is ([-+]\d+),([-+]\d+) from (\w+)")
(def between #"(\w+) is between (\w+) and (\w+)")

(defn parse-instruction
  [instruction]
  (cond (re-find is-at instruction)
        (let [[_ location x-string y-string] (re-find is-at instruction)]
          {:type        :at
           :location    location
           :coordinates [(read-string x-string) (read-string y-string)]})

        (re-find is-from instruction)
        (let [[_ location x-string y-string from-location] (re-find is-from instruction)]
          {:type                :translation
           :translated-location location
           :from-location       from-location
           :translation         [(read-string x-string) (read-string y-string)]})

        (re-find between instruction)
        (let [[_ between-location location1 location2] (re-find between instruction)]
          {:type             :between
           :between-location between-location
           :location1        location1
           :location2        location2})))

(def parsed-instructions (->> input
                              (map parse-instruction)))

(defn manageable?
  [atlas instruction]
  (case (:type instruction)
    :at true

    :translation
    (or (get atlas (:translated-location instruction))
        (get atlas (:from-location instruction)))

    :between
    (->> [(get atlas (:between-location instruction))
          (get atlas (:location1 instruction))
          (get atlas (:location2 instruction))]
         (remove nil?)
         (count)
         (< 1))))

(defn add-to-atlas
  [atlas instruction]
  (cond (= (:type instruction) :at)
        (assoc atlas (:location instruction) (:coordinates instruction))

        (= (:type instruction) :translation)
        (if (get atlas (:from-location instruction))
          (assoc atlas (:translated-location instruction)
                       (map + (:translation instruction) (get atlas (:from-location instruction))))
          (assoc atlas (:from-location instruction)
                       (map - (get atlas (:translated-location instruction))
                            (:translation instruction))))

        (= (:type instruction) :between)
        (let [{location1 :location1 location2 :location2 location :between-location} instruction]
          (cond (and (get atlas location1) (get atlas location2))
                (assoc atlas location (->> (map + (get atlas location1) (get atlas location2))
                                           (map (fn [x] (quot x 2)))))

                (and (get atlas location) (get atlas location2))
                (assoc atlas location1 (map - (map (fn [x] (* 2 x)) (get atlas location))
                                            (get atlas location2)))

                (and (get atlas location) (get atlas location1))
                (assoc atlas location2 (map - (map (fn [x] (* 2 x)) (get atlas location))
                                            (get atlas location1)))))))

; A --- C --- B     A = C + (C - B) = 2 C - B

(defn create-map
  [instructions]
  (loop [instructions instructions
         atlas {}]
    (let [{atlas                    :atlas
           unhandled-instructions :unhandled-instructions}
          (->> instructions
               (reduce (fn [a instruction]
                         (if (manageable? (:atlas a) instruction)
                           (update a :atlas add-to-atlas instruction)
                           (update a :unhandled-instructions conj instruction)))
                       {:atlas                  atlas
                        :unhandled-instructions []}))]
      (cond (empty? instructions)
            {:atlas atlas :instructions []}

            (= unhandled-instructions instructions)
            {:atlas atlas :instructions unhandled-instructions}

            :else
            (recur unhandled-instructions atlas)))))

(defn find-x-variables
  [instructions]
  (loop [instructions instructions
         x-instructions []
         variables #{"X"}]
    (let [a (->> instructions
                 (reduce (fn [a instruction]
                           (case (:type instruction)
                             :at
                             (if (contains? variables (:location instruction))
                               (update a :x-instructions conj instruction)
                               (update a :unhandled-instructions conj instruction))
                             :translation
                             (if (empty? (clojure.set/intersection #{(:from-location instruction)
                                                                      (:translated-location instruction)}
                                                                    variables))
                               (update a :unhandled-instructions conj instruction)
                               (-> a
                                   (update :x-instructions conj instruction)
                                   (update :variables conj (:from-location instruction) (:translated-location instruction))))
                             :between
                             (if (empty? (clojure.set/intersection #{(:between-location instruction)
                                                                     (:location1 instruction)
                                                                     (:location2 instruction)}
                                                                   variables))
                               (update a :unhandled-instructions conj instruction)
                               (-> a
                                   (update :x-instructions conj instruction)
                                   (update :variables conj (:between-location instruction) (:location1 instruction) (:location2 instruction))))))
                         {:x-instructions         x-instructions
                          :variables              variables
                          :unhandled-instructions []}))]
      (if (= x-instructions (:x-instructions a))
        a
        (recur (:unhandled-instructions a)
               (:x-instructions a)
               (:variables a))))))

(comment
  (create-map (map parse-instruction test-input))
  (def m (create-map parsed-instructions))
  (def atlas (:atlas m))
  (def instructions (:instructions m))

  (count instructions)

  (def findings (find-x-variables parsed-instructions))
  (count (:unhandled-instructions findings))
  (count (:x-instructions findings))
  (count (:variables findings))

  (def real-problem-instructions (:x-instructions (find-x-variables parsed-instructions)))
  (def real-m (create-map real-problem-instructions))
  (count (:instructions real-m))
  

  )















