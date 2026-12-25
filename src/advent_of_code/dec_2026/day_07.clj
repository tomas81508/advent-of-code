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

(def parsed-instructions (map parse-instruction input))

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
                       (mapv + (:translation instruction) (get atlas (:from-location instruction))))
          (assoc atlas (:from-location instruction)
                       (mapv - (get atlas (:translated-location instruction)) (:translation instruction))))

        (= (:type instruction) :between)
        (let [{location1 :location1 location2 :location2 location :between-location} instruction]
          (cond (and (get atlas location1) (get atlas location2))
                (assoc atlas location (->> (mapv + (get atlas location1) (get atlas location2))
                                           (mapv (fn [x] (quot x 2)))))

                (and (get atlas location) (get atlas location2))
                (assoc atlas location1 (mapv - (mapv (fn [x] (* 2 x)) (get atlas location))
                                             (get atlas location2)))

                (and (get atlas location) (get atlas location1))
                (assoc atlas location2 (mapv - (mapv (fn [x] (* 2 x)) (get atlas location))
                                             (get atlas location1)))))))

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

(def x-instructions (->> parsed-instructions
                         (find-x-variables)
                         (:x-instructions)))

(defn create-state
  ([instructions atlas]
   (loop [instructions instructions
          atlas atlas]
     (let [{atlas                  :atlas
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
  ([instructions]
   (create-state instructions {})))

(defn recreate-state
  [state]
  (create-state (:instructions state) (:atlas state)))

(comment
  (def state1 (create-state x-instructions))
  (count (:instructions state1))
  ; 488
  )

(defn count-variables-frequencies
  [instructions]
  (->> instructions
       (mapcat (fn [instruction]
                 (->> (select-keys instruction [:location :between-location :location1 :location2 :translated-location :from-location])
                      (vals)
                      (remove nil?))))
       (frequencies)))

(defn remove-lone-variables
  [state]
  (loop [instructions (:instructions state)]
    (let [variables-frequencies (count-variables-frequencies instructions)
          variables-to-remove (set (keep (fn [[variable freq]]
                                           (when (and (= freq 1)
                                                      (not= variable "X")
                                                      (not (contains? (:atlas state) variable)))
                                             (println "Will remove " variable)
                                             variable))
                                         variables-frequencies))]
      (let [new-instructions (remove (fn [instruction]
                                       (some variables-to-remove (vals instruction)))
                                     instructions)]
        (if (= instructions new-instructions)
          (assoc state :instructions instructions)
          (recur new-instructions))))))

(comment
  (def state2 (remove-lone-variables state1))
  (count (:instructions state2))
  ; 444
  )

(defn combine-translations
  {:test (fn []
           (is= (combine-translations {:type :translation, :translated-location "X", :from-location "Y", :translation [1 1]}
                                      {:type :translation, :translated-location "X", :from-location "Z", :translation [-2 0]}
                                      "X")
                {:type :translation, :translated-location "Z", :from-location "Y", :translation [3 1]})
           (is= (combine-translations {:type :translation, :translated-location "Y", :from-location "X", :translation [1 1]}
                                      {:type :translation, :translated-location "X", :from-location "Z", :translation [-2 0]}
                                      "X")
                {:type :translation, :translated-location "Z", :from-location "Y", :translation [1 -1]})
           (is= (combine-translations {:type :translation, :translated-location "X", :from-location "Y", :translation [1 1]}
                                      {:type :translation, :translated-location "Z", :from-location "X", :translation [-2 0]}
                                      "X")
                {:type :translation, :translated-location "Z", :from-location "Y", :translation [-1 1]})
           (is= (combine-translations {:type :translation, :translated-location "Y", :from-location "X", :translation [1 1]}
                                      {:type :translation, :translated-location "Z", :from-location "X", :translation [-2 0]}
                                      "X")
                {:type :translation, :translated-location "Z", :from-location "Y", :translation [-3 -1]}))}
  [instruction1 instruction2 variable-to-remove]
  (cond
    (= variable-to-remove (:translated-location instruction1) (:translated-location instruction2))
    {:type                :translation
     :from-location       (:from-location instruction1)
     :translated-location (:from-location instruction2)
     :translation         (mapv - (:translation instruction1) (:translation instruction2))}
    (= variable-to-remove (:from-location instruction1) (:translated-location instruction2))
    {:type                :translation
     :from-location       (:translated-location instruction1)
     :translated-location (:from-location instruction2)
     :translation         (mapv - (mapv * [-1 -1] (:translation instruction1)) (:translation instruction2))}
    (= variable-to-remove (:translated-location instruction1) (:from-location instruction2))
    {:type                :translation
     :from-location       (:from-location instruction1)
     :translated-location (:translated-location instruction2)
     :translation         (mapv - (:translation instruction1) (mapv * [-1 -1] (:translation instruction2)))}
    (= variable-to-remove (:from-location instruction1) (:from-location instruction2))
    {:type                :translation
     :from-location       (:translated-location instruction1)
     :translated-location (:translated-location instruction2)
     :translation         (mapv - (mapv * [-1 -1] (:translation instruction1)) (mapv * [-1 -1] (:translation instruction2)))}))

(defn variable-in-instruction?
  [instruction variable]
  (some #{variable} (vals instruction)))

(defn simplify-translations
  [state]
  (loop [instructions (:instructions state)]
    (let [translation-instructions (filter (fn [{type :type}] (= type :translation)) instructions)
          variables-frequencies (count-variables-frequencies instructions)
          [instruction1 instruction2 variable-to-remove] (some (fn [[variable freq]]
                                                                 (when (and (= freq 2) (not= variable "X"))
                                                                   (let [[instruction1 instruction2] (filter (fn [instruction]
                                                                                                               (variable-in-instruction? instruction variable))
                                                                                                             translation-instructions)]
                                                                     (when (and instruction1 instruction2)
                                                                       [instruction1 instruction2 variable]))))
                                                               variables-frequencies)]
      (if-not variable-to-remove
        (assoc state :instructions instructions)
        (let [combined-instruction (combine-translations instruction1 instruction2 variable-to-remove)]
          (println "Combined translations " instruction1 instruction2 variable-to-remove)
          (recur (reduce (fn [a instruction]
                           (if (or (= instruction1 instruction)
                                   (= instruction2 instruction))
                             a
                             (conj a instruction)))
                         [combined-instruction]
                         instructions)))))))
(comment
  (def state3 (simplify-translations state2))
  (count (:instructions state3))
  ; 372
  )

(defn replace-variable-in-instruction
  [instruction from to]
  (if-not (variable-in-instruction? instruction from)
    instruction
    (update-vals instruction (fn [v] (if (= v from) to v)))))

(defn replace-variable-in-instructions
  [state from to]
  (let [instructions (reduce (fn [a i] (conj a (replace-variable-in-instruction i from to)))
                             []
                             (:instructions state))]
    (assoc state :instructions instructions)))

(defn remove-zero-translations
  [state]
  (reduce (fn [state zero-instruction]
            (println "Removing zero transaction" zero-instruction)
            (let [from (:from-location zero-instruction)
                  to (:translated-location zero-instruction)]
              (reduce (fn [state instruction]
                        (if (= instruction zero-instruction)
                          state
                          (let [[from to] (if (= from "X") [to from] [from to])]
                            (update state :instructions conj (replace-variable-in-instruction instruction from to)))))
                      (assoc state :instructions [])
                      (:instructions state))))
          state
          (filter (fn [{translation :translation}] (= translation [0 0]))
                  (:instructions state))))

(comment
  (def state4 (remove-zero-translations state3))

  (count (:instructions state4))
  ; 344
  )

(defn simplify-betweens
  [state]
  (let [atlas (:atlas state)]
    (loop [instructions (:instructions state)]
      (let [between-instructions (filter (fn [{type :type}] (= type :between)) instructions)
            [instruction1 instruction2 [from to]] (some (fn [between-instruction1]
                                                          (some (fn [between-instruction2]
                                                                  (when (not= between-instruction1 between-instruction2)
                                                                    (cond
                                                                      (= #{(:location1 between-instruction1)
                                                                           (:location2 between-instruction1)}
                                                                         #{(:location1 between-instruction2)
                                                                           (:location2 between-instruction2)})
                                                                      [between-instruction1 between-instruction2 (if (contains? atlas (:between-location between-instruction1))
                                                                                                                   [(:between-location between-instruction2) (:between-location between-instruction1)]
                                                                                                                   [(:between-location between-instruction1) (:between-location between-instruction2)])]
                                                                      (and (= (:between-location between-instruction1)
                                                                              (:between-location between-instruction2))
                                                                           (= (:location1 between-instruction1)
                                                                              (:location1 between-instruction2)))
                                                                      [between-instruction1 between-instruction2 (if (contains? atlas (:location2 between-instruction1))
                                                                                                                   [(:location2 between-instruction2) (:location2 between-instruction1)]
                                                                                                                   [(:location2 between-instruction1) (:location2 between-instruction2)])]
                                                                      (and (= (:between-location between-instruction1)
                                                                              (:between-location between-instruction2))
                                                                           (= (:location2 between-instruction1)
                                                                              (:location2 between-instruction2)))
                                                                      [between-instruction1 between-instruction2 (if (contains? atlas (:location1 between-instruction1))
                                                                                                                   [(:location1 between-instruction2) (:location1 between-instruction1)]
                                                                                                                   [(:location1 between-instruction1) (:location1 between-instruction2)])]
                                                                      (and (= (:between-location between-instruction1)
                                                                              (:between-location between-instruction2))
                                                                           (= (:location2 between-instruction1)
                                                                              (:location1 between-instruction2)))
                                                                      [between-instruction1 between-instruction2 (if (contains? atlas (:location1 between-instruction1))
                                                                                                                   [(:location2 between-instruction2) (:location1 between-instruction1)]
                                                                                                                   [(:location1 between-instruction1) (:location2 between-instruction2)])]
                                                                      (and (= (:between-location between-instruction1)
                                                                              (:between-location between-instruction2))
                                                                           (= (:location1 between-instruction1)
                                                                              (:location2 between-instruction2)))
                                                                      [between-instruction1 between-instruction2 (if (contains? atlas (:location2 between-instruction1))
                                                                                                                   [(:location1 between-instruction2) (:location2 between-instruction1)]
                                                                                                                   [(:location2 between-instruction1) (:location1 between-instruction2)])])))
                                                                between-instructions))
                                                        between-instructions)]
        (if-not instruction1
          (assoc state :instructions instructions)
          (let [[from to] (if (= from "X") [to from] [from to])]
            (println "Simplifying between: " from to)
            (recur (reduce (fn [a instruction]
                             (if (= instruction instruction1)
                               a
                               (conj a (replace-variable-in-instruction instruction from to))))
                           []
                           instructions))))))))

(comment
  (def state5 (simplify-betweens state4))

  (count (:instructions state5))
  ; 284

  (def state6 (recreate-state state5))

  (count (:instructions state6))
  ; 267

  (def state7 (remove-lone-variables state6))

  (count (:instructions state7))
  ; 207
  )

(defn find-translation
  {:test (fn []
           (let [state {:atlas        {"A" [5 5]}
                        :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                       {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                       {:type :translation, :translated-location "D1", :from-location "C1", :translation [4 4]}
                                       {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}]}]
             (is= (find-translation state "D1" "C1") [-4 -4])
             (is= (find-translation state "C1" "D1") [4 4])
             (is-not (find-translation state "A" "G"))))}
  [state from to]
  (->> (:instructions state)
       (filter (fn [{type :type}] (= type :translation)))
       (some (fn [{tl :translated-location fl :from-location t :translation}]
               (cond (and (= fl from) (= tl to)) t
                     (and (= fl to) (= tl from)) (map * [-1 -1] t))))))

(defn solve-parallel-instructions
  {:test (fn []
           (is= (solve-parallel-instructions {:atlas        {"A" [5 5]}
                                              :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                                             {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                                             {:type :translation, :translated-location "D1", :from-location "C1", :translation [4 4]}
                                                             {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}]}
                                             )
                {:atlas        {"A" [5 5]
                                "B" [9 9]}
                 :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                {:type :translation, :translated-location "D1", :from-location "C1", :translation [4 4]}
                                {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}]})
           (is= (solve-parallel-instructions {:atlas        {"A" [5 5]}
                                              :instructions [{:type :between, :between-location "A", :location1 "C2", :location2 "C1"}
                                                             {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                                             {:type :translation, :translated-location "D1", :from-location "C1", :translation [4 4]}
                                                             {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}]}
                                             )
                {:atlas        {"A" [5 5]
                                "B" [9 9]}
                 :instructions [{:type :between, :between-location "A", :location1 "C2", :location2 "C1"}
                                {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                {:type :translation, :translated-location "D1", :from-location "C1", :translation [4 4]}
                                {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}]})
           (is= (solve-parallel-instructions {:atlas        {"A" [5 5]}
                                              :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                                             {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                                             {:type :translation, :translated-location "D1", :from-location "C1", :translation [2 4]}
                                                             {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}]}
                                             )
                {:atlas        {"A" [5 5]
                                "B" [8 9]}
                 :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                {:type :translation, :translated-location "D1", :from-location "C1", :translation [2 4]}
                                {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}]})
           (is= (solve-parallel-instructions {:atlas        {"A" [5 5]}
                                              :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                                             {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                                             {:type :translation, :translated-location "D2", :from-location "C1", :translation [2 4]}
                                                             {:type :translation, :translated-location "D1", :from-location "C2", :translation [4 4]}]}
                                             )
                {:atlas        {"A" [5 5]
                                "B" [8 9]}
                 :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                {:type :translation, :translated-location "D2", :from-location "C1", :translation [2 4]}
                                {:type :translation, :translated-location "D1", :from-location "C2", :translation [4 4]}]}))}
  [state]
  (let [known-between-instructions (->> (:instructions state)
                                        (filter (fn [i] (and (= (:type i) :between)
                                                             (contains? (:atlas state) (:between-location i))))))]
    (reduce (fn [state known-between-instruction]
              (let [l1 (:location1 known-between-instruction)
                    l2 (:location2 known-between-instruction)
                    [parallel-between-instruction t] (->> (:instructions state)
                                                          (some (fn [i]
                                                                  (when (and (= (:type i) :between)
                                                                             (not (contains? (:atlas state) (:between-location i))))
                                                                    (let [pl1 (:location1 i)
                                                                          pl2 (:location2 i)
                                                                          t1 (find-translation state l1 pl1)
                                                                          t2 (find-translation state l2 pl2)
                                                                          to1 (find-translation state l1 pl2)
                                                                          to2 (find-translation state l2 pl1)]
                                                                      (cond (and t1 t2)
                                                                            [i (mapv (fn [c1 c2] (quot (+ c1 c2) 2)) t1 t2)]

                                                                            (and to1 to2)
                                                                            [i (mapv (fn [c1 c2] (quot (+ c1 c2) 2)) to1 to2)]))))))]
                (if-not t
                  state
                  (do (println "Found variable" (:between-location parallel-between-instruction) "with translation" t)
                      (assoc-in state [:atlas (:between-location parallel-between-instruction)]
                                (mapv + (get-in state [:atlas (:between-location known-between-instruction)]) t))))))
            state
            known-between-instructions)))

(comment
  (def state8 (solve-parallel-instructions state7))
  (count (:instructions state8))
  ; 207

  (def state9 (recreate-state state8))
  (count (:instructions state9))
  ; 183
  (get-in state [:atlas "X"])
  ; [12949 12233]
  ; Solved already here, but I had a bug...
  )

(defn simplify-parallel-instructions
  {:test (fn []
           (is= (simplify-parallel-instructions {:atlas        {}
                                                 :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                                                {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                                                {:type :translation, :translated-location "D1", :from-location "C1", :translation [4 4]}
                                                                {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}]}
                                                )
                {:atlas        {}
                 :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                {:type :translation, :translated-location "D1", :from-location "C1", :translation [4 4]}
                                {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}
                                {:type :translation, :translated-location "B" :from-location "A" :translation [4 4]}]})
           (is= (simplify-parallel-instructions {:atlas        {}
                                                 :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                                                {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                                                {:type :translation, :translated-location "D1", :from-location "C1", :translation [4 4]}
                                                                {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}]}
                                                )
                {:atlas        {}
                 :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                {:type :translation, :translated-location "D1", :from-location "C1", :translation [4 4]}
                                {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}
                                {:type :translation, :translated-location "B" :from-location "A" :translation [4 4]}]})
           (let [state {:atlas        {}
                        :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                       {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                       {:type :translation, :translated-location "D1", :from-location "C1", :translation [4 4]}
                                       {:type :translation, :translated-location "D2", :from-location "C2", :translation [-4 -4]}]}]
             (is= (last (:instructions (simplify-parallel-instructions state)))
                  {:type :translation, :translated-location "B", :from-location "A", :translation [0 0]}))
           (let [state {:atlas        {}
                        :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                       {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                       {:type :translation, :translated-location "D1", :from-location "C1", :translation [2 4]}
                                       {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 2]}]}]
             (is= (last (:instructions (simplify-parallel-instructions state)))
                  {:type :translation, :translated-location "B", :from-location "A", :translation [3 3]}))
           (let [state {:atlas        {}
                        :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                       {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                       {:type :translation, :translated-location "D1", :from-location "C1", :translation [2 4]}
                                       {:type :translation, :translated-location "D2", :from-location "C2", :translation [4 4]}]}]
             (is= (last (:instructions (simplify-parallel-instructions state)))
                  {:type :translation, :translated-location "B", :from-location "A", :translation [3 4]}))
           (let [state {:atlas        {}
                        :instructions [{:type :between, :between-location "A", :location1 "C1", :location2 "C2"}
                                       {:type :between, :between-location "B", :location1 "D1", :location2 "D2"}
                                       {:type :translation, :translated-location "D2", :from-location "C1", :translation [2 4]}
                                       {:type :translation, :translated-location "D1", :from-location "C2", :translation [4 4]}]}]
             (is= (last (:instructions (simplify-parallel-instructions state)))
                  {:type :translation, :translated-location "B", :from-location "A", :translation [3 4]})))}
  [state]
  (let [between-instructions (->> (:instructions state)
                                  (filter (fn [i] (= (:type i) :between))))]
    (reduce (fn [state between-instruction]
              (let [l1 (:location1 between-instruction)
                    l2 (:location2 between-instruction)
                    [parallel-between-instruction t] (->> (:instructions state)
                                                          (some (fn [i]
                                                                  (when (and (= (:type i) :between)
                                                                             (not (contains? (:atlas state) (:between-location i)))
                                                                             (= (sort [(:between-location between-instruction)
                                                                                       (:between-location i)])
                                                                                [(:between-location between-instruction)
                                                                                 (:between-location i)]))
                                                                    (let [pl1 (:location1 i)
                                                                          pl2 (:location2 i)
                                                                          t1 (find-translation state l1 pl1)
                                                                          t2 (find-translation state l2 pl2)
                                                                          to1 (find-translation state l1 pl2)
                                                                          to2 (find-translation state l2 pl1)]
                                                                      (cond (and t1 t2)
                                                                            [i (mapv (fn [c1 c2] (quot (+ c1 c2) 2)) t1 t2)]

                                                                            (and to1 to2)
                                                                            [i (mapv (fn [c1 c2] (quot (+ c1 c2) 2)) to1 to2)]))))))]
                (if-not parallel-between-instruction
                  state
                  (let [maybe-instruction {:type                :translation,
                                           :translated-location (:between-location parallel-between-instruction)
                                           :from-location       (:between-location between-instruction)
                                           :translation         t}]
                    (if (->> (:instructions state)
                             (some (fn [i] (= i maybe-instruction))))
                      state
                      (do (println "Found translation" (:between-location parallel-between-instruction))
                          (update state :instructions conj maybe-instruction)))))))
            state
            between-instructions)))

(defn iterate
  [state]
  (let [post-state (->> state
                        (recreate-state)
                        (simplify-translations)
                        (remove-zero-translations)
                        (simplify-betweens)
                        (solve-parallel-instructions)
                        (remove-lone-variables)
                        (simplify-parallel-instructions))]
    (if (= post-state state)
      state
      (recur post-state))))

(comment
  (def state (iterate (create-state x-instructions)))
  (count (:instructions state))
  ; 144
  (get-in state [:atlas "X"])
  ; [12949 12233]
  )

(comment
  (def state10 (iterate state9))
  (count (:instructions state10))
  ; 144
  )




