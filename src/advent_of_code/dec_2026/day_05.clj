(ns advent-of-code.dec-2026.day-05
  (:require [advent-of-code.test :refer [is=]]
            [clojure.string :as string]
            [clojure.math.combinatorics :as combinatorics]
            [clojure.set :refer [difference]]))

; With Daniel Gullberg (https://github.com/gulllberg)

(defn simplify-input
  [input]
  (->> (string/split input #" ")
       (map (fn [x] (subs x 1 (dec (count x)))))))

(def input (simplify-input "[2] [*6] [0->9] [/2] [5] [1->9] [oct] [bksp] [*7]"))

(def test-input (simplify-input "[9] [*9] [/2] [1->9] [oct] [bksp]"))

(defn press
  {:test (fn []
           (is= (press "0" "3") "3")
           (is= (press "2" "3") "23")
           (is= (press "0" "*11") "0")
           (is= (press "123" "*11") "1353")
           (is= (press "118" "/7") "16")
           (is= (press "16" "/7") "2")
           (is= (press "101" "1->8") "808")
           (is= (press "0" "0->8") "8")
           (is= (press "123" "oct") "173")
           (is= (press "173" "oct") "255")
           (is= (press "26" "bksp") "2")
           (is= (press "2" "bksp") "0")
           )}
  [value button]
  (let [new-value (cond (re-find #"^\d+$" button)
                        (if (= value "0") button (str value button))

                        (re-find #"^\*" button)
                        (str (* (read-string value) (read-string (subs button 1))))

                        (re-find #"^\/" button)
                        (str (quot (read-string value) (read-string (subs button 1))))

                        (re-find #"->" button)
                        (let [[from to] (re-seq #"\d" button)]
                          (string/replace value from to))

                        (= button "oct")
                        (->> (read-string value)
                             (format "%o"))

                        (= button "bksp")
                        (if (= (count value) 1) "0" (subs value 0 (dec (count value)))))]
    (if (> (count new-value) 4) value new-value)))


(defn solve-a
  {:test (fn []
           (is= (solve-a test-input) 4268))}
  [input]
  (let [press-combinations (concat (combinatorics/selections input 1)
                                   (combinatorics/selections input 2)
                                   (combinatorics/selections input 3))]
    (->> press-combinations
         (map (fn [press-combination] (reduce press "0" press-combination)))
         (distinct)
         (map read-string)
         (reduce +))))

(comment
  ; "Elapsed time: 1.874042 msecs"
  ; => 19034
  (time (solve-a input)))

(defn press-all
  {:test (fn []
           (is= (press-all "1" test-input)
                #{"19" "9" "0" "1"}))}
  [value buttons]
  (set (map (fn [button] (press value button)) buttons)))

(defn solve-b
  {:test (fn []
           (is= (solve-b test-input) 35332647))}
  [input]
  (loop [values (list "0")
         visited #{"0"}]
    (let [value (first values)]
      (if (nil? value)
        (->> visited
             (map read-string)
             (reduce +))
        (let [new-values (-> (press-all value input)
                             (difference visited))]
          (recur (apply conj (rest values) new-values)
                 (apply conj visited new-values)))))))

(comment
  ; "Elapsed time: 49.76375 msecs"
  ; => 41401153
  (time (solve-b input))
  )













