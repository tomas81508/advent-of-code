(ns advent-of-code.dec-2026.day-06
  (:require [advent-of-code.test :refer [is= is is-not]]))

;; With Daniel Gullberg (https://github.com/gulllberg/advent-of-code-clojure)

(def input (slurp "src/advent_of_code/dec_2026/day_06_input.txt"))
(def test-input "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3")

(defn parse-input
  [input]
  (->> (clojure.string/split-lines input)
       (reduce (fn [a line]
                 (let [[id & connections] (re-seq #"\d+" line)]
                   (reduce (fn [a connection]
                             (update a connection (fn [previous]
                                                    (if (nil? previous)
                                                      #{id}
                                                      (conj previous id)))))
                           (update a id (fn [previous]
                                          (if (nil? previous)
                                            (set connections)
                                            (reduce conj previous connections))))
                           connections)))
               {})))

(defn remove-connection
  [grid id]
  (reduce (fn [a connection]
            (update a connection disj id))
          (dissoc grid id)
          (get grid id)))

(defn remove-boundary
  [grid]
  (let [ids-to-remove (->> (filter (fn [[_ connections]]
                                     (< (count connections) 4))
                                   grid)
                           (map first))]
    (reduce remove-connection grid ids-to-remove)))

(defn part-1
  {:test (fn []
           (is= (part-1 test-input) "6"))}
  [input]
  (loop [grid (parse-input input)]
    (if (= (count grid) 1)
      (first (keys grid))
      (recur (remove-boundary grid)))))

(defn find-ids-to-add
  [constructed-grid remaining-grid]
  (let [constructed-ids (set (vals constructed-grid))
        directly-connected (reduce-kv (fn [a id connections]
                                        (if (empty? (clojure.set/intersection constructed-ids connections))
                                          a
                                          (assoc a id connections)))
                                      {}
                                      remaining-grid)
        directly-connected-ids (set (keys directly-connected))
        corners-ids (reduce-kv (fn [a id connections]
                                 (if (= 2 (count (clojure.set/intersection directly-connected-ids connections)))
                                   (conj a id)
                                   a))
                               #{}
                               remaining-grid)]
    (clojure.set/union directly-connected-ids corners-ids)))

(def right-of-direction {[1 0]  [0 -1]
                         [0 -1] [-1 0]
                         [-1 0] [0 1]
                         [0 1]  [1 0]})

(defn add-tiles-in-direction
  {:test (fn []
           (is= (add-tiles-in-direction {[0 0] "6"
                                         [0 1] "9"}
                                        (dissoc (parse-input test-input) "6" "9")
                                        #{"1" "2" "3" "4" "5" "7" "8"}
                                        [0 1]
                                        [1 0])
                [{[0 0] "6"
                  [0 1] "9"
                  [1 1] "4"}
                 (dissoc (parse-input test-input) "6" "9" "4")
                 #{"3" "8" "7" "5" "1" "2"}
                 [1 1]])
           (is= (add-tiles-in-direction {[0 0] "6" [0 1] "9" [1 1] "4" [1 0] "1" [1 -1] "3" [0 -1] "8" [-1 -1] "7"}
                                        {"5" #{"7" "6" "2"} "2" #{"9" "5"}}
                                        #{"5" "2"}
                                        [-1 -1]
                                        [0 1])
                [{[0 0] "6" [0 1] "9" [1 1] "4" [1 0] "1" [1 -1] "3" [0 -1] "8" [-1 -1] "7" [-1 0] "5" [-1 1] "2"}
                 {}
                 #{}
                 nil]))}
  [constructed-grid remaining-grid ids-to-add starting-coordinate direction-to-move]
  (loop [constructed-grid constructed-grid
         remaining-grid remaining-grid
         ids-to-add ids-to-add
         previous-coordinate starting-coordinate]
    (if (empty? ids-to-add)
      [constructed-grid
       remaining-grid
       ids-to-add
       nil]
      (let [coordinate (mapv + previous-coordinate direction-to-move)
            coordinate-to-right (mapv + coordinate (right-of-direction direction-to-move))
            previous-id (get constructed-grid previous-coordinate)]
        (if-not (contains? constructed-grid coordinate-to-right)
          ;; Reached corner, add tile and exit
          (let [id-to-add (some (fn [id]
                                  (let [connections (get remaining-grid id)]
                                    (when (contains? connections previous-id)
                                      id)))
                                ids-to-add)]
            [(assoc constructed-grid coordinate id-to-add)
             (dissoc remaining-grid id-to-add)
             (disj ids-to-add id-to-add)
             coordinate])
          (let [right-tile-id (get constructed-grid coordinate-to-right)
                next-id (some (fn [[id connections]]
                                (when (and (contains? connections previous-id)
                                           (contains? connections right-tile-id))
                                  id))
                              remaining-grid)]
            (recur (assoc constructed-grid coordinate next-id)
                   (dissoc remaining-grid next-id)
                   (disj ids-to-add next-id)
                   coordinate)))))))

(defn add-layer
  {:test (fn []
           (is= (add-layer {[0 0] "6"} (dissoc (parse-input test-input) "6") 1)
                [{[0 0] "6", [1 0] "1", [-1 0] "5", [1 1] "4", [-1 -1] "7", [1 -1] "3", [-1 1] "2", [0 -1] "8", [0 1] "9"}
                 {}
                 #{}
                 nil]))}
  [constructed-grid remaining-grid layer-n]
  (let [ids-to-add (find-ids-to-add constructed-grid remaining-grid)
        first-tile-coordinate [0 layer-n]
        previous-layer-coordinate [0 (dec layer-n)]
        previous-layer-id (get constructed-grid previous-layer-coordinate)
        first-tile-id (some (fn [[id connections]]
                              (when (contains? connections previous-layer-id)
                                id))
                            remaining-grid)]
    (reduce (fn [[constructed-grid remaining-grid ids-to-add starting-coordinate] direction]
              (add-tiles-in-direction constructed-grid remaining-grid ids-to-add starting-coordinate direction))
            [(assoc constructed-grid first-tile-coordinate first-tile-id)
             (dissoc remaining-grid first-tile-id)
             (disj ids-to-add first-tile-id)
             first-tile-coordinate]
            [[1 0] [0 -1] [-1 0] [0 1] [1 0]])))

(defn translate-grid
  [grid delta]
  (reduce-kv (fn [a position id]
               (assoc a (mapv + position delta) id))
             {}
             grid))

(defn rotate-grid
  [grid]
  (reduce-kv (fn [a [x y] id]
               (assoc a [(- y) x] id))
             {}
             grid))

(defn flip-grid
  [grid]
  (reduce-kv (fn [a [x y] id]
               (assoc a [(- x) y] id))
             {}
             grid))

(defn configuration-works?
  [light-positions id-1-coordinates id-2-coordinates id-3-coordinates]
  (and (= (get light-positions "1") id-1-coordinates)
       (= (get light-positions "2") id-2-coordinates)
       (= (get light-positions "3") id-3-coordinates)))

(defn get-answer
  [constructed-grid id-1-coordinates id-2-coordinates id-3-coordinates target-light-id]
  (let [light-positions (clojure.set/map-invert constructed-grid)
        small-grid (clojure.set/map-invert (select-keys light-positions ["1" "2" "3" target-light-id]))]
    (->> (for [n-rotations (range 4)
               should-flip [true false]]
           [n-rotations should-flip])
         (some (fn [[n-rotations should-flip]]
                 (let [rotated-grid ((apply comp (repeat n-rotations rotate-grid)) small-grid)
                       flipped-grid (if should-flip (flip-grid rotated-grid) rotated-grid)
                       small-light-positions (clojure.set/map-invert flipped-grid)
                       id-1-current-coordinates (get small-light-positions "1")
                       delta-1 (mapv - id-1-coordinates id-1-current-coordinates)
                       translated-grid (translate-grid flipped-grid delta-1)
                       translated-light-positions (clojure.set/map-invert translated-grid)]
                   (when (configuration-works? translated-light-positions id-1-coordinates id-2-coordinates id-3-coordinates)
                     (get translated-light-positions target-light-id))))))
    ))

(defn part-2
  {:test (fn []
           (is= (part-2 test-input "6" [11 20] [10 22] [12 20] "7") [12 22]))}
  [input starting-light-id id-1-coordinates id-2-coordinates id-3-coordinates target-light-id]
  (let [lights (parse-input input)]
    (loop [constructed-grid {[0 0] starting-light-id}
           remaining-grid (dissoc lights starting-light-id)
           layer-n 1]
      (if (empty? remaining-grid)
        (get-answer constructed-grid id-1-coordinates id-2-coordinates id-3-coordinates target-light-id)
        (let [[constructed-grid remaining-grid] (add-layer constructed-grid remaining-grid layer-n)]
          (recur constructed-grid remaining-grid (inc layer-n)))))))

(comment
  (time (part-1 input))
  ;; "Elapsed time: 8.436583 msecs"
  ;=> "1582"

  (time (part-2 input "1538" [47 30] [29 59] [56 35] "2026"))
  ;; "Elapsed time: 68.698459 msecs"
  ;=> [45 38]
  )
