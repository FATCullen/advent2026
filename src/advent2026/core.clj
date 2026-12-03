(ns advent2026.core)
(require '[clojure.java.io :as io])
(require '[clojure.string :as str])

; +---------+
; | Parsers |
; +---------+

; Parse data from file into list
(defn parse-int [file-path]
  (with-open [rdr (io/reader file-path)]
    (doall (map #(Integer/parseInt %) (line-seq rdr)))))

; Parse data from filei nto list as binary
(defn parse-binary [file-path]
  (with-open [rdr (io/reader file-path)]
    (mapv #(BigInteger. (str/trim %) 2) (line-seq rdr))))

; +-------+
; | Day 1 |
; +-------+

; Take three most or least common elements in list and multiply
(defn day1 [sort] 
  (reduce * (map key (take 3 
    (sort-by val sort 
      (frequencies 
        (parse-int "resources/day1.txt")))))))

; +-------+
; | Day 2 |
; +-------+

;  Count steps along repeating coloured path
(defn day2p1
  ([steps]
    (+ 1 (day2p1 steps 1)))
  ([steps, current] 
    (if (seq steps)
      (+ (+ (mod (- (first steps) current 1) 6) 1) (day2p1 (rest steps) (first steps))) 0)))

; Part 2
; ------

; Priority of sorting for longest walk
(def priority {\r 0, \o 5, \y 4, \g 3, \b 2, \v 1})

; Sort string based on priority
(defn day2p2 [file-path] 
  (apply str (sort-by #(get priority % 99) (slurp file-path))))

; +-------+
; | Day 3 |
; +-------+

; Makes a 'check' string, which is just two 1's seperated by "spacing" 0's (i.e. 1001)
(defn make-check [spacing]
  (if (zero? spacing) 
    (biginteger "1") 
    (.add BigInteger/ONE (.shiftLeft (biginteger "1") spacing))))

; Recursively shift check string along row and count how many times it matches
(defn check-spacing [row check]
  (if (<= check row) 
    (+ (if (= (.and row check) check) 1 0) (check-spacing row (.shiftLeft check 1))) 
    0))

; Recursively runs the spacing check on the result of bitwise and-ing the target row with each subsequent row
(defn check-row [grid, target-row, spacing]
  (if (< (+ target-row spacing) (count grid)) 
    (+ 
      (check-spacing 
        (.and (get grid target-row) (get grid (+ target-row spacing))) 
        (make-check spacing)) 
      (check-row grid target-row (inc spacing)))
    0))

; Recursively runs the row check on every row
(defn day3p1 [grid current] 
  (if (< current (count grid)) 
    (+ 
      (check-row grid current 1) 
      (day3p1 grid (inc current))) 
    0))

; Part 2
; ------

; Helper to reduce binary grid into map of sets representing coordinates of 1's
(defn coordinate-map [grid]
  (reduce-kv
    (fn [index y row]
      (loop [x 0
             index index]
        (if (< x (.bitLength ^BigInteger row))
          (recur
            (inc x)
            (if (.testBit ^BigInteger row x)
              (update index y conj x)
              index))
          index)))
    (zipmap (range (count grid)) (repeat #{}))
    grid))

; Given two points checks if the other diagonals needed to for a square are on the grid, and are valid points
(defn check-diagonals [coords x1 y1 x2 y2] 
  (let [dx (- x2 x1) dy (- y2 y1)] 
    (let [x3 (/ (- (+ x1 x2) dy) 2) y3 (/ (+ y1 y2 dx) 2)
          x4 (/ (+ x1 x2 dy) 2) y4 (/ (- (+ y1 y2) dx) 2)]
      (if (and (integer? x3) (integer? y3) (integer? x4) (integer? y4)) 
        (if (and (contains? (get coords y3) x3) (contains? (get coords y4) x4)) 1 0)
        0))))

; For a given point checks it against all subsequent points to see if they have a valid square
(defn check-all-rotations [coords x1 y1]
  (loop [x2 (inc x1) y2 y1 acc 0]
    (if (< x2 (count coords)) 
      (if (< y2 (count coords)) 
        (recur (inc x2) y2 (+ acc (if (contains? (get coords y2) x2) (check-diagonals coords x1 y1 x2 y2) 0)))
        acc)
      (recur 0 (inc y2) acc))))

; Recursivley runs through every point and sums the result of square checks
(defn day3p2 [coords]
  (loop [x 0 y 0 acc 0]
    (if (< x (count coords)) 
      (if (< y (count coords)) 
        (recur (inc x) y (+ acc (if (contains? (get coords y) x) (check-all-rotations coords x y) 0)))
        acc)
      (recur 0 (inc y) acc))))
