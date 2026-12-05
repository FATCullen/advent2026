(ns advent2026.core)
(require '[clojure.java.io :as io])
(require '[clojure.string :as str])
(require '[clojure.set :as set])

; +---------+
; | Parsers |
; +---------+

; Parse data from file into list (For day 1/2)
(defn parse-int [file-path]
  (with-open [rdr (io/reader file-path)]
    (doall (map #(Integer/parseInt %) (line-seq rdr)))))

; Parse data from file into list as binary (For day 3)
(defn parse-binary [file-path]
  (with-open [rdr (io/reader file-path)]
    (mapv #(BigInteger. (str/trim %) 2) (line-seq rdr))))

; Parse data from file into list of arrays of individual hex digits (For day 4)
(defn parse-list-digits [file-path]
  (with-open [rdr (io/reader file-path)]
    (doall (vec (for [line (line-seq rdr)] (mapv #(Character/digit % 16) line))))))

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


; +-------+
; | Day 4 |
; +-------+

(defn can-fold [code block-size] 
  (let [parts (vec (partition-all block-size code))] 
    (loop [current 0 result (vec (repeat block-size 0))] 
      (if (< current (count parts)) 
        (let [new-result (mapv #(if (even? %) (quot % 2) %) (mapv + (get parts current) result))]
          (if (every? true?
                (map (fn [new old part]
                   (or (= new old) (= new part))) new-result result (get parts current)))
            (recur (inc current) new-result) 
            false))
        true))))

(defn process-code [code] 
  (loop [block-size 1] 
    (if (< block-size (count code))
      (if (can-fold code block-size) 
        block-size
        (recur (inc block-size)))
      block-size)))

(defn day4 [codes] 
  (loop [item 0 acc 0] (
    if (< item (count codes)) 
      (recur (inc item) (+ acc (process-code (get codes item)))) 
      acc)))


; +-------+
; | Day 5 |
; +-------+

(def commands #{:nop :9 :bksp :*9 :div2 :*5 :oct :1->9 :0->2 :3})

(defn microwave-command [expr num]
  (cond
    (= expr :nop)  num
    (= expr :9)    (+ 9 (* 10 num))
    (= expr :bksp) (quot num 10)
    (= expr :*9)   (* 9 num)
    (= expr :div2) (quot num 2)
    (= expr :*5)   (* 5 num)
    (= expr :oct)  (Integer/parseInt (format "%o" num))
    (= expr :1->9) (Integer/parseInt (str/replace (str num) "1" "9"))
    (= expr :0->2) (Integer/parseInt (str/replace (str num) "0" "2"))
    (= expr :3)    (+ 3 (* 10 num))
    :else (println "error")))

(defn day5p1 [] 
  (reduce +
    (into #{} 
      (for [x commands y commands z commands] 
        (->> 0 (microwave-command x) (microwave-command y) (microwave-command z))))))

; Part 2
; ------

(def day5p2-result (atom #{}))

(defn day5p2 []
  (loop [current #{0}]
    (let [results 
      (set/select #(and (< % 10000) (not (contains? @day5p2-result %)))
        (into #{} (for [expr commands num current] 
          (microwave-command expr num))))]
      (if (empty? results) nil
        (do 
          (swap! day5p2-result into results)
          (recur results))))))