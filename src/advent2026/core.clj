(ns advent2026.core)
(require '[clojure.java.io :as io])
(require '[clojure.string :as str])
(require '[clojure.set :as set])
(require '[clojure.math :as math])

; +---------+
; | Parsers |
; +---------+

; Parse data from file into list (For day 1/2)
(defn parse-int [file-path]
  (with-open [rdr (io/reader file-path)]
    (doall (map #(parse-long %) (line-seq rdr)))))

; Parse data from file into vec as binary (For day 3)
(defn parse-binary [file-path]
  (with-open [rdr (io/reader file-path)]
    (mapv #(BigInteger. (str/trim %) 2) (line-seq rdr))))

; Parse data from file into vec of vecs of individual hex digits (For day 4/9/10)
(defn parse-list-digits [file-path]
  (with-open [rdr (io/reader file-path)]
    (doall (vec (for [line (line-seq rdr)] 
      (mapv #(Character/digit % 16) line))))))

; Parse data from file into list of lists split by spaces (For day 6/7/11)
(defn parse-list-lists [file-path parse]
  (with-open [rdr (io/reader file-path)]
    (doall (for [line (line-seq rdr)] 
      (doall (map parse (str/split (str/trim line) #"\s+")))))))

; No parser needed for day 5/8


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

; Recursively runs through every point and sums the result of square checks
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
    (= expr :oct)  (parse-long (format "%o" num))
    (= expr :1->9) (parse-long (str/replace (str num) "1" "9"))
    (= expr :0->2) (parse-long (str/replace (str num) "0" "2"))
    (= expr :3)    (+ 3 (* 10 num))
    :else (println "error")))

(defn day5p1 [] 
  (reduce +
    (into #{} 
      (for [x commands y commands z commands] 
        (->> 0 (microwave-command x) (microwave-command y) (microwave-command z))))))

; Part 2
; ------

(defn day5p2 []
  (reduce +
    (loop [frontier #{0} result #{}]
      (let [next 
        (set/select #(and (< % 10000) (not (contains? result %)))
          (into #{} (for [expr commands num frontier] 
            (microwave-command expr num))))]
        (if (empty? next) result
          (recur next (set/union result next)))))))


; +-------+
; | Day 6 |
; +-------+

(defn form-connections-map [file-path]
  (let [result (atom {})]
    (loop [raw (parse-list-lists file-path parse-long)]
      (if (empty? raw)
        result
        (let [current (first raw)]
          (do 
            (doseq [x (rest current)]
              (swap! result update (first current) (fnil conj #{}) x) 
              (swap! result update x (fnil conj #{}) (first current)))
            (recur (rest raw))))))))

; To find corners (which are (1625 280 395 1276))
(defn find-corners [con-map]
  (for [[key val] con-map :when (= 2 (count val))] key))

(defn find-all-at-distance [con-map start distance]
  (loop [frontier #{start} prev #{} depth distance] 
    (if (= 0 depth) 
      frontier
      (let [next-frontier (set/difference (reduce into #{} (for [x frontier] (get con-map x))) prev)] 
        (recur next-frontier frontier (dec depth))))))

(defn day6p1 [file-path] 
  (let [con-map @(form-connections-map file-path)]
  (apply set/intersection (for [corner (find-corners con-map)]
    (find-all-at-distance con-map corner 40)))))

; Part 2
; ------

(defn find-distance [con-map start target]
  (loop [frontier #{start} prev #{} depth 0] 
    (if (contains? frontier target) 
      depth
      (let [next-frontier (set/difference (reduce into #{} (for [x frontier] (get con-map x))) prev)] 
        (recur next-frontier frontier (inc depth))))))


; +-------+
; | Day 7 |
; +-------+

(defn day7-init [file-path]
  (reduce
    (fn [equations [w x y z]]
      (conj equations
        (cond
          (some? z)
            {:lhs {w 1 z -1} :rhs [(parse-long (name x)) (parse-long (name y))]}
          (some? (parse-long (name x)))
            {:lhs {w 1} :rhs [(parse-long (name x)) (parse-long (name y))]}
          :else
            {:lhs {w 2 x -1 y -1} :rhs [0 0]})))
    #{}
    (parse-list-lists file-path keyword)))

(defn add-rows-scaled [base target scale]
  {:lhs (into {}
          (remove (comp zero? val))
          (merge-with + (:lhs target) (update-vals (:lhs base) #(* % scale))))
   :rhs   (mapv +       (:rhs target) (mapv        #(* % scale) (:rhs base)))})

(defn substitute [row sym pivot]
  (if-let [val (get (:lhs row) sym)]
    (add-rows-scaled pivot row (- 0 val))
    row))

(defn day7 [file-path sym]
  (loop [equations (day7-init file-path) done {}]
    (if (seq equations) 
      (let [row (apply min-key (comp count :lhs) equations) 
            equations (disj equations row)
            [sym val] (first (:lhs row))
            scaled-row (add-rows-scaled row {:lhs {} :rhs [0 0]} (/ 1 val))]
          (recur
            (into #{} (comp (map #(substitute % sym scaled-row)) (remove (comp empty? :lhs))) equations)
            (assoc (update-vals done #(substitute % sym scaled-row)) sym scaled-row)))
      (:rhs (done sym)))))


; +-------+
; | Day 8 |
; +-------+

; Seed:   mrsnwqfb
; Start:  1631
; Length: 16

(defn day8p1 [init start length]
  (loop [string init index 0 size 1] 
    (if (< (count string) (+ start length))
      (let [x (range index (- index size) -1)]
        (recur (apply str string (map #(get string %) x)) (+ index 2) (inc size)))
      (apply str (map #(nth string %) (range (dec start) (+ (dec start) length)))))))

; Part 2
; ------

; Solving x+x^2=2n, rounded up
(defn find-triangular [n]
  (+ 1 (quot (- (math/sqrt (+ 1 (* 8 n))) 1) 2)))

(defn reduce-triangular-offset [n max]
  (loop [index n]
    (if (< index max) 
      index
      (let [tri (find-triangular (- index max))] 
        (recur (+ max tri (- (quot (* tri (inc tri)) 2) index 2)))))))

(defn day8p2 [init start length]
  (apply str
    (map 
      #(get init (reduce-triangular-offset % (count init))) 
      (range (dec start) (+ (dec start) length)))))


; +-------+
; | Day 9 |
; +-------+

(defn score-board [board]
  (loop [x 0 y 0 score 0]
    (if-let [row (get board y)]
      (if-let [tile (get row x)]
        (let [tile (if (= 1 tile) 0 tile)]
          (recur (inc x) y (+ score (* tile (+ 1 y (* 1000 x))))))
        (recur 0 (inc y) score))
      score)))

(def c-below #{2  5  7 })
(def c-above #{2  11 13})
(def c-right #{3  5  11})
(def c-left  #{3  7  13})

; [up,down,left,right]
(def r-block 
 {[true true false false] 2
  [true false true false] 13
  [true false false true] 11
  [false true true false] 7
  [false true false true] 5
  [false false true true] 3})

; returns [up,down,left,right]
(defn grab-adjacent [board x y]
  (replace {nil 1} 
      [(get (get board (dec y)) x)
       (get (get board (inc y)) x)
       (get (get board y) (dec x))
       (get (get board y) (inc x))]))
      
(defn fill-tile [board x y]
  (let [adjacent (grab-adjacent board x y)
        con-map   (mapv contains? [c-below c-above c-right c-left] adjacent)
        block-map (mapv #(or %1 (zero? %2)) con-map adjacent)]
    (or (get r-block con-map) (get r-block block-map))))

(defn day9p1 [init]
  (loop [board init x 0 y 0]
    (if-let [row (get board y)]
      (if-let [tile (get row x)]
        (if (= tile 0)
          (if-let [replacement (fill-tile board x y)]
            (recur (assoc-in board [y x] replacement) (max 0 (dec x)) (max 0 (dec y)))
            (recur board (inc x) y))
          (recur board (inc x) y))
        (recur board 0 (inc y)))
      board)))

; Part 2
; ------

(defn follow-path [board start origin]
  (loop [cur start previous origin]
    (let [[y x] cur
          tile (get-in board cur)]
      (if (zero? tile)
        cur
        (let [con-map (mapv #(contains? % tile) [c-above c-below c-left c-right])
              candidates [[(dec y) x] [(inc y) x] [y (dec x)] [y (inc x)]]
              new-pos (first (remove #{previous} 
                (keep (fn [[connected? candidate]] (when connected? candidate))
                (map vector con-map candidates))))]
          (recur new-pos cur))))))

(defn refine-hamiltonian [init]
  (loop [board init x 0 y 0]
    (if-let [row (get board y)]
      (if-let [tile (get row x)]
        (if (= tile 0)
          (let [adjacent (grab-adjacent board x y)
                con-map (mapv contains? [c-below c-above c-right c-left] adjacent)
                neighbours [[(dec y) x] [(inc y) x] [y (dec x)] [y (inc x)]]
                ending-pos (some identity (map
                  #(when %1 (let [end (follow-path board %2 [y x])]
                    (when (some #{end} neighbours) end)))
                  con-map neighbours))
                ending-index (first (keep-indexed #(when (= %2 ending-pos) %1) neighbours))
                block-map (mapv #(or %1 (zero? %2)) con-map adjacent)
                replacement (when (some? ending-index) 
                  (get r-block (assoc block-map ending-index false)))]
            (if replacement
              (recur (assoc-in board [y x] replacement) (inc x) y)
              (recur board (inc x) y)))
          (recur board (inc x) y))
        (recur board 0 (inc y)))
      board)))

(defn day9p2 [file-path]
  (loop [board (parse-list-digits file-path)]
    (let [new-board (refine-hamiltonian (day9p1 board))]
      (if (= board new-board)
        (score-board new-board)
        (recur new-board)))))


; +--------+
; | Day 10 |
; +--------+

(defn adjacent-to [positions]
 [(mapv #(vector (inc (first %)) (second %)) positions)
  (mapv #(vector (dec (first %)) (second %)) positions)
  (mapv #(vector (first %) (inc (second %))) positions)
  (mapv #(vector (first %) (dec (second %))) positions)])

(defn bfs-grid [grid start target]
  (loop [queue (conj clojure.lang.PersistentQueue/EMPTY [start 0])
         visited #{start}]
    (if (empty? queue)
      -1
      (let [[curr dist] (peek queue)
            new-queue (pop queue)]
        (if (every? true? (mapv #(= target (get-in grid %)) curr))
          dist
          (let [new-cells
                (remove visited
                  (mapv (fn [adj] (mapv #(if (= 1 (get-in grid %2)) %1 %2) curr adj))
                        (adjacent-to curr)))]
            (recur 
              (into new-queue (map #(vector % (inc dist)) new-cells))
              (into visited new-cells))))))))

(defn day10p1 [file-path]
  (let [grid (parse-list-digits file-path) y 1]
    (loop [x 0 sum 0]
      (if-let [tile (get-in grid [y x])]
        (if (= tile 2)
          (recur (inc x) (+ sum (bfs-grid grid [[y x]] 3)))
          (recur (inc x) sum))
        sum))))

; Part 2
; ------

(defn day10p2 [file-path]
  (let [grid (parse-list-digits file-path) y 1]
    (loop [x 0 starts []]
      (if-let [tile (get-in grid [y x])]
        (if (= tile 2)
          (recur (inc x) (conj starts [y x]))
          (recur (inc x) starts))
        (bfs-grid grid starts 3)))))


; +--------+
; | Day 11 |
; +--------+

(defn parse-instruction-token [token]
  (if (re-matches #"-?\d+" token)
    (parse-long token)
    (symbol token)))

(defmacro rearrange-input-p1 
  ([target _eq lhs op rhs _if c-lhs c-op c-rhs]
    `(if (~c-op ~c-lhs ~c-rhs) (~op ~lhs ~rhs) ~target))
  ([target _eq lhs op rhs]
    `(~op ~lhs ~rhs)))

(defn day11p1 [file-path start]
  (loop [program (parse-list-lists file-path parse-instruction-token) acc start] 
    (if (empty? program)
      acc
      (recur 
        (rest program) 
        (eval (list 'let ['acc acc] 
          (macroexpand (cons 'rearrange-input-p1 (first program)))))))))

; Part 2
; ------

(defn combine-ranges [ranges]
  (loop [sorted (sort-by first ranges) result []]
    (if-let [curr (first sorted)]
      (if-let [prev (peek result)]
        (if (<= (first curr) (inc (second prev)))
          (recur (rest sorted)
                 (conj (pop result)
                       [(first prev) (max (second prev) (second curr))]))
          (recur (rest sorted) (conj result curr)))
        (recur (rest sorted) [curr]))
      result)))

(defn apply-invert-inst [range lhs op rhs]
  (sort (if (= lhs 'acc) 
    (map #(- % rhs) range) 
    (map #(- lhs %) range))))

(defn split-range-before [[low high] op threshold]
  (if (= op '<)
    (when (< low threshold) [low (min high (dec threshold))])
    (when (> high threshold) [(max low (inc threshold)) high])))

(defn split-range-after [[low high] op threshold]
  (if (= op '<)
     (when (>= high threshold) [(max low threshold) high])
     (when (<= low threshold) [low (min high threshold)])))

(defn invert-instruction
  ([result _target _eq lhs op rhs _if c-lhs c-op c-rhs]
    (combine-ranges (mapcat 
        #(let [executed (split-range-before (apply-invert-inst % lhs op rhs) c-op c-rhs)
               unchanged (split-range-after % c-op c-rhs)]
          (remove nil? [executed unchanged])) result)))
  ([result _target _eq lhs op rhs]
    (into #{} (map #(apply-invert-inst % lhs op rhs) result))))

(defn day11p2 [file-path start]
  (loop [program (reverse (parse-list-lists file-path parse-instruction-token))
         acc [[start start]]]
    (if (empty? program)
      (reduce + (map #(+ 1 (- (second %) (first %))) acc))
      (recur 
        (rest program)
        (apply invert-instruction acc (first program))))))