(ns advent2026.core)
(require '[clojure.java.io :as io])

(defn foo
  "I don't do a whole lot."
  [x]
  (println x "Hello, World!"))

(defn parse-lines [file-path]
  (with-open [rdr (io/reader file-path)]
    (doall (map #(Integer/parseInt %) (line-seq rdr)))))

(defn day1 [sort] 
  (reduce * (map key (take 3 
    (sort-by val sort 
      (frequencies 
        (parse-lines "resources/day1.txt")))))))

(defn day2p1
  ([steps]
    (+ 1 (day2p1 steps 1)))
  ([steps, current] 
    (if (seq steps)
      (+ (+ (mod (- (first steps) current 1) 6) 1) (day2p1 (rest steps) (first steps))) 0)))

(def priority {\r 0, \o 5, \y 4, \g 3, \b 2, \v 1})

(defn day2p2 [file-path] 
  (apply str (sort-by #(get priority % 99) (slurp file-path))))
