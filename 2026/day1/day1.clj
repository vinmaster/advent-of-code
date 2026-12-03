(require '[clojure.string :as str])

(def input-raw (slurp (-> *file* (str/split #"/") butlast (#(str/join "/" %)) (str "/input.txt"))))

#_(def input-raw "
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76")

(def input
  (->> input-raw
       str/trim
       str/split-lines
       (map #(Integer/parseInt %))))

(defn part1 [input]
  (->> input
       frequencies
       (sort-by val >)
       (take 3)
       (map first)
       (apply *)))

(defn part2 [input]
  (->> input
       frequencies
       (sort-by val <)
       (take 3)
       (map first)
       (apply *)))

(prn "part1:" (part1 input))
(prn "part2:" (part2 input))
