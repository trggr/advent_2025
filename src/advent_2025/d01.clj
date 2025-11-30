(ns advent-2025.d01
  (:require [advent-2025.lib :as lib]
            [timlib.tql :as tql]))

 (def file "d01")

 (defn parse [file]
   (-> file
       lib/read-lines))

(defn main []
  (println "ok"))

(comment

  (apply str (for [c (range 1 80)] (str " :c" c)))

  (def tmp (lib/read-lines file))
  (tql/toad :select :*
            :from tmp
            :where (fn [row] (not (nil? (get row :c63)))))

  (def ordered-select
    (juxt :c1 :c2 :c3 :c4 :c5 :c6 :c7 :c8 :c9 :c10
          :c11 :c12 :c13 :c14 :c15 :c16 :c17 :c18 :c19 :c20))

  (defn as-line [row]
    (->> row
         ordered-select
         (apply str)))

  (->>
   (tql/query :select :*
              :from tmp
              :where [:rownum <= 10])
   (map as-line))

  )
