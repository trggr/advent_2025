(defproject advent-2025 "0.1.0-SNAPSHOT"
  :description "Advent of Code 2025"
  :dependencies [[org.clojure/clojure            "1.12.3"]
                 [org.clojure/math.combinatorics "0.1.6"]
                 [nrepl                          "1.1.1"]
                 [zprint                         "1.2.9"]
                 [timlib                         "0.1.4"]]
  :plugins       [[cider/cider-nrepl             "0.47.1"]]
  :main          advent-2025.core
  :target-path   "target/%s"
  :jvm-opts ["-Dclojure.main.report=stderr"]

  ;; :repl-options {:init-ns advent-2025.d01}
  )

