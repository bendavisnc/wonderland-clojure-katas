
# clojure -X:test 

clojure --main fox-goose-bag-of-corn.puzzle
# "Elapsed time: 162.504589 msecs"

# clojure --main fox-goose-bag-of-corn.alt-solutions.funzip.puzzle
# "Elapsed time: 355.654333 msecs"

# clojure --main fox-goose-bag-of-corn.alt-solutions.zip.puzzle
# "Elapsed time: 269.617413 msecs"


# clojure -X:test :nses '[fox-goose-bag-of-corn.alt-solutions.zip.puzzle-test]'
# 
# clojure -X:test :nses '[fox-goose-bag-of-corn.alt-solutions.funzip.puzzle-test]'

# clojure -X:test :nses '[fox-goose-bag-of-corn.puzzle-test]'