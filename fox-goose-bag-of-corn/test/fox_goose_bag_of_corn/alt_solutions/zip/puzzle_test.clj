(ns fox-goose-bag-of-corn.alt-solutions.zip.puzzle-test
  (:require [clojure.pprint :as pprint]
            [clojure.set]
            [clojure.test :refer :all]
            [clojure.zip :as zipper]
            [fox-goose-bag-of-corn.alt-solutions.zip.puzzle :as core]
            [fox-goose-bag-of-corn.alt-solutions.zip.specs]
            [fox-goose-bag-of-corn.specs]
            [orchestra.spec.test :as spec-test]))

(spec-test/instrument)

(deftest step-zero-test
  (let [step-zero (first (mapv (partial mapv set) core/start-pos))
        z         (core/mapzipper {:node-val step-zero})]
    (is (= {:node-val [#{:you :fox :goose :corn} #{:boat} #{}]}
           (zipper/root z)))))

(deftest step-one-test
  (let [z  (core/mapzipper {:node-val [#{:you :fox :goose :corn} #{:boat} #{}]})
        z' (core/build-up-tree z)]
    (is (= {:node-val [#{:you :fox :goose :corn} #{:boat} #{}],
            :children [{:node-val [#{:fox :corn} #{:you :boat :goose} #{}]}]}
           (zipper/root z')))))

(deftest step-two-test
  (let [z  (core/mapzipper {:node-val [#{:you :fox :goose :corn} #{:boat} #{}],
                            :children [{:node-val [#{:fox :corn}
                                                   #{:you :boat :goose} #{}]}]})
        z' (core/build-up-tree z)]
    (is (= {:node-val [#{:you :fox :goose :corn} #{:boat} #{}],
            :children [{:node-val [#{:fox :corn} #{:you :boat :goose} #{}],
                        :children [{:node-val [#{:fox :corn} #{:boat}
                                               #{:you :goose}]}
                                   {:node-val [#{:fox :corn} #{:boat :goose}
                                               #{:you}]}]}]}
           (zipper/root z')))))



