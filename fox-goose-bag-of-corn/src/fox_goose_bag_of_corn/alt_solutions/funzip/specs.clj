(ns fox-goose-bag-of-corn.alt-solutions.funzip.specs
  (:require [fox-goose-bag-of-corn.alt-solutions.funzip.puzzle :as puzzle]
            [fox-goose-bag-of-corn.specs :as specs]
            [funzip.zipper :as funzip-zipper]
            [clojure.spec.alpha :as spec]))

(spec/def ::zipper funzip-zipper/zipper?)

(spec/fdef puzzle/leaf?
 :args (spec/cat :z
                 ::zipper)
 :ret  boolean?)

(spec/fdef puzzle/leaves
 :args (spec/cat :z
                 ::zipper)
 :ret  (spec/* ::zipper))

(spec/fdef puzzle/leaf->prev-steps
 :args (spec/cat :z
                 ::zipper)
 :ret  ::specs/steps)

(spec/fdef puzzle/found-result
 :args (spec/cat :z
                 ::zipper)
 :ret  (spec/nilable ::specs/steps))

(spec/fdef puzzle/add-leaves
 :args (spec/cat :z          ::zipper
                 :next-steps ::specs/steps)
 :ret  ::zipper)

(spec/def ::closure-leaf-closure
  (spec/fspec :args (spec/cat)
              :ret  ::zipper))

(spec/def :funzip-closure-leaf/node-val ::closure-leaf-closure)

(spec/fdef puzzle/closure-leaf
 :args (spec/cat :z
                 ::zipper)
 :ret  (spec/keys :req-un [:funzip-closure-leaf/node-val]))

(spec/fdef puzzle/expand-tree-phase1
 :args (spec/cat :z
                 ::zipper)
 :ret  ::zipper)

(spec/fdef puzzle/expand-tree-phase2
 :args (spec/cat :z
                 ::zipper)
 :ret  ::zipper)

(spec/fdef puzzle/build-up-tree
 :args (spec/cat :z
                 ::zipper)
 :ret  ::zipper)