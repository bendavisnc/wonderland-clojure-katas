(ns fox-goose-bag-of-corn.alt-solutions.zip.specs
  (:require [fox-goose-bag-of-corn.alt-solutions.zip.puzzle :as puzzle]
            [fox-goose-bag-of-corn.specs :as specs]
            [clojure.spec.alpha :as spec]))


(spec/def ::zipper (fn [z] (:zip/make-node (meta z))))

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

(spec/fdef puzzle/mapzipper
 :args (spec/cat :m
                 map?)
 :ret  ::zipper)

(spec/def ::closure-leaf-closure
  (spec/fspec :args (spec/cat)
              :ret  ::zipper))

(spec/def :zip-closure-leaf/node-val ::closure-leaf-closure)

(spec/fdef puzzle/closure-leaf
 :args (spec/cat :z
                 ::zipper)
 :ret  (spec/keys :req-un [:zip-closure-leaf/node-val]))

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