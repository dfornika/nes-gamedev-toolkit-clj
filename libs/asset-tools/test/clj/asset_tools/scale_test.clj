(ns asset-tools.scale-test
  (:require [clojure.test :refer [deftest is testing]]
            [asset-tools.scale :as scale]))

(def k [0 0 0 255]) (def w [255 255 255 255]) (def r [200 0 0 255]) (def clear [0 0 0 0])
(defn- image [& rows] {:width (count (first rows)) :height (count rows) :pixels (mapv vec rows)})

(deftest sizes
  (let [i (image [k w k w] [w k w k])]
    (is (= i (scale/scaled i 1 :common)))
    (is (= [2 1] ((juxt :width :height) (scale/scaled i 1/2 :common))))
    (is (= [3 2] ((juxt :width :height) (scale/scaled i 0.75 :average))))
    (is (= [1 1] ((juxt :width :height) (scale/scaled i 0.01 :common))) "never nothing")
    (is (= (image [k k w w k k w w] [k k w w k k w w] [w w k k w w k k] [w w k k w w k k]) (scale/scaled i 2 :common)))))

(deftest the-common-color
  (is (= [[r w]] (:pixels (scale/scaled (image [r r w w] [r k w k]) 0.5 :common))))
  (is (= [[k]] (:pixels (scale/scaled (image [w k] [w k]) 0.5 :common))) "of equals, the darkest: outlines last")
  (is (= [[clear r]] (:pixels (scale/scaled (image [clear clear clear r] [clear k r r]) 0.5 :common)))))

(deftest the-average-color
  (let [[[[red green blue a]]] (:pixels (scale/scaled (image [k w] [w k]) 0.5 :average))]
    (is (= red green blue))
    (is (< 180 red 192) "half the light of white, which isn't 128")
    (is (= 255 a)))
  (is (= [[[200 0 0 128]]] (:pixels (scale/scaled (image [r clear] [clear r]) 0.5 :average))) "see-through adds no color"))

(deftest mistakes
  (is (thrown-with-msg? Exception #"more than 0" (scale/scaled (image [k]) 0 :common)))
  (is (thrown-with-msg? Exception #":average and :common" (scale/scaled (image [k w]) 0.5 :smooth))))
