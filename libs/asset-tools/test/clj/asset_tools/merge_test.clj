(ns asset-tools.merge-test
  (:require [clojure.test :refer [deftest is testing]]
            [asset-tools.merge :as merge]))

(defn- tile
  "All `digit`, but for the first `n` pixels, which are `other`."
  ([digit] (tile digit 0 digit))
  ([digit n other] (vec (concat (repeat n other) (repeat (- 64 n) digit)))))

;; in palette 0 every two colors are as different as can be; in palette 1, 1 and 2 are nearly the same
(defn- differs [p a b] (cond (= a b) 0.0 (= [p #{a b}] [1 #{1 2}]) 0.0001 :else 1.0))

(deftest how-far
  (let [tiles [(tile 1) (tile 1 4 2) (tile 3)]          ; the second is 4 pixels in 64 off: the root of 1/16
        uses [{0 5} {0 1} {0 1}]]
    (is (= {:becomes [0 1 2] :tiles 3 :furthest 0.0} (merge/fewer tiles uses differs {:limit 0.24})))
    (is (= {:becomes [0 0 2] :tiles 2 :furthest 0.25} (merge/fewer tiles uses differs {:limit 0.26}))
        "the one used once gives way to the one used five times")))

(deftest it-depends-on-the-palette
  (let [tiles [(tile 1) (tile 2)]]
    (is (= 1 (:tiles (merge/fewer tiles [{1 1} {1 1}] differs {:limit 0.05}))))
    (is (= 2 (:tiles (merge/fewer tiles [{1 1 0 1} {1 1 0 1}] differs {:limit 0.05}))) "each is used in palette 0 too")))

(deftest how-many
  (let [tiles (mapv #(tile 1 % 2) (range 0 40 4)) uses (repeat 10 {0 1})]
    (is (= 4 (:tiles (merge/fewer tiles uses differs {:max-tiles 4}))))
    (is (= 10 (:tiles (merge/fewer tiles uses differs {:max-tiles 20}))))
    (is (= 4 (:tiles (merge/fewer tiles uses differs {:max-tiles 2 :limit 0.26}))) "the limit comes first: each can stand in for its neighbors only")
    (testing "changes don't add up: every tile is within the limit of what it was"
      (let [{:keys [becomes]} (merge/fewer tiles uses differs {:limit 0.26})]
        (is (every? true? (map-indexed (fn [i b] (<= (abs (- i b)) 1)) becomes)))))
    (is (every? (fn [b] (= b (get (:becomes (merge/fewer tiles uses differs {:max-tiles 4})) b)))
                (:becomes (merge/fewer tiles uses differs {:max-tiles 4})))
        "a tile that others became is still there")))

(deftest empty-stays-empty
  (is (= [0 0] (:becomes (merge/fewer [(tile 0) (tile 0 1 1)] [{0 1} {0 99}] differs {:max-tiles 1})))))
