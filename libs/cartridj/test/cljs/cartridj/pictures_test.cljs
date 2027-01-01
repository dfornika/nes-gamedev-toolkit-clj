(ns cartridj.pictures-test
  "Pictures from tables, drawn on a small game of their own."
  (:require [cljs.test :refer [deftest is testing]]
            [cartridj.chr :as chr]
            [cartridj.harness :as harness]
            [cartridj.pictures :as pictures]
            [cartridj.runtime :as rt]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def ^:private big
  "Of different sizes, and one that starts left of where it's drawn. Not one of them's the same the other way round."
  [[[1 0 0 2]]
   [[2 0 0 1] [3 8 0 1] [4 16 8 0x41]]
   [[5 -8 -1] [6 32 40 3]]
   (vec (for [i (range 63)] [(+ 100 i) i (* 2 i) 0]))])

(def ^:private small
  (pictures/characters :small
                       {:cat {:size [2 2] :tags {:walk [1 2]}
                              :frames [{:tiles [0 1 2 3] :flips [0 0 0 0]} {:tiles [4 4 5 5] :flips [0 0x40 0 0x40]} {:tiles [6 1 2 3] :flips [0 0 0 0]}]}
                        :dog {:size [2 2] :tags {} :frames [{:tiles [7 8 9 0] :flips [0 0 0x80 0]}]}
                        :horse {:size [4 4] :tags {} :frames []}}
                       [:cat :dog] 10))

(def ^:private draws
  {:plain (pictures/draw :big {:x :at/x :y :at/y :count :at/count})
   :wide (pictures/draw :big {:x (gen/pair :at/x :at/x-hi) :y :at/y :count :at/count})
   :either (pictures/draw :big {:x (gen/pair :at/x [:imm 0]) :y :at/y :count :at/count :flip :at/flip :width 40 :flicker? true})
   :small (pictures/draw-16x16 :small {:x :at/x :y :at/y :picture :at/number :palette [:imm 2] :flip :at/flip :left :at/left :right :at/right})})

(defn- drawn
  "The sprites there are when this kind of `draws` has drawn `number` in each of three frames, with :at as in `at`."
  [kind number at]
  (let [m (harness/boot!
           (harness/console
            (rt/program {:name "pictures.nes" :tiles [chr/blank] :palettes (vec (repeat 32 0x0F))
                         :variables [[:at {:x :u8 :x-hi :u8 :y :u8 :number :u8 :flip :u8 :count :u8 :left :u8 :right :u8}]]
                         :tables (merge (pictures/tables :big big) (:tables small))
                         :initial :on
                         :states [[:on {:update [[:ldy :at/number] (call (sub/sub :draw-it "Draw it." (draws kind)))]}]]})))]
    (harness/poke-at! m :at/number number)
    (doseq [[k v] at] (harness/poke-at! m (keyword "at" (name k)) v))
    (vec (for [_ (range 3)] (do (harness/frame! m) (harness/sprites m))))))

(defn- expected "As metasprite would: [[y tile attributes x] ...]." [number x y]
  (for [[tile dx dy attributes] (big number)] [(+ y dy) tile (or attributes 0) (+ x dx)]))

(deftest any-size
  (doseq [[kind n] [[:plain 0] [:plain 1] [:plain 2] [:plain 3] [:wide 0] [:wide 1] [:wide 3]]]
    (is (= (repeat 3 (expected n 60 70)) (drawn kind n {:x 60 :y 70})) (str kind " " n))))

(deftest at-the-sides
  (testing "what's off the right is left out"
    (is (= [[50 2 1 240] [50 3 1 248]] (first (drawn :wide 1 {:x 240 :y 50}))))
    (is (= 2 (count (first (drawn :either 1 {:x 240 :y 50}))))))
  (testing "and off the left, when x is less than 0"
    (is (= [[50 3 1 4] [58 4 0x41 12]] (first (drawn :wide 1 {:x 252 :x-hi 0xFF :y 50}))))))

(deftest the-other-way-round
  (let [there (fn [n flip] (drawn :either n {:x 60 :y 70 :flip flip}))]
    (testing "every other frame it's from the last sprite to the first"
      (doseq [n [0 1 3]]
        (let [[a b c] (there n 0), all (expected n 60 70)]
          (is (= #{all (reverse all)} (set [a b])))
          (is (= a c)))))
    (testing "a picture 40 across, flipped"
      (is (= (set (for [[y tile attributes x] (expected 1 60 70)] [y tile (bit-xor attributes 0x40) (- (+ 60 60 32) x)]))
             (set (first (there 1 0x40))))))))

(deftest sixteen-square
  (is (= [0 1 2 3] [(pictures/number small :cat) (pictures/number small :cat :walk 0) (pictures/number small :cat :walk 1) (pictures/number small :dog)]))
  (let [at (fn [n flip] (first (drawn :small n {:x 60 :y 70 :flip flip})))]
    (is (= [[70 14 2 60] [70 14 0x42 68] [78 15 2 60] [78 15 0x42 68]] (at 1 0)))
    (is (= [[70 17 0x42 68] [70 18 0x42 60] [78 19 0xC2 68] [78 10 0x42 60]] (at 3 0x40))
        "the sides change places, and a tile that was upside down still is")))

(deftest mistakes
  (is (thrown-with-msg? js/Error #"Picture 1 of :big has 64 sprites" (pictures/tables :big [[[1 0 0]] (repeat 64 [1 0 0])])))
  (is (thrown-with-msg? js/Error #"Picture 0 of :big has 0 sprites" (pictures/tables :big [[]])))
  (is (thrown-with-msg? js/Error #"needs its :width" (pictures/draw :big {:x :a :y :b :count :c :flip :d})))
  (is (thrown-with-msg? js/Error #"no picture 2 tagged :walk" (pictures/number small :cat :walk 2)))
  (is (thrown-with-msg? js/Error #"no pictures of :horse" (pictures/number small :horse)))
  (is (thrown-with-msg? js/Error #":horse's aren't" (pictures/characters :s {:horse {:frames [{:tiles [1 2] :flips [0 0]}]}} [:horse] 0)))
  (is (thrown-with-msg? js/Error #"no character :cow" (pictures/characters :s {} [:cow] 0))))
