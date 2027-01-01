(ns cartridj.harness-test
  "cartridj.harness, on a small game of its own, and what cartridj.runtime does that
  only needs that much of a console."
  (:require [cljs.test :refer [deftest is testing]]
            [cartridj.chr :as chr]
            [cartridj.harness :as harness]
            [cartridj.objects :as objects]
            [cartridj.runtime :as rt]
            [zeropage.gen :as gen]))

(def ^:private things (objects/pool :thing 6 [:coin :bat] {:x :u8 :x-hi :u8 :y :u8}))

(defn- pieces "`n` sprites, all of this tile." [n tile] (vec (repeat n [tile 0 0])))

(def ^:private other-colors (vec (range 1 49)))

(def ^:private game
  {:name "small.nes"
   :variables [[:hero {:x :u16.8 :y :u8.8 :hp :u8}] [:ball {:x :u8.8 :y :u8.8}] [:speed :s8.8] [:crowd :u8] (:variable things)]
   :tiles [chr/blank]
   :palettes (vec (repeat 32 0x0F))
   :tables {:places (objects/placements things [[:bat 300 40] [:coin 16 96]]) :other-colors other-colors}
   :initial :title
   :states [[:title {:update [(rt/when-pressed :start (rt/transition :playing))]}]
            [:playing {:enter [(objects/clear things) (objects/spawn-all things :places)
                               (rt/draw-screen (rt/load-colors :other-colors))]
                       :update [(rt/metasprite [:imm 10] [:imm 20] (pieces 4 1))
                                ;; then `crowd` lots of 10, each if there's room, and 3 more
                                [:ldy :crowd]
                                (gen/when-flag :not-zero
                                  (gen/do-while :not-zero
                                    (rt/when-room 10 (rt/metasprite [:imm 10] [:imm 20] (pieces 10 2)))
                                    [:dey]))
                                (rt/when-room 3 (rt/metasprite [:imm 10] [:imm 20] (pieces 3 3)))
                                (rt/when-pressed :select (rt/transition :colors))]}]
            [:colors {:enter [(gen/move :crowd [:imm 16])
                              (rt/draw-screen (rt/load-colors :other-colors {:from :crowd :count 16}))]}]]})

(defn- playing []
  (-> (harness/boot! (harness/console (rt/program game)))
      (harness/frames! 2) (harness/press! :start)))

(deftest where-things-are
  (let [m (playing)]
    (is (= :playing (harness/state m)))
    (testing "positions, on a screen and on a level"
      (harness/place! m :ball 200 30)
      (harness/place! m :hero 1000 60)
      (is (= [[200 30] [1000 60]] [(harness/where m :ball) (harness/where m :hero)]))
      (is (= [0 0xE8 3] (harness/bytes-at m :hero/x 3)) "the fraction, then the pixels")
      (harness/set-whole! m :hero/x 7)
      (is (= 7 (harness/whole-at m :hero/x))))
    (testing "numbers of two bytes"
      (harness/poke-at! m :speed 0x80 0xFF)
      (is (= [0xFF80 -128] [(harness/word-at m :speed) (harness/signed-word-at m :speed)])))
    (testing "a pool of objects"
      (is (= [{:slot 0 :type :bat :x 300 :y 40} {:slot 1 :type :coin :x 16 :y 96}] (harness/objects m :thing [:coin :bat])))
      (harness/remove-objects! m :thing [:coin :bat] #(= :bat (:type %)))
      (is (= [:coin] (map :type (harness/objects m :thing [:coin :bat])))))
    (testing "names it doesn't have"
      (is (thrown-with-msg? js/Error #"nothing called :nope" (harness/peek-at m :nope)))
      (is (thrown-with-msg? js/Error #"no variable :nope" (harness/objects m :nope [])))
      (is (thrown-with-msg? js/Error #"isn't a fixed-point variable" (harness/whole-at m :hero/hp)))
      (is (thrown-with-msg? js/Error #"isn't a pool" (harness/objects m :hero []))))))

(deftest only-as-many-sprites-as-there-are
  (let [m (playing)
        drawn (fn [crowd]
                (harness/poke-at! m :crowd crowd)
                (harness/frame! m)
                (frequencies (map second (harness/sprites m))))]
    (is (= {1 4 3 3} (drawn 0)))
    (is (= {1 4 2 50 3 3} (drawn 5)))
    (testing "a sixth ten would make 64, and the next would be drawn over the first"
      (is (= {1 4 2 50 3 3} (drawn 6) (drawn 200))))
    (is (= [20 1 0 10] (first (harness/sprites m))))
    (is (thrown-with-msg? js/Error #"never room for 64" (rt/when-room 64)))))

(deftest other-palettes
  (let [m (playing)
        colors #(vec (for [i (range 32)] (aget ^js (:vram m) (+ 0x3F00 i))))]
    (is (= (range 1 33) (colors)))
    (harness/press! m :select)
    (is (= (concat (range 17 33) (range 17 33)) (colors)) "the background's alone, from the 17th on")))
