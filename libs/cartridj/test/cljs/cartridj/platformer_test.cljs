(ns cartridj.platformer-test
  "Enemies that walk, and being landed on, on a small screen of their own. (The games test the rest of it.)"
  (:require [cljs.test :refer [deftest is testing]]
            [cartridj.chr :as chr]
            [cartridj.harness :as harness]
            [cartridj.objects :as objects]
            [cartridj.platformer :as platformer]
            [cartridj.runtime :as rt]
            [cartridj.screen :as screen]
            [zeropage.gen :as gen]))

(def ^:private things (objects/pool :thing 2 [:walker] {:x :u8 :x-hi :u8 :y :u8 :dir :u8}))

(def ^:private place
  "A ledge from 48 to 112, with a wall on it at 96, and below it a floor the whole way across."
  (screen/screen {:metatiles {:sky {:tiles [0 0 0 0] :palette 0} :block {:tiles [0 0 0 0] :palette 0 :kind :solid}
                              :plank {:tiles [0 0 0 0] :palette 0 :kind :one-way}}
                  :legend {\. :sky \# :block \- :plank}
                  :rows (concat (repeat 5 "................")
                                ["......#........."
                                 "...---#........."]
                                (repeat 6 "................")
                                (repeat 2 "################"))}))

(def ^:private hero {:y :hero/y :vy :hero/vy :on-ground :hero/on-ground})

(defn- game [shape]
  (rt/program
   {:name "walk.nes" :tiles [chr/blank] :palettes (vec (repeat 32 0x0F))
    :variables [(:variable things) [:edge :u16] [:landed :u8]
                [:hero {:y :u8.8 :vy :s8.8 :on-ground :u8}]]
    :screens {:place place}
    :solid (:solid place)
    :initial :on
    :states [[:on {:enter [(rt/draw-screen (rt/background :place)) (gen/move16 :edge [:imm 200])]
                   :update [(objects/each things
                              (platformer/walk (merge {:x (objects/field16 things :x) :y (objects/field things :y)
                                                       :dir (objects/field things :dir)} shape)))
                            (platformer/when-landing-on hero [:imm 100] 5
                              [(gen/move :landed [:imm 1]) (platformer/bounce hero 2.5)]
                              (gen/move :landed [:imm 2]))]}]]}))

(defn- walks
  "Where a walker goes: [the furthest left, and right] it gets, from x, y in 600 frames, each of them a step of one pixel."
  [shape x y dir]
  (let [m (-> (harness/boot! (harness/console (game shape))) (harness/frames! 2))
        _ (doseq [[k v] {:thing/type 1 :thing/x x :thing/y y :thing/dir dir}] (harness/poke-at! m k v))
        xs (vec (for [_ (range 600)] (do (harness/frame! m) (:x (first (harness/objects m :thing [:walker]))))))]
    (is (= #{1} (set (map (fn [a b] (abs (- a b))) xs (rest xs)))) "always moving")
    [(apply min xs) (apply max xs)]))

(deftest to-and-fro
  (testing "between the ledge's end and the wall, whichever way it starts"
    (is (= [48 80] (walks {} 60 80 0) (walks {} 60 80 1))))
  (testing "with its toes further in, it goes a little over the edge"
    (is (= [44 80] (walks {:toes [3 12]} 60 80 0))))
  (testing "up to the ends of the screen"
    (is (= [0 200] (walks {:end :edge} 60 192 0) (walks {:end :edge} 60 192 1))))
  (testing "off the end, if it doesn't mind: nothing but the wall turns it"
    (is (= 80 (second (walks {:floor nil :end :edge} 60 80 0))))
    (is (= 0 (first (walks {:floor nil :end :edge} 60 80 0))))))

(deftest landing
  (let [m (-> (harness/boot! (harness/console (game {}))) (harness/frames! 2))
        meet (fn [y vy on-ground]
               (harness/set-whole! m :hero/y y)
               (harness/poke-at! m :hero/vy 0 (bit-and vy 0xFF))
               (harness/poke-at! m :hero/on-ground on-ground)
               (harness/frame! m)
               [({1 :on 2 :not} (harness/peek-at m :landed)) (/ (harness/signed-word-at m :hero/vy) 256)])]
    (is (= [:on -2.5] (meet 90 1 0) (meet 95 1 0) (meet 90 0 0)) "coming down from above, by 5 at least")
    (is (= [:not 1] (meet 96 1 0) (meet 104 1 0)) "beside it, or under it")
    (is (= [:not -1] (meet 90 -1 0)) "going up")
    (is (= [:not 0] (meet 90 0 1)) "on the ground")))
