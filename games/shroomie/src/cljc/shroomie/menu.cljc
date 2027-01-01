(ns shroomie.menu
  "The title, where you choose one player or two, and the screen for when you've won."
  (:require [cartridj.hardware :as hw]
            [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [shroomie.mushroom :as mushroom]
            [shroomie.pictures :as pictures]
            [shroomie.raccoon :as raccoon]
            [shroomie.sounds :refer [sounds]]
            [shroomie.things :as things]
            [shroomie.title :as title]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(defn- draw-waiting "A subroutine, `label`, that draws them `x` and `x2` across." [label x x2]
  (sub/sub
   label
   "The mushrooms standing there waiting: the second only if there is one."
   [(call mushroom/pick-pose)
    (gen/move :rt/sx [:imm x])
    (call mushroom/draw-shroomie)
    (call mushroom/swap-players)
    [:lda :player/mode]
    (gen/when-flag :not-zero
      (call mushroom/pick-pose)
      (gen/move :rt/sx [:imm x2])
      (call mushroom/draw-shroomie))
    (call mushroom/swap-players)]))

(defn- idle-screen
  "A screen with the mushrooms standing on it, `x` and `x2` across. `colors` is the code that
  switches in its tiles and colors, and `update` is what else happens there."
  [name colors [x x2] & update]
  {:enter [(call mushroom/put-at-start)
           (gen/move :player/safe [:imm 0])
           (gen/move :partner/safe [:imm 0])
           (rt/draw-screen colors (rt/background name))]
   :update [(call (draw-waiting (keyword (str (clojure.core/name name) "-waiting")) x x2))
            update]})

(def ^:private choose-players
  "The title's menu. What's chosen is :partner/mode: :absent for one player, :playing for two.
  Up, Down and Select change it; so does the second player's Start, to two."
  [[:lda :pad/pressed]
   [:and [:imm (bit-or (hw/buttons :up) (hw/buttons :down) (hw/buttons :select))]]
   (gen/when-flag :not-zero
     [:lda :partner/mode] [:eor [:imm 1]] [:sta :partner/mode]
     (sound/play (:join sounds)))
   [:lda :pad2/pressed] [:and [:imm (hw/buttons :start)]]
   (gen/when-flag :not-zero
     (sound/play (:join sounds))
     (gen/move :partner/mode (mushroom/mode :playing)))
   ;; an acorn points at it
   (gen/move :draw/y [:imm 84])
   [:lda :partner/mode]
   (gen/when-flag :not-zero (gen/move :draw/y [:imm 100]))
   (gen/move :draw/picture [:imm (pictures/picture :acorn)])
   (gen/move :draw/palette [:imm 2])
   (gen/move :draw/flip [:imm 0])
   (gen/move :rt/sx [:imm 124])
   (call pictures/draw-picture)])

(def ^:private begin
  (rt/when-pressed :start
    things/scatter-acorns
    (gen/move :checkpoint [:imm 0])
    (rt/transition :playing)))

(def title
  (-> (idle-screen :title title/show [152 130] choose-players (call title/move) begin)
      (update :enter conj title/put-raccoon)
      (update :update #(into [raccoon/show-tiles] %))))

(def card
  "Between the two maps, for two seconds and a bit."
  (-> (idle-screen :card (title/show-game) [120 98]
                   [:dec :player/timer]
                   (gen/when-flag :zero (rt/transition :climbing)))
      (update :enter conj (gen/move :player/timer [:imm 150]))))

(def won
  (update (idle-screen :won (title/show-game) [120 98]
                       (rt/sprite-text 120 95 (for [i [0 1]] [[:lda [:+ :found i]]]) 2)
                       (rt/when-pressed :start (rt/transition :title)))
          :enter #(vector (rt/stop-music) %)))
