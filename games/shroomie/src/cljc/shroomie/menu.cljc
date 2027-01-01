(ns shroomie.menu
  "The title, where you choose one player or two, and the screen for when you've won."
  (:require [cartridj.hardware :as hw]
            [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [shroomie.forest :as forest]
            [shroomie.mushroom :as mushroom]
            [shroomie.pictures :as pictures]
            [shroomie.boss :as boss]
            [shroomie.roofs :as roofs]
            [shroomie.sounds :refer [sounds]]
            [shroomie.things :as things]
            [shroomie.title :as title]
            [shroomie.words :as words]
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

(defn idle-screen
  "A screen with the mushrooms standing on it, `x` and `x2` across. `draw` is the code that draws
  it, colors and all, and `update` is what else happens there."
  [name draw [x x2] & update]
  {:enter [(call mushroom/put-at-start)
           ;; (on the ground here, however high the roof was that they last started from)
           (gen/move (gen/whole :player/y) [:imm (:y forest/start)])
           (gen/move (gen/whole :partner/y) [:imm (:y forest/start)])
           (gen/move :player/safe [:imm 0])
           (gen/move :partner/safe [:imm 0])
           (rt/draw-screen draw)]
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
    (things/scatter-acorns)
    (gen/move :checkpoint [:imm 0])
    (rt/transition :playing)))

(defn title
  "Start goes to the first map, or to the state `next` if there is one."
  [next]
  (-> (idle-screen :title [title/show (rt/banked-background :title)] [152 130] choose-players (call title/move)
                   (if next (rt/when-pressed :start (rt/transition next)) begin))
      (update :enter conj title/put-raccoon)
      (update :update #(into [boss/show-tiles] %))))

(def all-acorns "How many there are." (count (concat forest/acorns forest/climb-acorns forest/hollow-acorns roofs/acorns)))

(def tables
  {:words-card (words/table [[7 9 "HOME AT LAST? NO:"] [5 12 "HIS BED IS UP THE TREE"]])
   :words-downstairs (words/table [[6 9 "THIS IS THE ATTIC!"] [5 12 "THE BED IS DOWNSTAIRS"]])
   :words-stolen (words/table [[9 9 "BUT THAT NIGHT"] [6 12 "HE TOOK IT AND RAN!"]])
   :words-won (words/table [[9 9 "BED AT LAST!"] [8 12 "ACORNS"] [18 12 (str "OF " all-acorns)] [11 16 "PRESS START"]])})

(defn- clearing "The clearing, with the words in this table." [label]
  [(title/show-game) (rt/banked-background :clearing) (words/write label)])

(defn card
  "The screen `name`, between two maps, for two seconds and a bit. Then the state `next`."
  [name next]
  (-> (idle-screen name (clearing (keyword (str "words-" (clojure.core/name name)))) [120 98]
                   [:dec :player/timer]
                   (gen/when-flag :zero (rt/transition next)))
      (update :enter conj (gen/move :player/timer [:imm 150]))))

(def won
  (update (idle-screen :won (clearing :words-won) [120 98]
                       (rt/sprite-text 120 95 (for [i [0 1]] [[:lda [:+ :found i]]]) 2)
                       (rt/when-pressed :start (rt/transition :title)))
          :enter #(vector (rt/stop-music) %)))
