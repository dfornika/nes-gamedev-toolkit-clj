(ns shroomie.chase
  "What goes on over the rooftops (shroomie.roofs): the squirrel's off with the bed.

  He stops where the map says, holding it over his head, until the camera's nearly on him. Then he crouches and
  leaps away, out of the picture, to the next place. There's no touching him. At the last he's put the
  bed down, and leaves it behind; and that's where the chase, and the game, ends."
  (:require [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [shroomie.art :as art]
            [shroomie.boss :as boss]
            [shroomie.bricks :as bricks]
            [shroomie.camera :as camera]
            [shroomie.mushroom :as mushroom]
            [shroomie.pictures :as pictures]
            [shroomie.roofs :as roofs]
            [shroomie.sounds :refer [sounds]]
            [shroomie.squirrel :as squirrel]
            [shroomie.things :as things]
            [shroomie.title :as title]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def ^:private near "How far ahead of the middle of the picture he lets them get, in pixels." 88)
(def ^:private crouch-frames 14)
(def ^:private speed "Pixels a frame, when he's off." 3)
(def ^:private leap 4.5)
(def ^:private gravity 0.18)

(def ^:private stops (count roofs/stops))

(def variables
  [[:thief {:stop :u8                      ; which of roofs/stops he's at, or off from
            :crouch :u8                    ; until he leaps
            :off :bool
            :seen :bool                    ; he's in the picture
            :x :u16 :y :u8.8 :vy :s8.8}]])

(def tables
  {:night-colors (-> (vec (mapcat #(cons art/roofs-backdrop (second %)) art/roofs-palettes))
                     (into (subvec (vec pictures/palettes) 16 28))
                     (into (cons art/roofs-backdrop art/squirrel-palette))
                     (assoc 16 art/roofs-backdrop))
   :thief-x (mapv #(bit-and (first %) 0xFF) roofs/stops)
   :thief-x-hi (mapv #(quot (first %) 256) roofs/stops)
   :thief-y (mapv #(- (second %) 32) roofs/stops)          ; (he's 48 high, and a block's 16)
   ;; the first stop that's past each place they start
   :thief-from (mapv (fn [[x _]] (count (filter #(< (first %) x) roofs/stops))) roofs/starts)})

(def ^:private next-stop
  (sub/sub
   :thief-next-stop
   "Be at :thief/stop, if there is one."
   [[:lda [:imm 0]] [:sta :thief/crouch] [:sta :thief/off] [:sta (gen/lo :thief/y)]
    [:ldx :thief/stop] [:cpx [:imm stops]]
    (gen/when-flag :no-carry
      [:lda :thief-x :x] [:sta :thief/x]
      [:lda :thief-x-hi :x] [:sta [:+ :thief/x 1]]
      [:lda :thief-y :x] [:sta (gen/whole :thief/y)])]))

(defn set-out
  "For when they're about to begin: none of its acorns found, and start at the first roof."
  []
  [(things/scatter-roofs-acorns)
   (gen/move :tall/top [:imm 0])
   (gen/move :checkpoint [:imm roofs/here])])

(def enter
  [(gen/move :boss/state (boss/state :gone))
   (boss/no-nuts)
   (gen/move :boss/pose [:imm (squirrel/pose :stand)])
   (call mushroom/put-at-start)
   (call things/bring-foes-back)
   [:lda :checkpoint] [:sec] [:sbc [:imm roofs/here]] [:tax]
   [:lda :thief-from :x] [:sta :thief/stop]
   (call next-stop)
   (gen/move16 :focus/x mushroom/player-x)
   (call camera/look)
   (rt/draw-screen (title/show-game)
                   (rt/show-tiles :roofs :mmc3)
                   (title/load-colors :night-colors)
                   (bricks/start :roofs roofs/level))
   (rt/play-song :roofs)])

(def act
  (sub/sub
   :thief-act
   "A frame of the squirrel. And if they've got as far as another place to start from, that's where they start."
   [(for [[i [x _]] (map-indexed vector roofs/starts) :when (pos? i)]
      [(gen/compare16 :focus/x [:imm x])
       (gen/when-flag :carry
         [:lda :checkpoint] [:cmp [:imm (+ roofs/here i)]]
         (gen/when-flag :no-carry (gen/move :checkpoint [:imm (+ roofs/here i)])))])
    [:lda :thief/stop] [:cmp [:imm stops]]
    (gen/when-flag :carry [:rts])
    [:lda :thief/off]
    (gen/when-flag :not-zero
      (gen/add16 :thief/x [:imm speed])
      (gen/add16 :thief/vy [:imm (gen/fixed gravity)])
      (gen/add16 :thief/y :thief/vy)
      ;; gone, once he's out of the picture
      [:sec] [:lda :thief/x] [:sbc :camera/x] [:lda [:+ :thief/x 1]] [:sbc [:+ :camera/x 1]]
      (gen/when-flag :not-zero
        [:inc :thief/stop]
        (call next-stop))
      [:rts])
    [:lda :thief/crouch]
    (gen/when-flag :not-zero
      [:dec :thief/crouch]
      (gen/when-flag :zero
        (gen/move :thief/off [:imm 1])
        (gen/move16 :thief/vy [:imm (gen/fixed (- leap))])
        (sound/play (:jump sounds)))
      [:rts])
    (gen/move16 :rt/pointer :focus/x)
    (gen/add16 :rt/pointer [:imm near])
    (gen/compare16 :rt/pointer :thief/x)
    (gen/when-flag :carry (gen/move :thief/crouch [:imm crouch-frames]))]))

(def reach-bed
  (sub/sub
   :reach-bed
   "The mushroom in :player has the bed back, if the squirrel's left it and he's there."
   [[:lda :thief/stop] [:cmp [:imm stops]]
    (gen/when-flag :no-carry [:rts])
    [:lda :player/on-ground]
    (gen/when-flag :not-zero
      (gen/when-close [mushroom/player-x (gen/whole :player/y)] [[:imm (+ 8 (first roofs/bed))] [:imm (second roofs/bed)]] 10
        (sound/play (:join sounds))
        (rt/transition :won)))]))

(def ^:private draw-half
  (sub/sub
   :draw-half-bed
   "Half the bed, :draw/picture, at :rt/sx, if all of it's on the screen. (Drawing moves :draw/y up a line.)"
   [[:lda :rt/sx] [:cmp [:imm 241]]
    (gen/when-flag :no-carry
      [:lda :draw/y] [:pha]
      (call pictures/draw-picture)
      [:pla] [:sta :draw/y])]))

(def draw
  (sub/sub
   :draw-thief
   "Draw him, if he's in the picture."
   [(gen/move :thief/seen [:imm 0])
    [:lda :thief/stop] [:cmp [:imm stops]]
    (gen/when-flag :carry [:rts])
    [:sec] [:lda :thief/x] [:sbc :camera/x] [:sta (gen/whole :boss/x)]
    [:lda [:+ :thief/x 1]] [:sbc [:+ :camera/x 1]]
    (gen/when-flag :not-zero [:rts])
    [:inc :thief/seen]
    (gen/move :boss/y (gen/whole :thief/y))
    ;; he looks back at them till he's off
    (gen/move :boss/flip [:imm 0x40])
    (gen/move :boss/pose [:imm (squirrel/pose :stand)])
    [:lda :thief/crouch]
    (gen/when-flag :not-zero (gen/move :boss/pose [:imm (squirrel/pose :crouch)]))
    [:lda :thief/off]
    (gen/when-flag :not-zero
      (gen/move :boss/pose [:imm (squirrel/pose :leap)])
      (gen/move :boss/flip [:imm 0]))
    (call boss/draw)]))

(def draw-bed
  (sub/sub
   :draw-bed
   "Draw the bed: over his head, or at the last, where he's put it. It's for after everything else, since with two caps
  in the air as well there aren't sprites enough for it all."
   [(gen/move :draw/palette [:imm 1])
    (gen/move :draw/flip [:imm 0])
    [:lda :thief/stop] [:cmp [:imm (dec stops)]]
    (gen/when-flag :carry
      (gen/move :draw/y [:imm (second roofs/bed)])
      (for [i [0 1]]
        (rt/on-screen [:imm (+ (* 16 i) (first roofs/bed))]
          (gen/move :draw/picture [:imm (pictures/picture :bed :bed i)])
          (call draw-half)))
      [:rts])
    [:lda :thief/seen]
    (gen/when-flag :zero [:rts])
    [:lda :boss/y] [:sec] [:sbc [:imm 9]] [:sta :draw/y]
    [:lda :thief/crouch]
    (gen/when-flag :not-zero (gen/add :draw/y [:imm 10]))
    (for [[i dx] [[0 8] [1 24]]]
      [[:lda (gen/whole :boss/x)] [:clc] [:adc [:imm dx]]
       (gen/when-flag :no-carry
         [:sta :rt/sx]
         (gen/move :draw/picture [:imm (pictures/picture :bed :bed i)])
         (call draw-half))])]))
