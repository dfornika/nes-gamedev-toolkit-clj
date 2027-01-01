(ns shroomie.hollow
  "The third map: down inside the great tree, to bed.

  Each room is a screen, with a trapdoor in its floor that's shut until they've got the key. Then it's
  down through it, the picture goes after them, and the next room's trapdoor is somewhere else. Thorns
  hurt. But whoever's hurt is back at the top of the room in a third of a second, and if that's everyone, the
  room's as it was: the key's back, and any acorn from it, since they only count once they're out.

  The last is the bedroom, which has no trapdoor, but a squirrel (shroomie.squirrel). Its acorns are
  his until he's beaten, and so's the bed.

  It's one of cartridj.tall's levels, and `climb` has what moves the window."
  (:require [cartridj.mmc3 :as mmc3]
            [cartridj.objects :as objects]
            [cartridj.runtime :as rt]
            [cartridj.screen :as screen]
            [cartridj.sound :as sound]
            [cartridj.tall :as tall]
            [shroomie.boss :as boss]
            [shroomie.cap :as cap]
            [shroomie.chase :as chase]
            [shroomie.climb :as climb]
            [shroomie.forest :as forest]
            [shroomie.mushroom :as mushroom]
            [shroomie.sounds :refer [sounds]]
            [shroomie.squirrel :as squirrel]
            [shroomie.things :as things]
            [shroomie.title :as title]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def variables
  [[:hollow {:room :u8
             :door :u8                     ; 0 shut, 1 they've just got the key, 2 open
             :falling :u8                  ; frames until the picture's caught up with them
             :found :u16}]])                  ; the acorns they came into this room with

(def ^:private hurt-frames "From the thorns to another try." 20)
(def ^:private speed "How fast the picture moves to the next room." 5)
(def ^:private fall-frames (quot 240 speed))
(def ^:private through "How far down he's through the floor." 212)
(def ^:private top "How far down a room they start." 16)

(def ^:private last-room (dec (count forest/rooms)))

(def ^:private foe? #{:beetle :bee})

(defn- places "What's in each room, of the types `wanted?`, one after another, each ending with a 0." [wanted?]
  (for [{:keys [things]} forest/rooms]
    (conj (vec (mapcat (fn [[t c r]] [(objects/type-id things/pool t) (* 16 c) r]) (filter (comp wanted? first) things))) 0)))

(defn- starts "Where each of those begins." [places]
  (vec (butlast (reductions + 0 (map count places)))))

(def tables
  {:hollow-places (vec (apply concat (places (complement foe?))))
   :hollow-places-from (starts (places (complement foe?)))
   :hollow-foes (vec (apply concat (places foe?)))
   :hollow-foes-from (starts (places foe?))
   :hollow-x (mapv #(+ 8 (* 16 (:in %))) forest/rooms)
   :hollow-door (mapv #(or (:door %) 0) forest/rooms)
   :hollow-top (mapv #(* 15 %) (range (count forest/rooms)))
   :hollow-dark (vec (concat (take last-room (cycle [0x0F 0x0C 0x04 0x0A 0x03])) [0x01]))})

;; ---------------------------------------------------------------------------
;; The room

(def ^:private bring-foes-back
  (sub/sub
   :bring-room-foes-back
   "The room's enemies are where they start, and there are no others."
   [(objects/each things/pool
      (objects/by-type things/pool {:beetle (objects/remove-it things/pool) :bee (objects/remove-it things/pool)}))
    (climb/spawn-from :hollow-foes [[:ldx :hollow/room] [:ldy :hollow-foes-from :x]])]))

(def ^:private bring-things
  (sub/sub
   :bring-room-things
   "What's in the room, beside enemies."
   [(climb/spawn-from :hollow-places [[:ldx :hollow/room] [:ldy :hollow-places-from :x]])]))

(def ^:private fill-room
  (sub/sub
   :fill-room
   "Put what belongs in the room there, and nothing else. What's found by now is theirs to keep."
   [(objects/clear things/pool)
    [:lda :hollow/room] [:cmp [:imm last-room]]
    (gen/if-flag :equal
      squirrel/begin
      [(gen/move :boss/state (boss/state :gone))
       (call bring-things)])
    (call bring-foes-back)
    (gen/move :hollow/found :found)
    (gen/move [:+ :hollow/found 1] [:+ :found 1])]))

(def ^:private draw-door
  (sub/sub
   :draw-door
   "Draw the room's floor again, with the trapdoor as :hollow/door says, and have that be what they walk on."
   (let [fill (fn [kind]
                [[:ldx :hollow/room] [:lda :hollow-door :x] (repeat 4 [:asl :a]) [:tax]
                 [:lda [:imm (screen/kinds kind)]]
                 [:sta [:+ :tall-kinds 14] :x] [:sta [:+ :tall-kinds 30] :x]])]
     [[:lda :tall/top] [:clc] [:adc [:imm 14]] [:sta :tall/row]
      (call tall/prepare-row)
      [:lda :hollow/door]
      (gen/if-flag :zero
        (fill :solid)
        [(fill :empty)
         [:ldx :hollow/room] [:lda :hollow-door :x] [:asl :a] [:tax]
         [:lda [:imm 0]]                   ; (the blank tile)
         (for [i [0 1 2 3 32 33 34 35]] [:sta [:+ :tall-tiles i] :x])])])))

(def ^:private unlock
  "They've got the key: the trapdoor falls open."
  [[:lda :hollow/door] [:cmp [:imm 1]]
   (gen/when-flag :equal
     (gen/move :hollow/door [:imm 2])
     (call draw-door)
     (sound/play (:smash sounds)))])

;; ---------------------------------------------------------------------------
;; The mushroom in :player

(def ^:private drop-in
  (sub/sub
   :drop-into-room
   "Put him at the top of the room, falling."
   [(call mushroom/put-one)
    [:ldx :hollow/room] [:lda :hollow-x :x] [:sta (gen/lo mushroom/player-x)]
    (gen/move (gen/hi mushroom/player-x) [:imm 0])
    (gen/move :player/y [:imm 0])
    (gen/move (gen/whole :player/y) [:imm top])
    [:lda [:imm 0]] [:sta :player/on-ground] [:sta :player/safe]
    (gen/move :player/mode (mushroom/mode :playing))]))

(def ^:private try-again
  (sub/sub
   :try-again
   "He was hurt. If nobody else is playing, the room's as it was; and if someone is, its enemies are, since
  some have to be jumped on to get anywhere."
   [(call drop-in)
    [:lda :partner/mode] [:cmp (mushroom/mode :playing)]
    (gen/if-flag :equal
     (call bring-foes-back)
     [(gen/move :found :hollow/found)
      (gen/move [:+ :found 1] [:+ :hollow/found 1])
      (call fill-room)
      [:lda :hollow/door]
      (gen/when-flag :not-zero
        (gen/move :hollow/door [:imm 0])
        (call draw-door))])]))

(def ^:private fall-through
  (sub/sub
   :fall-through
   "He's through the trapdoor: on to the next room, and the other one with him."
   [(gen/move :hollow/falling [:imm fall-frames])
    [:inc :hollow/room]
    (gen/move :hollow/door [:imm 0])
    (call fill-room)
    (sound/play (:fall sounds))
    (for [[field value] {:vx 0 :cap 0 :throwing 0 :rolling 0 :gliding 0 :on-ground 0 :late 0 :early 0 :thrown 0 :safe 0}
          who ["player" "partner"]
          :let [v (keyword who (name field))]]
      (if (= field :vx) (gen/move16 v [:imm value]) (gen/move v [:imm value])))
    (gen/move16 :player/vy [:imm (gen/fixed 3)])
    [:lda :partner/mode]
    (gen/when-flag :not-zero
      (gen/move :partner/mode (mushroom/mode :playing))
      (gen/move :partner/timer [:imm 0])
      (gen/move16 mushroom/partner-x mushroom/player-x)
      (gen/move16 :partner/y :player/y)
      (gen/move16 :partner/vy :player/vy))]))

(def ^:private look-round
  (sub/sub
   :look-round
   "After his turn: is the mushroom in :player in the thorns, or through the floor, or in bed? Or ready to try again?"
   [(mushroom/mode= :player/mode :hurt
      [:inc :player/timer]
      [:lda :player/timer] [:cmp [:imm hurt-frames]]
      (gen/when-flag :carry (call try-again))
      [:rts])
    (mushroom/mode= :player/mode :playing
      (gen/move :player/timer [:imm 0])
      (for [dy [5 13]]
        [(rt/probe mushroom/player-x 8 (gen/whole :player/y) dy)
         [:cmp [:imm (screen/kinds :hazard)]]
         (gen/when-flag :equal (call mushroom/be-hurt) [:rts])])
      [:lda (gen/whole :player/y)] [:cmp [:imm through]]
      (gen/when-flag :carry
        [:lda :hollow/falling]
        (gen/when-flag :zero (call fall-through))
        [:rts])
      [:lda :hollow/room] [:cmp [:imm last-room]]
      (gen/when-flag :not-equal [:rts])
      [:lda :boss/state] [:cmp (boss/state :gone)]
      (gen/when-flag :equal
        [:lda :player/on-ground]
        (gen/when-flag :not-zero
          ;; (the bed's two blocks wide, on the floor)
          (gen/when-close [(gen/lo mushroom/player-x) (gen/whole :player/y)] [[:imm (+ 8 (* 16 forest/bed))] [:imm 208]] 8
            (sound/play (:join sounds))
            (chase/set-out)
            (rt/transition :stolen)))))]))

(def ^:private win-acorns
  "The squirrel's gone, without his acorns."
  [[:lda :boss/state] [:cmp (boss/state :squirrel/beaten)]
   (gen/when-flag :equal
     (gen/move :boss/state (boss/state :gone))
     (sound/play (:join sounds))
     (call bring-things))])

;; ---------------------------------------------------------------------------
;; The state

(def ^:private fall
  (sub/sub
   :fall-to-room
   "The picture goes down a room, with them sinking through it. (climb/went-down takes the window's moves off their heights.)"
   [[:dec :hollow/falling]
    [:inc (gen/whole :player/y)]
    [:inc (gen/whole :partner/y)]
    (gen/move :climb/on [:imm 0xFF])       ; (as far down as there is, so it always moves)
    (tall/follow forest/hollow :climb/on {:above 1 :below 135 :most speed :up nil :down (call climb/went-down)})
    (call mushroom/pick-pose)
    (call mushroom/swap-players)
    (call mushroom/pick-pose)
    (call mushroom/swap-players)]))

(def enter
  [(call mushroom/put-at-start)
   (call mushroom/swap-players)
   [:lda :player/mode]
   (gen/when-flag :not-zero (call drop-in))
   (call mushroom/swap-players)
   (call drop-in)
   (gen/move16 :world/end [:imm 240])
   (gen/move16 :edge/left [:imm 3])
   (gen/move16 :edge/right [:imm 238])
   [:lda [:imm 0]] [:sta :hollow/falling] [:sta :hollow/door]
   [:ldx :hollow/room] [:lda :hollow-top :x] [:sta :climb/row] [:sta :tall/top]
   (call fill-room)
   (rt/draw-screen
    (title/show-game)
    (rt/show-tiles :tree :mmc3)
    mmc3/turn-on-ram
    (rt/banked-tall-level :hollow forest/hollow :climb/row (mmc3/mirror :horizontal))
    (gen/move :climb/sky [:imm 0xFF]))
   (rt/play-song :hollow)])

(defn update-with
  "`take-turn` is a frame for the mushroom in :player."
  [take-turn]
  [boss/show-tiles
   [:lda :hollow/falling]
   (gen/if-flag :not-zero
     (call fall)
     [unlock
      take-turn
      (call look-round)
      (call mushroom/swap-players)
      [:lda :hollow/falling]               ; (the first might have gone through)
      (gen/when-flag :zero
        take-turn
        (call look-round))
      (call mushroom/swap-players)
      (call things/update-foes)
      (call squirrel/act)
      win-acorns])
   (climb/paint-sky :hollow/room :hollow-dark)
   (call mushroom/draw-player)
   (call cap/draw)
   (call mushroom/swap-players)
   (call mushroom/draw-player)
   (call cap/draw)
   (call mushroom/swap-players)
   (call things/draw-things)
   (call squirrel/draw)])
