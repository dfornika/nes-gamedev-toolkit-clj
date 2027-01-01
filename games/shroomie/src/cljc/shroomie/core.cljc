(ns shroomie.core
  "Shroomie: a small, squishy platformer, for one mushroom or two together. They run
  and bounce through a forest eight screens wide, collecting acorns, and home
  to a mushroom house; and then up the tree it's in, where the bed is; or rather down inside it again; and then over the rooftops after it. Mind the pits, the thorns, the beetles and the bees (jump on those), and
  the raccoon: throw your cap at him, and jump on him while he's dizzy.

  The art and the map are drawn in resources/assets, at the top of the
  repository; `clojure -T:build art` turns them into shroomie.art.

  What's new here, beside the other platformers:

  - the cartridge is an MMC3 (cartridj.mmc3), whose interrupt partway down the
    picture lets the sky and treetops scroll at half the forest's speed
    (the runtime's :split), so they look far away.
  - Shroomie has 16 pictures, and which one is showing depends on what he's
    doing (mushroom/pick-pose): in the air, on how fast he's rising or falling, and
    for a moment after he lands, he's squashed.
  - two can play, with the same code moving both: see shroomie.mushroom.

  Here are a mushroom's turn and the cartridge. The rest:

    sounds    sound effects and the tune
    forest    the background, the map, and where everything starts
    pictures  the sprites' tiles and colors, and drawing one
    mushroom  how a mushroom moves and looks
    cap       throwing his cap
    partner   what two of them do for each other
    things    acorns and enemies
    bricks    cracked ones, to roll through
    raccoon   the one who's in the way
    squirrel  the one who's in the bedroom
    boss      what those two have in common
    camera    following them both
    climb     the second map: up a great tree, with a camera of its own
    hollow    the third: down inside it, through trapdoors
    roofs     the fourth: the rooftops, at night
    chase     the squirrel running off over them with the bed
    title     the title's picture, and what moves on it
    words     writing on a screen
    menu      the title, and the screen for when you've won
    levels    choosing where to begin, in the development cartridge

  At the REPL: (play! (shroomie.core/build)). Left and Right to run, A to jump (hold
  it for higher, and while falling to float down under his cap), B to throw it, Down to crouch.
  Down and B in the air bounces off the cap, once.
  Down and A rolls, through enemies and cracked bricks, and A again leaps out of it. The title asks for one player or two; and
  Start on controller 2 joins in, at any time. Land on
  the other mushroom to be thrown high."
  (:require [cartridj.runtime :as rt]
            [cartridj.sound :as sound]
            [shroomie.boss :as boss]
            [shroomie.bricks :as bricks]
            [shroomie.camera :as camera]
            [shroomie.cap :as cap]
            [shroomie.chase :as chase]
            [shroomie.climb :as climb]
            [shroomie.forest :as forest]
            [shroomie.hollow :as hollow]
            [shroomie.levels :as levels]
            [shroomie.menu :as menu]
            [shroomie.mushroom :as mushroom]
            [shroomie.partner :as partner]
            [shroomie.pictures :as pictures]
            [shroomie.raccoon :as raccoon]
            [shroomie.roofs :as roofs]
            [shroomie.sounds :as sounds]
            [shroomie.squirrel :as squirrel]
            [shroomie.things :as things]
            [shroomie.title :as title]
            [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [zeropage.sub :as sub :refer [call]]))

(def go-home
  (sub/sub
   :go-home
   "The mushroom in :player has got through the forest if he's at the door of the house."
   [[:lda :rt/state] [:cmp [:imm :state/hollow]] (gen/when-flag :equal [:rts])      ; (shroomie.hollow sees to that)
    [:cmp [:imm :state/climbing]]
    (gen/when-flag :equal (call climb/get-there) [:rts])
    [:cmp [:imm :state/roofs]]
    (gen/when-flag :equal (call chase/reach-bed) [:rts])
    [:lda :player/on-ground]
    (gen/when-flag :not-zero
      (gen/compare16 mushroom/player-x [:imm (- forest/door 4)])
      (gen/when-flag :carry
        (sound/play (:join sounds/sounds))
        (climb/set-out)
        (rt/transition :card)))]))

(def take-turn
  (sub/sub
   :take-turn
   "A frame for the mushroom in :player, whatever he's up to."
   (let [done (asm/genlabel "turned")]
     [[:lda :player/safe]
      (gen/when-flag :not-zero [:dec :player/safe])
      (mushroom/mode= :player/mode :playing
        (call mushroom/move-shroomie)
        (call cap/throw-cap)
        (call cap/bounce)
        (call cap/fly)
        (mushroom/mode= :player/mode :playing         ; (not in a pit)
          (call partner/meet-partner)
          (call things/meet-things)
          (call raccoon/meet)                         ; (these do nothing when they aren't there)
          (call squirrel/meet)
          (call mushroom/pick-pose)
          (call go-home))
        [:jmp done])
      (mushroom/mode= :player/mode :hurt              ; up, then down through everything
        (call mushroom/pick-pose)
        (gen/add16 :player/vy [:imm (gen/fixed (:gravity mushroom/physics))])
        (gen/add16 :player/y :player/vy)
        (call cap/fly)
        [:lda (gen/hi :player/vy)]
        (gen/when-flag :positive
          [:lda (gen/whole :player/y)] [:cmp [:imm 224]]
          (gen/when-flag :carry
            (gen/move :player/timer [:imm 45])
            (gen/move :player/mode (mushroom/mode :away))))
        [:jmp done])
      (mushroom/mode= :player/mode :away
        [:dec :player/timer]
        (gen/when-flag :zero (call partner/come-back))
        [:jmp done])
      (rt/when-pressed :start                ; absent: join in
        (sound/play (:join sounds/sounds))
        (gen/move :player/timer [:imm 1])
        (gen/move :player/mode (mushroom/mode :away)))
      [:label done]])))

(defn- for-development
  "The game with a level select after the title, and Select to go back to it."
  [game]
  (-> game
      (assoc :name "shroomie-dev.nes")
      (update :variables into levels/variables)
      (update :tables merge levels/tables)
      (update :states (fn [states]
                        (-> (vec (for [[name state] states]
                                   [name (cond
                                           (= name :title) (menu/title :levels)
                                           (#{:playing :climbing :hollow :roofs} name) (update state :update conj (levels/come-back))
                                           :else state)]))
                            (conj [:levels levels/state]))))))

(def ^:private game
  {:name "shroomie.nes"
   :mapper :mmc3
   :controllers 2
   :split {:line 64 :x :far/x}          ; the map's top four rows: the sky and treetops
   :variables (into [] cat [mushroom/variables pictures/variables camera/variables things/variables bricks/variables boss/variables squirrel/variables title/variables climb/variables hollow/variables chase/variables])
   :tiles forest/tiles
   :sprite-tiles pictures/sprite-tiles
   :tile-banks (conj boss/tile-banks [:title title/tiles] [:tree forest/tree-tiles] [:roofs roofs/tiles])    ; (his come first: boss/show-tiles)
   :palettes pictures/palettes
   :screens (assoc forest/screens :title (-> title/screen (dissoc :solid) (assoc :bank :pictures)))
   :levels {:forest forest/level :roofs roofs/level}
   :tall-levels {:climb forest/climb :hollow forest/hollow}
   :metatiles roofs/metatiles
   :tables (merge menu/tables things/tables bricks/tables pictures/tables boss/tables squirrel/tables title/tables climb/tables hollow/tables roofs/tables chase/tables)
   :songs {:tune sounds/tune :climb sounds/climb-tune :hollow sounds/hollow-tune :roofs sounds/roofs-tune}
   :initial :title
   :states
   [[:title (menu/title nil)]
    [:playing
     {:enter [(call mushroom/put-at-start)
              (call things/bring-foes-back)
              (gen/move16 :focus/x mushroom/player-x)
              (gen/move :boss/state (boss/state :waiting))
              (call camera/look)
              (rt/draw-screen (title/show-game) (bricks/start :forest forest/level))
              (call raccoon/put-back)
              (rt/play-song :tune)]
      :update [boss/show-tiles
               (call take-turn)
               (call mushroom/swap-players)
               (call take-turn)
               (call mushroom/swap-players)
               (call things/update-foes)
               (call raccoon/act)
               (call camera/look)
               (call bricks/mend)
               (call mushroom/draw-player)
               (call cap/draw)
               (call mushroom/swap-players)
               (call mushroom/draw-player)
               (call cap/draw)
               (call mushroom/swap-players)
               (call raccoon/draw)
               (call boss/draw-nuts)
               (call bricks/draw)
               (call things/draw-things)]}]
    [:card (menu/card :card :climbing)]
    [:climbing
     {:enter climb/enter
      :update [(call take-turn)
               (call mushroom/swap-players)
               (call take-turn)
               (call mushroom/swap-players)
               (call things/update-foes)
               (call climb/look)
               (call mushroom/draw-player)
               (call cap/draw)
               (call mushroom/swap-players)
               (call mushroom/draw-player)
               (call cap/draw)
               (call mushroom/swap-players)
               (call things/draw-things)]}]
    [:downstairs (menu/card :downstairs :hollow)]
    [:hollow
     {:enter hollow/enter
      :update (hollow/update-with (call take-turn))}]
    [:stolen (menu/card :stolen :roofs)]
    [:roofs
     {:enter chase/enter
      :update [boss/show-tiles
               (call take-turn)
               (call mushroom/swap-players)
               (call take-turn)
               (call mushroom/swap-players)
               (call things/update-foes)
               (call camera/look)
               (call chase/act)
               (call bricks/mend)
               (call mushroom/draw-player)
               (call cap/draw)
               (call mushroom/swap-players)
               (call mushroom/draw-player)
               (call cap/draw)
               (call mushroom/swap-players)
               (call chase/draw)
               (call bricks/draw)
               (call things/draw-things)
               (call chase/draw-bed)]}]
    [:won menu/won]]})

(defn build
  "Build the cartridge. Returns {:rom the .nes file's bytes, :name, ...}. With {:dev true}, it's the one
  with a level select: see shroomie.levels."
  ([] (build {}))
  ([{:keys [dev]}]
   (rt/program (if dev (for-development game) game))))
