(ns poco.art
  "How The Legend of PoCo looks: every picture, and the colors they're drawn in.

  The player comes from the PNGs in resources/assets/sprites/player (drawn in
  Aseprite; `clojure -T:build import` turns them, and the enemies' in sprites/enemies, into sprites.edn, see
  poco.import). The background (the ground, trees, doors, signs...) is in
  resources/assets/tiles.edn, drawn in a tilesheet (a PNG: `clojure -T:build
  tiles` turns the cells it uses into sheets.edn), or as text, one character
  a pixel: . is see-through (or the backdrop), and 1 2 3 are the palette's
  three colors; the colors themselves are in palettes.edn. This file reads and checks
  them (see cartridj.assets), and puts it all together.

  Change a drawing or a color, then `(play! (poco.core/build))` at the REPL."
  (:require [cartridj.assets :as assets]
            [cartridj.chr :as chr]
            [cartridj.font :as font]
            [cartridj.palette :as palette]
            [cartridj.pictures :as sprite-pictures]
            [cartridj.tileset :as tileset]
            [poco.items :as items]
            [poco.util :as util]))

;; ---------------------------------------------------------------------------
;; The player

(def art
  "What the importer made from the PNGs: {:palettes :tiles :frames}.
  GENERATED: change the pictures, not this."
  (util/inline-edn-resource "assets/sprites/sprites.edn"))

(def poses
  "Which picture is which: {direction {:stand picture :walk [four pictures]}},
  from resources/assets/sprites/player/poses.edn (which says how a picture
  is named, and how left is drawn as right). A direction that's a :mirror
  of another gets that one's pictures and :flip? true."
  (let [data (util/inline-edn-resource "assets/sprites/player/poses.edn")]
    (into {} (for [[direction {:keys [mirror] :as pose}] data]
               [direction (if mirror
                            (assoc (or (data mirror)
                                       (throw (ex-info (str "poses.edn: " (pr-str direction) " mirrors "
                                                            (pr-str mirror) ", which isn't there") {})))
                                   :flip? true)
                            pose)]))))

(def character-poses
  "How each enemy and NPC is drawn: {kind poses}, from
  resources/assets/sprites/enemies/poses.edn and npcs/poses.edn. `poses` is
  {:stand picture :walk [pictures]} for someone who looks the same every
  way, or one of those for each direction (:down :up :left :right; :left
  may be {:mirror :right})."
  (merge (util/inline-edn-resource "assets/sprites/enemies/poses.edn")
         (util/inline-edn-resource "assets/sprites/npcs/poses.edn")))

(def directions
  "The numbers the game keeps for the way the player faces."
  [:down :up :left :right])

(def slants
  "The ways the player can walk diagonally. (They still face one of `directions`: these are only
  what they look like.)"
  [:down-right :down-left :up-right :up-left])

(defn- width
  "How wide a picture made of `pieces` is, in pixels."
  [pieces]
  (+ 8 (apply max (map second pieces))))

(def frames
  "{name pieces} for the imported pictures: each piece is [tile dx dy
  palette]."
  (into {} (map (juxt :name :sprites)) (:frames art)))

(def steps
  "How many pictures a direction has: standing (0), the walk's four (1 to
  4), the swing's (5 and 6), then the walk's four again with the weapon
  held up (7 to 10): the swing's first picture down to the knees (see
  `raised-cut`),
  over the walk's feet. Then the swing's and those four once more, with the
  sword (11 to 16: `sword-steps` after the stick's)."
  (let [{:keys [walk swing]} (:down poses)]
    (+ 1 (count walk) (* 2 (+ (count swing) (count walk))))))

(def first-swing "The first step that has a weapon in it." 5)
(def sword-steps "How many steps after the stick's the sword's are." 6)

(def slant-steps
  "The number of the step before the first of the four of walking diagonally: in the table of
  pictures, a slant's are in the row of the direction with its number (see `picture-tables`)."
  16)

(def guest-palettes
  "{character [palette ...]}: the sprite palettes a character brings, in
  the slots after the shared ones (see asset-tools.sprites). A screen that shows
  the character loads them: see poco.core/show-screen."
  (:guests art))

(def guest-slot
  "The first sprite palette slot that guests' palettes go in: after the
  shared ones."
  (count (:palettes art)))

(def player-slot
  "The sprite palette that's the player's, and nobody else's (see
  poco.import/shared-palettes): dark, shirt and skin. Nothing that should stay the same
  when the player's colors change can use it."
  0)

(def ^:private lasting-palettes
  "The shared sprite palettes that aren't the player's, as [slot colors]."
  (vec (remove #(= player-slot (first %)) (map-indexed vector (:palettes art)))))

(defn missing
  "The pictures `poses` names that haven't been imported."
  []
  (->> (vals poses)
       (mapcat (fn [{:keys [stand walk swing sword]}] (concat [stand] walk swing sword)))
       (mapcat #(if (vector? %) % [%]))
       distinct
       (remove frames)
       sort))

(defn flip-pieces
  "`pieces` ([tile dx dy palette] ...) as if seen in a mirror: each piece
  the other side of the middle of a picture that's `width` pixels wide,
  and flipped left to right."
  [pieces width]
  (vec (for [[tile dx dy attributes] pieces]
         [tile (- width 8 dx) dy (bit-xor (or attributes 0) 0x40)])))

(defn pieces
  "What to draw for `picture` (a name or [top bottom] from `poses`), mirrored
  if `flip?`. A [top bottom] is the top picture's pieces above `cut` pixels
  down (16, the waist, unless given) with the bottom picture's from there."
  ([picture flip?] (pieces picture flip? 16))
  ([picture flip? cut]
   (let [frame (fn [name]
                 (or (frames name)
                     (:sprites (first (:frames art)))
                     (throw (ex-info "No player pictures at all: run clojure -T:build import" {}))))
         found (if (vector? picture)
                 (let [[top bottom] picture]
                   (vec (concat (filter #(< (nth % 2) cut) (frame top))
                                (remove #(< (nth % 2) cut) (frame bottom)))))
                 (frame picture))]
     (if flip?
       (flip-pieces found (width found))
       found))))

(def raised-cut
  "Walking with the weapon held up is the first swing picture down to here
  (pixels down), and the walk's legs below it: just the bottom row of tiles,
  so the walk's swinging arms don't show."
  24)

(defn- character-pose
  "The {:stand :walk :flip?} of a character of `kind` facing `direction`."
  [kind direction]
  (let [data (or (character-poses kind)
                 (throw (ex-info (str "No pictures for " (pr-str kind) ": see sprites/enemies/poses.edn and npcs/poses.edn") {})))]
    (if (:stand data)
      data
      (let [{:keys [mirror] :as pose} (get data direction)]
        (if mirror
          (assoc (or (data mirror) (throw (ex-info (str "poses.edn: " (pr-str direction) " mirrors " (pr-str mirror) ", which isn't there") {})))
                 :flip? true)
          (or pose (throw (ex-info (str (pr-str kind) " has no pictures facing " (pr-str direction)) {}))))))))

(defn character-pieces
  "What to draw for an enemy or NPC of `kind` (:teenager, :ron) facing
  `direction`: standing, or (`step` 1, 2, ...) a picture of its :walk if
  it has one. A picture that goes :over it comes first, as the NES
  draws earlier sprites in front."
  ([kind] (character-pieces kind 0 :down))
  ([kind step direction]
   (let [{:keys [stand walk over flip?]} (character-pose kind direction)]
     (vec (concat (when over (pieces over (boolean flip?)))
                  (pieces (get (vec (cons stand walk)) step stand) (boolean flip?)))))))

(defn walks?
  "Does a character of this `kind` have pictures of walking?"
  [kind]
  (boolean (seq (:walk (character-pose kind :down)))))

(defn guests-of
  "The characters whose palettes a character of this `kind` (:teenager,
  :ron) needs loaded: none if every picture of it fits the shared palettes."
  [kind]
  (let [named (into {} (map (juxt :name :character)) (:frames art))]
    (set (for [direction directions
               :let [{:keys [stand walk over]} (character-pose kind direction)]
               picture (mapcat #(if (vector? %) % [%]) (concat [stand] walk (when over [over])))
               :let [who (named picture)]
               :when (contains? guest-palettes who)]
           who))))

(defn pose-pieces
  "The pieces for a direction and a step: 0 is standing, 1 to 4 the walk
  cycle, 5 and 6 the swing of the stick, and 7 on the walk with the weapon
  held up (the swing's first picture on top of the walk's feet: see `raised-cut`); from 11,
  the same as 5 to 10 with the sword. A picture
  that hasn't been imported yet is drawn as the direction's standing one."
  [direction step]
  (let [{:keys [stand walk swing sword flip?]} (poses direction)
        sword? (>= step (+ first-swing sword-steps))
        swing (if sword? sword swing)
        step (if sword? (- step sword-steps) step)
        plain (+ 1 (count walk) (count swing))
        picture (if (< step plain)
                  (nth (concat [stand] walk swing) step)
                  ;; the legs of the walk's picture: the second of [head legs]
                  (let [legs (nth walk (- step plain))]
                    [(first swing) (if (vector? legs) (second legs) legs)]))
        have? (every? frames (if (vector? picture) picture [picture]))]
    (pieces (if have? picture stand) flip? (if (< step plain) 16 raised-cut))))

(defn player-in-palette
  "The player drawn in sprite palette `slot` instead of their own, for the title and the screen where
  you choose one, which have all four: standing, facing us, or with a direction and step (see `pose-pieces`)."
  ([slot] (player-in-palette slot :down 0))
  ([slot direction step]
   (mapv (fn [[tile dx dy attributes]] [tile dx dy (bit-or slot (bit-and-not (or attributes 0) 3))])
         (pose-pieces direction step))))

;; ---------------------------------------------------------------------------
;; The sword's slash

(def slash-stages
  "How many pictures the slash has, one after another: the sword at five angles, from one side of
  the player, round the front, to the other." 5)

(def slash-places
  "Where the slash's picture goes, for each way the player faces: how far its left and
  top are from the player's. (Up and down are 48x32, left and right 32x48.)"
  {:down [-16 18] :up [-16 -15] :left [-23 -5] :right [7 -5]})

(defn slash-pieces
  "The pieces for `stage` (1, 2...) of the slash: sprites/effects/slash-right-01.png and
  so on. The left's are the right's, mirrored."
  [direction stage]
  (let [picture (fn [d] (keyword (str "slash-" (name d) "-0" stage)))]
    (if (= direction :left)
      (flip-pieces (pieces (picture :right) false) 32)
      (pieces (picture direction) false))))

;; ---------------------------------------------------------------------------
;; The pictures, as a table in the ROM
;;
;; Every picture the game can draw (each step of each direction of the
;; player, of each character, the explosion) is listed once, and the ROM
;; keeps its pieces as data. One small routine (poco.core/draw-picture)
;; draws any of them, given its number: far less than the instructions for
;; each picture written out.

(def all-pictures
  "Every distinct set of pieces the game draws, in a vector: a picture's
  number is its place here."
  (vec (distinct
        (concat
         (for [direction directions, step (range steps)]
           (pose-pieces direction step))
         (for [slant slants, step (range 1 5)]
           (pose-pieces slant step))
         (for [kind (keys character-poses)
               direction directions
               step (range (inc (count (:walk (character-pose kind direction)))))]
           (character-pieces kind step direction))
         (for [n (range 1 5)]
           (pieces (keyword (str "explosion-0" n)) false))
         (for [direction directions, stage (range 1 (inc slash-stages))]
           (slash-pieces direction stage))
         (for [slot (range 4)]
           (player-in-palette slot))
         ;; walking in, on the title
         (for [slot (range 4), step (range 1 5)]
           (player-in-palette slot :left step))))))

(def ^:private picture-numbers (zipmap all-pictures (range)))

(defn picture-number
  "The number of the picture that's these `pieces` (see `all-pictures`)."
  [pieces]
  (or (picture-numbers pieces)
      (throw (ex-info "That picture isn't in art/all-pictures" {:pieces pieces}))))

(def player-picture-stride
  "The player's picture for a direction and a step is at
  direction * stride + step in `:player-pictures`, and for walking diagonally at
  slant * stride + `slant-steps` + step."
  32)

(def picture-tables
  "What poco.core/draw-picture reads, as {label bytes} for the ROM's
  :tables (see cartridj.pictures), and which of the pictures are the player's."
  (do
    (when (or (< player-picture-stride (+ slant-steps 5)) (> steps (inc slant-steps)))
      (throw (ex-info "The player has more pictures per direction than the table has room for" {})))
    (assoc (sprite-pictures/tables :picture all-pictures)
           :player-pictures
           (vec (for [[direction slant] (map vector directions slants), step (range player-picture-stride)]
                  (picture-number (if (< slant-steps step (+ slant-steps 5))
                                    (pose-pieces slant (- step slant-steps))
                                    (pose-pieces direction (min step (dec steps))))))))))

;; ---------------------------------------------------------------------------
;; The background

(def pictures
  "The things drawn whole (:pictures in tiles.edn), by id, with the blocks
  they were cut into (pictures.edn): {id {:size [columns rows] :blocks
  {[column row] block-id}}}. A block that's all see-through isn't there."
  (let [cut (util/inline-edn-resource "assets/pictures.edn")]
    (into {} (for [{:keys [id] :as spec} (:pictures (util/inline-edn-resource "assets/tiles.edn"))
                   :let [{:keys [palettes] :as made}
                         (or (cut id) (throw (ex-info (str "tiles.edn's picture " (pr-str id) " hasn't been cut into blocks: run clojure -T:build pictures") {})))]]
               [id (assoc (merge spec made)
                          :blocks (into {} (for [[r row] (map-indexed vector palettes), [c palette] (map-indexed vector row)
                                                 :when palette]
                                             [[c r] (keyword (name id) (str "c" c "r" r))])))]))))

(def ^:private picture-metatiles
  "The pictures' blocks as drawings, like those of tiles.edn's :metatiles."
  (vec (for [[picture {:keys [blocks palettes rows doors kind]}] (sort-by key pictures)
             [[c r] id] (sort-by (fn [[[c r] _]] [r c]) blocks)]
         {:id id
          :picture picture
          :palette (get-in palettes [r c])
          :kind (if (some #{[c r]} doors) :door (or kind :solid))
          :pixels (mapv #(subs % (* 16 c) (* 16 (inc c))) (subvec rows (* 16 r) (* 16 (inc r))))})))

;; Tiles with edges (:edged in tiles.edn): a path that's round at the corners.

(def around
  "The blocks next to one, [column row] from it, in the order of the bits of an edged
  block's number: which of them are more of the same."
  [[0 -1] [1 0] [0 1] [-1 0]      ; up, right, down, left
   [1 -1] [1 1] [-1 1] [-1 -1]])  ; and the corners, from the top right, clockwise

(def ^:private quarters
  "The quarters of a block, as [column row]: [the bits of `around` for the block beside it, the one
  above or below it, and the one between those]."
  {[0 0] [3 0 7], [1 0] [1 0 4], [0 1] [3 2 6], [1 1] [1 2 5]})

(defn edges-number
  "The number of the edged block with neighbors `same?` ([true or false ...], in the order of
  `around`). A corner only shows if the blocks on both sides of it are there, so
  the others don't count: 47 different numbers, of the 256."
  [same?]
  (let [counts? (fn [i] (every? (fn [[beside above between]]
                                  (or (not= i between) (and (same? beside) (same? above))))
                                (vals quarters)))]
    (reduce + (for [i (range 8) :when (and (same? i) (counts? i))] (bit-shift-left 1 i)))))

(def ^:private edges-numbers
  (vec (distinct (for [n (range 256)] (edges-number (mapv #(bit-test n %) (range 8)))))))

(defn edged-id
  "The name of the block that's edged tile `id` with that number (see `edges-number`): all
  the same round it (255) is just `id`."
  [id number]
  (if (= number 255) id (keyword (name id) (str "edges-" number))))

(defn- edged-pixels
  "The drawing of the edged block `number`: each of its quarters is cut from the round patch
  `round` (32x32) or the block of inside corners `inside` (16x16), rows of text."
  [round inside number]
  (let [cut (fn [rows c r] (mapv #(subs % (* 8 c) (* 8 (inc c))) (subvec rows (* 8 r) (* 8 (inc r)))))
        quarter (fn [[qx qy :as q]]
                  (let [[beside above between] (map #(bit-test number %) (quarters q))
                        ;; the patch is four quarters across: the outer ones have the edge, and the
                        ;; inner ones don't. A left quarter comes from column 0 or 2, a right one from 3 or 1
                        ;; (so that what's side by side in the patch is side by side in the block)
                        across (if beside ([2 1] qx) ([0 3] qx))
                        down (if above ([2 1] qy) ([0 3] qy))]
                    (if (and beside above (not between))
                      (cut inside qx qy)
                      (cut round across down))))]
    (vec (mapcat (fn [qy] (map str (quarter [0 qy]) (quarter [1 qy]))) [0 1]))))

(defn- with-edged
  "The drawings with a block for every number of each of the `edged` tiles, in place of the parts
  they're made from."
  [drawings edged]
  (let [pixels (into {} (map (juxt :id :pixels)) drawings)]
    (into (vec (remove :part drawings))
          (for [{:keys [id palette kind inside] [[nw ne] [sw se]] :round} edged
                :let [beside (fn [a b] (mapv str (pixels a) (pixels b)))
                      round (into (beside nw ne) (beside sw se))]
                number edges-numbers]
            (cond-> {:id (edged-id id number) :palette palette :edged id
                     :pixels (edged-pixels round (pixels inside) number)}
              kind (assoc :kind kind))))))

(def background
  "The background's drawings, checked (see cartridj.assets):
  {:backdrop :palettes :metatiles}. In resources/assets/tiles.edn."
  (let [data (util/inline-edn-resource "assets/tiles.edn")
        sheets (util/inline-edn-resource "assets/sheets.edn")
        colors (assets/palettes (util/inline-edn-resource "assets/palettes.edn") "palettes.edn")]
    (assoc data
           :colors colors
           :metatiles (-> (:metatiles data)
                          (assets/with-sources sheets "tiles.edn")
                          (with-edged (:edged data))
                          (into picture-metatiles)
                          (assets/drawings colors "tiles.edn")))))

(def more-letters
  "What people need to say that cartridj.font hasn't got: {character tile}, after the font's own in `box-font`."
  (array-map \, (chr/tile ["........" "........" "........" "........" "..11...." "...1...." "..1....." "........"])
             \' (chr/tile ["...1...." "...1...." "..1....." "........" "........" "........" "........" "........"])))

(def box-font
  "The font on a solid background, for the text box: the letters are color
  1 and the background color 3, so they stand out in the box whatever's
  behind it (a tile of the world's has no see-through: that's the backdrop
  color)."
  (mapv (fn [glyph]
          (into (vec (repeat 8 0xFF))                                  ; plane 0: all on
                (map #(bit-xor % 0xFF) (take 8 glyph))))              ; plane 1: off for the letters
        (into font/tiles (vals more-letters))))

(def window-pieces
  "The tiles of the text box's frame, after the first of them (:window in `tiles`)."
  {:top-left 0, :top-right 1, :bottom-left 2, :bottom-right 3, :across 4, :down 5, :arrow 6})

(def ^:private window
  "The text box's frame, in the colors of `box-font`, and the arrow that says there's more."
  (let [corner ["33333333" "33333333" "33333333" "33331111" "33311111" "33311333" "33311333" "33311333"]
        mirrored #(mapv (comp (partial apply str) reverse) %)
        upended (comp vec reverse)]
    (mapv chr/tile
          [corner (mirrored corner) (upended corner) (mirrored (upended corner))
           ["33333333" "33333333" "33333333" "11111111" "11111111" "33333333" "33333333" "33333333"]
           (vec (repeat 8 "33311333"))
           ["33333333" "33333333" "31111111" "33111113" "33311133" "33331333" "33333333" "33333333"]])))

(def cursor-look
  "How the items screen's cursor is drawn: a sprite palette that has white
  in it, if there is one, or its lightest color, and which of that
  palette's colors it is."
  (or (first (for [[i p] lasting-palettes
                   [c color] (map-indexed vector p)
                   :when (= color 0x30)]
               {:palette i :digit (inc c)}))
      {:palette (ffirst lasting-palettes) :digit 3}))

(def cursor
  "One corner of the cursor, 8x8: the box round an item on the items screen
  is four of these, flipped."
  (let [d (str (:digit cursor-look))]
    (chr/tile [(str d d d d d "...")
               (str d "...." "...")
               (str d ".......")
               (str d ".......")
               (str d ".......")
               "........" "........" "........"])))

(def arrow
  "The left half of an arrow pointing down, 8x16, in the lightest color of a player's palette (their
  skin). poco.choose draws the right half as its mirror image."
  (let [row (fn [n] (str (apply str (repeat (- 8 n) ".")) (apply str (repeat n "3"))))]
    (chr/tiles (mapv row [3 3 3 3 3 3 3 3 8 7 6 5 4 3 2 1]))))

(def ^:private shared
  "The background's graphics that every set of tiles starts with, so that they have the same numbers in
  all of them: tile 0 is blank, then the floor (what's drawn where an item was picked up), and the
  text box's font and frame."
  [[:blank  [chr/blank]]
   [:floor  (->> (:metatiles background)
                 (filter #(= :void (:id %)))
                 (mapcat (comp chr/tiles :pixels))
                 distinct
                 (remove #{chr/blank})
                 vec)]
   [:box-font box-font]
   [:window window]])

(def stage-blocks
  "The blocks of the screen where you choose a player (poco.choose)."
  [:curtain :curtain-left-edge :curtain-right-edge :curtain-top :swag-left :swag-right :stage])

(def ^:private block-drawings
  "{id [top-left top-right bottom-left bottom-right]}: the tiles each of the background's blocks is drawn with."
  (into {} (map (juxt :id (comp vec chr/tiles :pixels))) (:metatiles background)))

(defn- drawing-of [id]
  (or (block-drawings id) (throw (ex-info (str "There's no block called " (pr-str id)) {}))))

(def shared-tiles
  "The tiles that every set starts with (see `shared`), without the names."
  (vec (mapcat second shared)))

(def tiles
  "The background's graphics on the title, the items screen and where you choose a player, with names (see
  cartridj.tileset): the first pattern table. The world's blocks aren't here: each
  area of it has a set of tiles of its own (`tile-set`, poco.world/areas)."
  (tileset/tileset (-> shared
                       (into [[:font font/tiles]
                              [:slot items/slot]
                              [:stage (vec (distinct (mapcat drawing-of stage-blocks)))]])
                       ;; each item's picture: 2x2 tiles
                       (into (for [{:keys [id drawing]} items/items]
                               [(keyword "item" (name id)) drawing])))))

(defn tile-set
  "The tiles that a background made of the blocks `ids` is drawn from: the `shared-tiles`, then
  each different tile of the blocks, once. There can be more than fit (256): see poco.world/areas."
  [ids]
  (into shared-tiles (comp (mapcat drawing-of) (remove (set shared-tiles)) (distinct)) ids))

(defn block-in
  "A function from a block's id to the numbers of its four tiles in `tile-set`."
  [tile-set]
  (let [number (into {} (map (fn [[i tile]] [tile i])) (reverse (map-indexed vector tile-set)))]
    (fn [id]
      (mapv #(or (number %) (throw (ex-info (str "The tiles of the block " (pr-str id) " aren't in the set") {})))
            (drawing-of id)))))

(def heart-look
  "How the hearts are drawn: a sprite palette that has a red in it (not the
  player's), the digit of that red, and the digit of the lightest color
  there, for the shine."
  (or (first (for [[i p] lasting-palettes
                   [c color] (map-indexed vector p)
                   :when (#{0x05 0x06 0x15 0x16 0x26} color)]
               {:palette i :red (inc c) :shine (inc (.indexOf (vec p) (apply max p)))}))
      {:palette (ffirst lasting-palettes) :red 1 :shine 3}))

(defn- heart-tile [full?]
  (let [r (str (:red heart-look)) w (str (if full? (:shine heart-look) (:red heart-look))) i (if full? r ".")]
    (chr/tile [(str "." r r ".." r r ".")
               (str r w r i i i i r)
               (str r w i i i i i r)
               (str r i i i i i i r)
               (str "." r i i i i r ".")
               (str ".." r i i r "..")
               (str "..." r r "...")
               "........"])))

(def hearts
  "A heart, full and empty (an outline): 8x8 sprite tiles."
  {:full (heart-tile true) :empty (heart-tile false)})

;; ---------------------------------------------------------------------------
;; The cave's sprites: beetles, coins, and the coin counter. They're drawn in
;; the one sprite palette of their own, the guests' slot (see `cave-sprite-palette`).
;; The drawings are PNGs (resources/assets/sprites/cave), described in creatures.edn.

(def creature-drawings
  "The cave's sprites' drawings, checked (see cartridj.assets), by id:
  {:beetle-a :beetle-b :coin :coin-icon} to {:id :pixels :colors ...}."
  (let [data (util/inline-edn-resource "assets/creatures.edn")
        sheets (util/inline-edn-resource "assets/sheets.edn")
        colors (assets/palettes (util/inline-edn-resource "assets/palettes.edn") "palettes.edn")]
    (into {} (map (juxt :id identity))
          (-> (:drawings data)
              (assets/with-sources sheets "creatures.edn")
              (assets/drawings colors "creatures.edn")))))

(def ^:private palette-colors
  (assets/palettes (util/inline-edn-resource "assets/palettes.edn") "palettes.edn"))

(def cave-sprite-palette
  "The colors of the cave's beetles (:beetle in palettes.edn), as NES color
  numbers, for the sprite palette after the shared ones (the guests' slot,
  which the cave has no guests for)."
  (mapv palette/color (:beetle palette-colors)))

(def coin-slot
  "The sprite palette the coins and the coin counter are drawn in: the
  shared palette with their colors (:coin in palettes.edn, in the order they're
  in poco.import/shared-palettes: it's an error if there's no such palette)."
  (let [colors (mapv palette/color (:coin palette-colors))]
    (or (first (for [[i p] lasting-palettes :when (= colors (vec p))] i))
        (throw (ex-info (str ":coin in palettes.edn is " (pr-str colors) " (NES color numbers), which isn't one of the shared sprite palettes besides the player's, in that order: "
                             (pr-str (:palettes art)))
                        {:coin colors})))))

(def beetle-a
  "A beetle, 16x8, facing right, one set of legs."
  (:pixels (creature-drawings :beetle-a)))

(def beetle-b
  "The beetle with the other legs."
  (:pixels (creature-drawings :beetle-b)))

(def coin-drawing
  "A coin, 8x16."
  (:pixels (creature-drawings :coin)))

(def coin-icon
  "A little coin, 8x8, for the counter."
  (:pixels (creature-drawings :coin-icon)))

(def sprite-tiles
  "The sprites' graphics (the second pattern table): tile 0 is blank, and
  the importer's pictures come next, numbered from 1 (the player, the
  enemies, the explosion), then the items screen's cursor."
  (tileset/tileset [[:blank  [chr/blank]]
                    [:sprites (map chr/tile (:tiles art))]
                    [:cursor [cursor]]
                    [:arrow arrow]
                    [:heart [(:full hearts)]]
                    [:heart-empty [(:empty hearts)]]
                    [:beetle-a beetle-a]
                    [:beetle-b beetle-b]
                    [:coin coin-drawing]
                    [:coin-icon [(chr/tile coin-icon)]]
                    ;; the digits for the coin counter: the font's tiles, in the palette's
                    ;; last color (the lightest; the font's own is its first): both planes
                    [:digits (mapv (fn [t] (let [plane (vec (take 8 t))] (into plane plane)))
                                   (subvec font/tiles 27 37))]]))

(defn palette-set
  "The backdrop and four background palettes (names, see palettes.edn) of a
  set: `nil` is the world's, otherwise a name from :palette-sets in
  tiles.edn (:indoors, :streets...), which a screen asks for with :palettes."
  [set-name]
  (if set-name
    (or (get-in background [:palette-sets set-name])
        (throw (ex-info (str "tiles.edn has no palette set " (pr-str set-name) ": "
                             (pr-str (keys (:palette-sets background)))) {})))
    (select-keys background [:backdrop :palettes])))

(defn metatiles-in
  "The 16x16 blocks that backgrounds are made of, as colored by palette set
  `set-name` (see `palette-set`): which of that set's four
  palettes colors them (nil if it doesn't have the tile's palette: the
  block can't be used in a screen with that set). The set's :recolor, {palette palette},
  says which to use in place of the one a tile is drawn in. :kind says what it's like
  to walk into: :solid blocks the player, :empty doesn't. (Its tiles' numbers
  depend on the set of tiles it's drawn from: `block-in`.)"
  [set-name]
  (let [{:keys [palettes recolor]} (palette-set set-name)
        numbers (into {} (map-indexed (fn [i name] [name i])) palettes)]
    (into {} (for [{:keys [id palette kind]} (:metatiles background)
                   :let [palette (get recolor palette palette)]]
               [id (cond-> {:palette (numbers palette)
                            :palette-name palette}
                     kind (assoc :kind kind))]))))

(def metatiles
  "The blocks, as the world's palettes color them (`metatiles-in nil`)."
  (metatiles-in nil))

;; ---------------------------------------------------------------------------
;; Colors

(def backdrop
  "The color behind everything (the grass shows it through)."
  (palette/color (:backdrop background)))

(def ^:private sprite-palettes
  (vec (take 4 (concat (:palettes art) (mapcat val guest-palettes)))))

(def palettes
  "Four background palettes (each three colors besides the backdrop) and
  four for sprites: the shared ones (the player's, and the one for hearts and coins),
  and a guest's after them (a screen loads the guest it needs: see
  poco.core/show-screen). Colors are names (see cartridj.palette/colors) or numbers."
  (palette/palettes
   {:backdrop   backdrop
    :background (mapv (:colors background) (:palettes background))
    ;; the shared palettes, then (to start with) the first guest's: a screen
    ;; that shows another guest loads its own over them
    :sprites    sprite-palettes}))

(defn palettes-in
  "The 32 bytes of palette memory for palette set `set-name` (see
  `palette-set`): its backdrop and background palettes, and the same
  sprites."
  [set-name]
  (let [{:keys [backdrop palettes]} (palette-set set-name)]
    (palette/palettes
     {:backdrop   (palette/color backdrop)
      :background (mapv (:colors background) palettes)
      :sprites    sprite-palettes})))