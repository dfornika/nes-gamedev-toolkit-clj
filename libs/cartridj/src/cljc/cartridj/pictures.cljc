(ns cartridj.pictures
  "Sprite pictures kept as data, and drawn by number.

  cartridj.runtime's `metasprite` writes out the instructions for each picture it
  draws, about 20 bytes for each sprite: the quickest way, and the simplest for a few
  pictures. For a game with many, here they're tables, and one piece of code draws any
  of them. Which one is a number, so it can come from a variable: the pose of whoever's
  being drawn. There are two kinds.

  Any size (`tables` and `draw`): a picture is what `metasprite` takes, a vector of
  [tile dx dy attributes].

    (def pictures [(tileset/sprites tiles :ghost 1) (tileset/sprites tiles :big-ghost 1)])

    :tables (pictures/tables :picture pictures)      ; in the game

    (sub/sub :draw-picture \"Draw picture Y at :at/x, :at/y.\"
      (pictures/draw :picture {:x :at/x :y :at/y :count :at/count}))

  16 pixels square (`characters` and `draw-16x16`): animated characters as
  asset-tools.animations/characters gives them. It's quicker, and a picture can be
  in any palette, and face either way.

  Both return instructions, not a subroutine, so a game can put code of its own before
  them. They're long: put them in one, and call it."
  (:require [cartridj.runtime :as rt]
            [zeropage.gen :as gen]))

(defn- label [name part] (keyword (str (clojure.core/name name) "-" part)))

;; ---------------------------------------------------------------------------
;; Any size

(defn tables
  "`pictures`, a vector of them, as {label bytes} for a game's :tables (or a bank that's
  always there): for `draw` with the same `name`. A picture's number is its place in the vector.
  Each sprite is four bytes, and each picture three more. The labels are `name` and -data, -lo, -hi and -size."
  [name pictures]
  (let [sizes (mapv #(* 4 (count %)) pictures)
        starts (butlast (reductions + 0 sizes))
        data (label name "data")]
    (doseq [[i size] (map-indexed vector sizes) :when (not (<= 4 size 252))]
      (throw (ex-info (str "Picture " i " of " name " has " (quot size 4) " sprites: 1 to 63") {:picture i})))
    (when (> (count pictures) 256)
      (throw (ex-info (str name " has " (count pictures) " pictures: a number is one byte, so 256 at most") {})))
    {data (vec (for [picture pictures, [tile dx dy attributes] picture, b [dy tile (or attributes 0) dx]] (bit-and b 0xFF)))
     (label name "lo") (mapv (fn [start] [:lo [:+ data start]]) starts)
     (label name "hi") (mapv (fn [start] [:hi [:+ data start]]) starts)
     (label name "size") sizes}))

(defn draw
  "Draw the picture whose number is in Y, one of those in `tables` called `name`. Options:

    :x :y     where its top left is, on the screen: a byte each. If x is a gen/pair, of the
              byte and one that's 0 when that's on the screen, then sprites past either
              side of the screen are left out, and don't come round to the other
              (for pictures with no dx less than 0)
    :count    a variable of a byte, to count with
    :flip     a variable: if it's $40, and not 0, the picture's the other way round, left to right...
    :width    ...and this is how wide it is, in pixels
    :flicker? every other frame, draw its sprites from the last to the first. The PPU shows 8
              on a line, and drops the later ones: so different ones go, and a wide picture
              flickers where it would have a hole

  Uses A, X, Y and :rt/pointer."
  [name {:keys [x y count flip width flicker?]}]
  (when (and flip (not (int? width)))
    (throw (ex-info "To flip a picture, `draw` needs its :width" {:flip flip})))
  (let [oam (fn [i] [:+ :oam i])
        byte-of-it [:ind :rt/pointer]
        pair? (gen/pair? x)
        next-sprite (repeat 4 [:inx])
        odd-frame [[:lda :rt/frame] [:lsr :a]]]
    [[:lda (label name "lo") :y] [:sta :rt/pointer]
     [:lda (label name "hi") :y] [:sta [:+ :rt/pointer 1]]
     [:lda (label name "size") :y] [:sta count]
     [:ldx :rt/oam-next]
     [:ldy [:imm 0]]
     (when flicker?
       [odd-frame
        (gen/when-flag :carry
          [:lda count] [:sec] [:sbc [:imm 4]] [:tay])])
     (gen/do-while :not-equal
       (gen/with-operand :lda y) [:clc] [:adc byte-of-it :y] [:sta (oam 0) :x] [:iny]
       [:lda byte-of-it :y] [:sta (oam 1) :x] [:iny]
       [:lda byte-of-it :y] (when flip [:eor flip]) [:sta (oam 2) :x] [:iny]
       (if flip
         [[:lda flip]
          (gen/if-flag :zero
            [:lda byte-of-it :y]
            [[:lda [:imm (- width 8)]] [:sec] [:sbc byte-of-it :y]])
          [:clc] (gen/with-operand :adc (gen/lo x))]
         [(gen/with-operand :lda (gen/lo x)) [:clc] [:adc byte-of-it :y]])
       [:sta (oam 3) :x] [:iny]
       (if pair?
         [(gen/with-operand :lda (gen/hi x)) [:adc [:imm 0]]
          (gen/when-flag :zero next-sprite)]
         next-sprite)
       (if flicker?
         [odd-frame
          (gen/if-flag :carry
            [[:tya] [:sec] [:sbc [:imm 8]] [:tay]
             [:cpy [:imm 0xFC]]]           ; (4 before the first)
            [:cpy count])]
         [:cpy count]))
     [:stx :rt/oam-next]]))

;; ---------------------------------------------------------------------------
;; 16 pixels square

(defn characters
  "Number the pictures of animated characters, for `draw-16x16`. `found` is the :characters that
  asset-tools.animations/characters gave, `names` the ones to have, in order, and their tiles
  are the cartridge's from `first-tile` on. Gives
  {:tables {...}, for a game's :tables, and what `number` wants}. The labels are `name` and -tiles and -flips."
  [name found names first-tile]
  (let [frames (mapcat #(:frames (found %)) names)]
    (doseq [n names]
      (when-not (found n)
        (throw (ex-info (str "There's no character " n) {:name n})))
      (when-not (every? #(= 4 (count (:tiles %))) (:frames (found n)))
        (throw (ex-info (str "Pictures here are 2 by 2 tiles, and " n "'s aren't") {:name n}))))
    (when (> (count frames) 64)
      (throw (ex-info (str name " has " (count frames) " pictures, and room for 64") {})))
    {:tables {(label name "tiles") (vec (for [f frames, t (:tiles f)] (+ t first-tile)))
              (label name "flips") (vec (mapcat :flips frames))}
     :first (zipmap names (reductions + 0 (map #(count (:frames (found %))) names)))
     :characters (select-keys found names)}))

(defn number
  "The number of a character's first picture, or the `i`th of those tagged `tag`."
  ([pictures character]
   (or (get-in pictures [:first character])
       (throw (ex-info (str "There are no pictures of " character) {}))))
  ([pictures character tag i]
   (let [[from n] (get-in pictures [:characters character :tags tag])]
     (when-not (and from (< -1 i n))
       (throw (ex-info (str character " has no picture " i " tagged " tag) {})))
     (+ (number pictures character) from i))))

(defn draw-16x16
  "Draw a picture from `characters`' tables called `name`, if there's room for its four sprites (see
  cartridj.runtime/when-room). Each of these is an operand, a variable or [:imm n]:

    :x :y     where its top left is, on the screen (:y a variable, or [:imm n])
    :picture  its number
    :palette  which sprite palette, 0 to 3 (and $20 for behind the background)
    :flip     a variable: $40 to draw it the other way round, or 0
    :left :right   two variables, to work in

  Uses A, X and Y."
  [name {:keys [x y picture palette flip left right]}]
  [[:lda flip]
   (gen/if-flag :zero
     [(gen/move left x) [:clc] [:adc [:imm 8]] [:sta right]]
     [(gen/move right x) [:clc] [:adc [:imm 8]] [:sta left]])
   (gen/with-operand :lda picture) [:asl :a] [:asl :a] [:tay]
   (rt/when-room 4
     [:ldx :rt/oam-next]
     (for [[i [side dy]] (map-indexed vector [[left 0] [right 0] [left 8] [right 8]])
           :let [at (fn [field] [:+ :oam (+ (* 4 i) field)])]]
       [(gen/with-operand :lda y) (when (pos? dy) [[:clc] [:adc [:imm dy]]]) [:sta (at 0) :x]
        [:lda [:+ (label name "tiles") i] :y] [:sta (at 1) :x]
        [:lda [:+ (label name "flips") i] :y] [:eor flip] (gen/with-operand :ora palette) [:sta (at 2) :x]
        [:lda side] [:sta (at 3) :x]])
     [:txa] [:clc] [:adc [:imm 16]] [:sta :rt/oam-next])])
