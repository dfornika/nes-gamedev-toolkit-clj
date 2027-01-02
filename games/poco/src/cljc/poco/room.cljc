(ns poco.room
  "What the cartridge keeps about each screen, besides its picture: its exits, doors, sign,
  item, people and colors.

  It's a record: the same bytes in the same order for every screen (`layout`), kept in a
  bank with the screen's blocks. Arriving in a screen copies its record to the variable
  :room, and the game's rules (poco.core) read it there, with `at`. So the rules are in the
  program once, however many screens there are, and what a screen adds to the 32 KB that's
  always there is only where to find it (`tables`: 3 bytes).

  Another fact about a screen is another field in `layout`, a value for it in `details`,
  and code that reads it."
  (:require [cartridj.palette :as palette]
            [poco.art :as art]
            [poco.blocks :as blocks]
            [poco.items :as items]
            [poco.menu :as menu]
            [poco.story :as story]
            [poco.talk :as talk]
            [poco.world :as world]))

(def most-doors "The most doors a screen can have." 4)
(def most-npcs "The most people (:npcs) a screen can have." 6)

(def most-wares "The most things a shop can have for sale." 4)

(def none
  "The byte for `there isn't one`: no exit that way, no sign, no door, nothing to say."
  0xFF)
(def anywhere
  "For a door's block: any door block on the screen."
  0xFF)
(def to-cave
  "Where a door leads, if it's to the cave: every other number is a screen's."
  0xFE)

(def edges "The order of a record's exits." [:left :right :up :down])

(def guest-colors
  "How many colors the guests' sprite palettes have: three in each slot after the shared ones."
  (* 3 (- 4 art/guest-slot)))

(def layout
  "A record's fields, in order, and how many bytes each has. (A screen's doors are a byte
  for each in every :door- field, and its people in every :npc- one, so that X can count them.)"
  [[:area 1]                     ; the number of its area: whose tiles and blocks it's drawn from
   [:palettes 1]                 ; where its palette set starts in :palette-sets
   [:backdrop 1]                 ; the backdrop color
   [:guest guest-colors]         ; the guest's sprite colors (`none` in the slots it doesn't use)
   [:exits (count edges)]        ; the screen past each of `edges`, or `none`
   [:pickup-bit 1]               ; the bit in :items of the item that's lying here (0: nothing is)
   [:pickup-message 1]           ; what the game says when it's picked up
   [:pickup-top 2]               ; where it is in video memory (high byte first): its top two tiles
   [:pickup-bottom 2]            ; and its bottom two
   [:pickup-on 4]                ; the four tiles of the floor it's on, to draw when it's been taken
   [:sign 1]                     ; the message on the sign, or `none`
   [:door-at most-doors]         ; the block each door is in (row * 16 + column), or `anywhere`
   [:door-to most-doors]         ; the screen it leads to, `to-cave`, or `none` after the last door
   [:door-x most-doors]          ; where the player comes out: the pixel,
   [:door-y most-doors]
   [:door-facing most-doors]     ; and the way they face
   [:ware-at most-wares]         ; the block each thing for sale is in, or `none` after the last
   [:ware-bit most-wares]        ; its bit in :items
   [:ware-price most-wares]      ; how many coins it costs, 1 to 9
   [:ware-sold most-wares]       ; the message that says it's theirs
   [:ware-dear most-wares]       ; the message for someone without the coins
   [:npc-count 1]
   [:npc-x most-npcs]
   [:npc-y most-npcs]
   [:npc-picture most-npcs]      ; the number of their picture (poco.art/all-pictures)
   [:npc-says most-npcs]         ; the first of their talks (poco.story), or `none`
   [:enemy-first 1]              ; the numbers of its enemies: from this one
   [:enemy-end 1]])              ; up to (not including) this one

(def size "How many bytes a record is." (reduce + (map second layout)))

(def ^:private offsets
  (zipmap (map first layout) (reductions + 0 (map second layout))))

(defn at
  "The operand for byte `i` (default 0) of `field` of the screen the player is in."
  ([field] (at field 0))
  ([field i] [:+ :room (+ i (or (offsets field)
                                (throw (ex-info (str "A room has no " (pr-str field) ". It has: " (mapv first layout)) {}))))]))

(def ^:private palette-set-names
  "The palette sets, as they're numbered: nil is the world's."
  (vec (cons nil (keys (:palette-sets art/background)))))

(defn palettes-at
  "Where the 16 bytes of palette set `set-name` start in the table :palette-sets."
  [set-name]
  (* 16 (.indexOf palette-set-names set-name)))

(defn- too-many [name what n most]
  (when (> n most)
    (throw (ex-info (str "The screen " (pr-str name) " has " n " " what ": there's room for " most) {}))))

(defn- video-address [c r]
  (let [a (+ 0x2000 (* 32 r) c)] [(quot a 256) (mod a 256)]))

(defn- guest-in
  "The one character in the screen, of `characters`, with sprite palettes of its own, or nil."
  [name characters]
  (let [guests (distinct (mapcat #(art/guests-of (:kind %)) characters))]
    (when (> (count guests) 1)
      (throw (ex-info (str "The screen " (pr-str name) " has characters with palettes of their own: "
                           (pr-str guests) ". There's room for one guest's in a screen.") {})))
    (first guests)))

(defn details
  "Screen `name`'s record, as {field [byte ...]}: a field can be shorter than its room in
  `layout`, and the rest is `none`. `enemies` is every enemy there is (poco.core/enemies)."
  [name enemies]
  (let [{:keys [palettes exits pickup sign npcs wares] :as screen} (get (into {} world/screens) name)
        doors (world/doors screen)
        order (zipmap world/screen-names (range))
        before? (fn [enemy] (< (order (:screen enemy)) (order name)))
        first-enemy (count (filter before? enemies))
        mine (filter #(= name (:screen %)) enemies)
        guest (guest-in name (concat npcs mine))
        item (first (keep-indexed (fn [i {:keys [id]}] (when (= id (:item pickup)) i)) items/items))
        [c r] (:at pickup)]
    (too-many name "doors" (count doors) most-doors)
    (too-many name "things for sale" (count wares) most-wares)
    (doseq [{:keys [item price]} wares :when (not (<= 1 price 9))]
      (throw (ex-info (str "In " (pr-str name) ", " (pr-str item) " costs " (pr-str price) " coins: a price is 1 to 9") {})))
    (too-many name "people" (count npcs) most-npcs)
    {:area        [(world/area-number (world/area-of screen))]
     :palettes    [(palettes-at palettes)]
     :backdrop    [(first (art/palettes-in palettes))]
     :guest       (if guest (vec (for [colors (art/guest-palettes guest)
                                       color (take 3 (concat colors (repeat 0x0F)))]   ; (a palette can have fewer: the rest black)
                                   (palette/color color))) [])
     :exits       (vec (for [edge edges] (if-let [to (get exits edge)] (world/screen-number to) none)))
     :pickup-bit  [(if pickup (menu/bit-of item) 0)]
     :pickup-message [(if pickup (talk/number [:found (:item pickup)]) none)]
     :pickup-top  (if pickup (video-address (* 2 c) (* 2 r)) [])
     :pickup-bottom (if pickup (video-address (* 2 c) (inc (* 2 r))) [])
     :pickup-on   (if pickup ((art/block-in (:tiles (get (into {} world/areas) (world/area-of screen)))) (:on pickup :void)) [])
     :sign        [(if sign (talk/number [:sign name]) none)]
     :door-at     (vec (for [{[c r] :at} doors] (if c (+ (* 16 r) c) anywhere)))
     :door-to     (vec (for [{:keys [to]} doors] (if (= to :cave) to-cave (world/screen-number to))))
     :door-x      (mapv #(:x % 0) doors)
     :door-y      (mapv #(:y % 0) doors)
     :door-facing (mapv #(.indexOf art/directions (:facing % :down)) doors)
     :ware-at     (vec (for [{[c r] :at} wares] (+ (* 16 r) c)))
     :ware-bit    (mapv #(menu/item-bit (:item %)) wares)
     :ware-price  (mapv :price wares)
     :ware-sold   (mapv #(talk/number [:found (:item %)]) wares)
     :ware-dear   (mapv #(talk/number [:price name (:item %)]) wares)
     :npc-count   [(count npcs)]
     :npc-x       (mapv :x npcs)
     :npc-y       (mapv :y npcs)
     :npc-picture (mapv #(art/picture-number (art/character-pieces (:kind %))) npcs)
     :npc-says    (mapv #(or (story/first-talk name (:kind %)) none) npcs)
     :enemy-first [first-enemy]
     :enemy-end   [(+ first-enemy (count mine))]}))

(defn record
  "Screen `name`'s record: `size` bytes, as `layout` says."
  [name enemies]
  (let [fields (details name enemies)]
    (vec (mapcat (fn [[field n]]
                   (let [bytes (fields field)]
                     (when (> (count bytes) n)
                       (throw (ex-info (str "The screen " (pr-str name) " has " (count bytes) " bytes of " field ", and there's room for " n) {})))
                     (concat bytes (repeat (- n (count bytes)) none))))
                 layout))))

(def bytes-each
  "What a screen takes in a bank: its record, its blocks, its attributes and what's solid."
  (+ size blocks/blocks-size blocks/attributes-size blocks/solid-size))

(defn- label [name] (keyword "room" (clojure.core/name name)))

(def ^:private banks
  "The screens' names by the bank that keeps them: [[:screens-1 [names]] ...], as many
  to a bank as will fit."
  (vec (map-indexed (fn [i names] [(keyword (str "screens-" (inc i))) (vec names)])
                    (partition-all (quot 16384 bytes-each) world/screen-names))))

(defn bank-tables
  "What's in the banks (see cartridj.runtime/program): each screen's record, then its blocks,
  attributes and what's solid, one after another."
  [enemies]
  (when (> (count world/screen-names) to-cave)
    (throw (ex-info (str "There are " (count world/screen-names) " screens: their numbers are a byte, so there's room for " to-cave) {})))
  (into (array-map)
        (for [[bank names] banks]
          [bank (into {} (for [name names
                               :let [details (get (into {} world/screens) name)]]
                           [(label name) (into (record name enemies)
                                               (blocks/screen-bytes details (world/screen-data name)))]))])))

(defn tables
  "The tables that are always there: where each screen is (its bank, and its address in it),
  and the palette sets."
  []
  (let [bank-of (into {} (for [[bank names] banks, name names] [name bank]))]
    {:room-bank (mapv (fn [name] [:lo (keyword "bank" (clojure.core/name (bank-of name)))]) world/screen-names)
     :room-lo   (mapv (fn [name] [:lo (label name)]) world/screen-names)
     :room-hi   (mapv (fn [name] [:hi (label name)]) world/screen-names)
     :palette-sets (do (when (> (count palette-set-names) 16)
                         (throw (ex-info (str "There are " (count palette-set-names) " palette sets, and room for 16") {})))
                       (vec (mapcat #(take 16 (art/palettes-in %)) palette-set-names)))}))
