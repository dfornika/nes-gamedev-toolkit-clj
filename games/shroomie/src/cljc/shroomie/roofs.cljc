(ns shroomie.roofs
  "The fourth map: the mushroom village's rooftops, by moonlight. Its tiles, blocks and colors, and who starts
  where on it, all from shroomie.art. What goes on there is in shroomie.chase.

  It's a level like the forest, and exactly as wide, so the camera, and how far anybody can go, are the same
  there and here. So are cracked bricks: they're even the same block, with the same number (`tiles` has another picture of them in
  the same place), since it's the number that shroomie.bricks looks for.

  :checkpoint says which of the two maps it is, as well as where they start: `here` and up is this one."
  (:require [cartridj.chr :as chr]
            [cartridj.objects :as objects]
            [cartridj.screen :as screen]
            [shroomie.art :as art]
            [shroomie.forest :as forest]
            [zeropage.gen :as gen]))

;; ---------------------------------------------------------------------------
;; Tiles and blocks

(def ^:private cracked (forest/legend \$))

(def ^:private cracked-tiles "The numbers its four tiles have." (:tiles (forest/metatiles cracked)))

(def ^:private numbers
  "{tile number}, with the cracked brick's where the forest has them, and nothing's 0."
  (let [tiles-of (fn [ch] (chr/tiles (:pixels (art/roofs-blocks ch))))
        fixed (into {chr/blank 0} (map vector (tiles-of \$) cracked-tiles))
        others (distinct (remove fixed (mapcat tiles-of (sort (keys art/roofs-blocks)))))
        free (remove (set (vals fixed)) (range 256))]
    (when (> (count others) (count free))
      (throw (ex-info (str "The rooftops have " (count others) " tiles, and there's room for " (count free)) {})))
    (into fixed (map vector others free))))

(def tiles
  (let [drawn (into {} (map (fn [[tile n]] [n tile])) numbers)]
    (mapv #(get drawn % chr/blank) (range (inc (apply max (keys drawn)))))))

(def ^:private palette-number (into {} (map-indexed (fn [i [n _]] [n i])) art/roofs-palettes))

(def ^:private block-name #(keyword (str "roofs-" %)))

(def ^:private own-metatiles
  (into {} (for [[ch {:keys [palette kind pixels]}] art/roofs-blocks :when (not= ch \$)]
             [(block-name ch) {:tiles (mapv numbers (chr/tiles pixels)) :palette (palette-number palette) :kind kind}])))

(when-not (= (palette-number (:palette (art/roofs-blocks \$))) (:palette (forest/metatiles cracked)))
  (throw (ex-info "A cracked brick's palette has to have the same place in roofs.txt and forest.txt" {})))

(def metatiles "All the game's: every map's blocks are numbered together." (merge forest/metatiles own-metatiles))

(def legend
  (into {\$ cracked}
        (concat (for [ch ".P*%&^CR@"] [ch :nothing])
                (for [ch (keys art/roofs-blocks) :when (not= ch \$)] [ch (block-name ch)]))))

;; ---------------------------------------------------------------------------
;; The map

(def level
  (assoc (screen/level {:metatiles metatiles :legend legend :rows art/chase-rows}) :bank :roofs))

(when-not (= (:columns level) (:columns forest/level))
  (throw (ex-info "The rooftops have to be as wide as the forest" {:roofs (:columns level) :forest (:columns forest/level)})))

(defn- places [ch] (vec (sort (map (comp vec rest) (objects/in-drawing art/chase-rows {ch :it})))))

(def acorns (objects/in-drawing art/chase-rows {\* :acorn}))

(def foes "And springy fungus." (objects/in-drawing art/chase-rows {\% :beetle \& :bat \^ :fungus}))

(def starts "Where they start, and start again: [[x y] ...]." (into (places \P) (places \C)))

(def stops "Where the squirrel is when they catch sight of him, and then off he goes: [[x y] ...]. At the last he leaves the bed."
  (places \R))

(def bed "[x y]" (first (places \@)))

(def here "The first :checkpoint that's on this map." 2)

(defn when-here "Run `then` if this is where they are, and not in the forest, or `else`. Uses A." [then else]
  [[:lda :checkpoint] [:cmp [:imm here]]
   (gen/if-flag :carry then else)])

(def tables
  "Where both maps start, by :checkpoint."
  (let [all (into [[(:x forest/start) (:y forest/start)] [(:x forest/checkpoint) (:y forest/start)]] starts)]
    {:start-x (mapv #(bit-and (first %) 0xFF) all)
     :start-x-hi (mapv #(quot (first %) 256) all)
     :start-y (mapv second all)}))
