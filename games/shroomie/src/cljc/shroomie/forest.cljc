(ns shroomie.forest
  "The forest: the background's tiles and blocks, the map and who starts where on it, and
  the last screen. All from shroomie.art."
  (:require [cartridj.chr :as chr]
            [cartridj.font :as font]
            [cartridj.objects :as objects]
            [cartridj.screen :as screen]
            [cartridj.tall :as tall]
            [shroomie.art :as art]))

;; ---------------------------------------------------------------------------
;; The background's tiles: the font, then the forest

(defn- add-tiles
  "Number the 8x8 tiles of a 16x16 drawing, adding those `tiles` hasn't got. [tiles numbers]"
  [tiles pixels]
  (reduce (fn [[tiles numbers] tile]
            (if-let [i (first (keep-indexed (fn [i t] (when (= t tile) i)) tiles))]
              [tiles (conj numbers i)]
              [(conj tiles tile) (conj numbers (count tiles))]))
          [tiles []]
          (chr/tiles pixels)))

(def ^:private palette-number
  (into {} (map-indexed (fn [i [n _]] [n i]) art/background-palettes)))

(def ^:private block-name #(keyword (str "block-" %)))

(defn- add-blocks
  "Add the tiles of the blocks `chars` to `made`, {:tiles [...] :metatiles {...}}."
  [made chars]
  (reduce (fn [acc ch]
            (let [{:keys [palette kind pixels]} (art/blocks ch)
                  [tiles numbers] (add-tiles (:tiles acc) pixels)]
              (-> (assoc acc :tiles tiles)
                  (assoc-in [:metatiles (block-name ch)]
                            {:tiles numbers :palette (palette-number palette) :kind kind}))))
          made
          chars))

(def ^:private tree-only
  "The blocks that are only on the second and third maps."
  (let [in (fn [rows] (set (apply concat rows)))]
    (vec (sort (remove (in art/rows) (filter (in (concat art/climb-rows art/hollow-rows)) (keys art/blocks)))))))

(def ^:private shared "(The font's first tile is blank, and so is the forest's.)"
  (let [both (set (apply concat art/climb-rows))]
    (add-blocks {:tiles (vec font/tiles)
                 :metatiles {:nothing {:tiles [0 0 0 0] :palette (palette-number :leaves)}}}
                (sort (filter both (remove (set tree-only) (keys art/blocks)))))))

(def ^:private in-forest
  (add-blocks shared (sort (remove (into (set tree-only) (apply concat art/climb-rows)) (keys art/blocks)))))

(def ^:private in-tree (add-blocks shared tree-only))

(def tiles "For the first map and the screens." (:tiles in-forest))

(def tree-tiles
  "For the second map and the third: what they share has the same numbers in both, and the rest is instead of the first's."
  (:tiles in-tree))

(def metatiles (merge (:metatiles in-forest) (:metatiles in-tree)))

(def legend
  (into {\. :nothing \P :nothing \* :nothing \% :nothing \& :nothing \C :nothing \R :nothing \^ :nothing \! :nothing}
        (for [ch (keys art/blocks)] [ch (block-name ch)])))

;; ---------------------------------------------------------------------------
;; The map

(def level
  "It's kept in a bank, and copied to the cartridge's RAM: see shroomie.bricks."
  (assoc (screen/level {:metatiles metatiles :legend legend :rows art/rows}) :bank :pictures))

(def level-width (* 16 (:columns level)))

(def acorns (objects/in-drawing art/rows {\* :acorn}))

(def foes (objects/in-drawing art/rows {\% :beetle \& :bee}))

(defn- the-one
  "Where the map has the only `ch`."
  [ch what]
  (let [[[_ x y] :as found] (objects/in-drawing art/rows {ch :it})]
    (when-not (= 1 (count found))
      (throw (ex-info (str "The map needs one " ch ", for " what "; it has " (count found)) {})))
    {:x x :y y}))

(def start (the-one \P "where Shroomie starts"))

(def checkpoint (the-one \C "where he starts once he's met the raccoon"))

(def arena
  "The camera's place for the raccoon's screen, which has him near the right side."
  (- (:x (the-one \R "the raccoon")) 192))

(def arena-focus "What the camera's looking at then." (+ arena 120))

(def door (:x (the-one \E "the door of his house")))

;; ---------------------------------------------------------------------------
;; The second map: up the great tree

(def ^:private bark (set "ltkr"))

(defn- bark-behind
  "A thing between two pieces of bark has bark behind it."
  [row]
  (apply str (map-indexed (fn [i ch]
                            (if (and (= :nothing (legend ch)) (not= ch \.)
                                     (contains? (disj bark \r) (get row (dec i))) (contains? (disj bark \l) (get row (inc i))))
                              \t
                              ch))
                          row)))

(defn- up-and-down "A tall level. It's kept in a bank too, and copied to the cartridge's RAM when it starts." [rows]
  (assoc (tall/level {:metatiles metatiles :legend legend :rows rows}) :bank :tall-maps))

(def climb (up-and-down (mapv bark-behind art/climb-rows)))

(def hollow "The third map, inside it: see below." (up-and-down art/hollow-rows))

(def climb-height "In blocks." (:height climb))

(defn- on-climb
  "Where the second map has these: [[type column row] ...], in blocks."
  [legend]
  (vec (for [[type x y] (objects/in-drawing art/climb-rows legend)] [type (quot x 16) (quot y 16)])))

(def climb-acorns (on-climb {\* :acorn}))

(def climb-foes "And the springy fungus." (on-climb {\% :beetle \& :bee \^ :fungus}))

(def climb-starts
  "Where they start, and start again once they've got that high: [column row], the lowest first."
  (vec (sort-by (comp - second) (map rest (on-climb {\P :it \C :it})))))

(def climb-door (rest (first (on-climb {\E :it}))))

;; ---------------------------------------------------------------------------
;; The third map: down inside it, a room at a time

(def rooms
  "Each screen of the third map: {:in the column they drop in at, :door its trapdoor's first, and :things in it,
  [[type column row] ...]}. The last has no trapdoor."
  (vec (for [[room rows] (map-indexed vector (partition 15 art/hollow-rows))
             :let [all (objects/in-drawing (vec rows) {\q :in \D :door \! :key \* :acorn \% :beetle \& :bee \^ :fungus})
                   column (fn [what] (some (fn [[t x _]] (when (= t what) (quot x 16))) all))]]
         {:in (column :in) :door (column :door)
          :things (vec (for [[t x y] all :when (not (#{:in :door} t))] [t (quot x 16) (+ (* 15 room) (quot y 16))]))})))

(def hollow-acorns (vec (filter #(= :acorn (first %)) (mapcat :things rooms))))

(def bed "Its column, in the last room."
  (some #(let [i (.indexOf ^String % "u")] (when-not (neg? i) i)) art/hollow-rows))

;; ---------------------------------------------------------------------------
;; Screens that stand still

(def screens
  "A clearing in the forest, with room for words in the middle (shroomie.menu). (Its blocks' palettes have to suit
  them: color 1 of :leaves is a bright green.) Nobody walks about there, so what's solid isn't kept."
  {:clearing (-> (screen/screen
                  {:metatiles metatiles :legend legend
                   :rows ["ssscdsssssssssss"
                          "sssssssssscdssss"
                          "wxyzwxyzwxyzwxyz"
                          "WXYZWXYZWXYZWXYZ"
                          "i..............i"
                          "i..............i"
                          "i..............i"
                          "i..............i"
                          "i..............i"
                          "i..............i"
                          "i..............i"
                          "i.op.,.....,op.i"
                          "================"
                          "################"
                          "################"]})
                 (dissoc :solid)
                 (assoc :bank :pictures))})

(def all-acorns "How many there are." (count (concat acorns climb-acorns hollow-acorns)))
