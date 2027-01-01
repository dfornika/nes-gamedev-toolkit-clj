(ns asset-tools.animations
  "Animated characters, from the files they're animated in. JVM only: it runs when you
  prepare a game's art, and gives (or writes) data that the game is built from.

  Where asset-tools.sprites wants a picture file for each frame, here a character is one
  file: an Aseprite file with all its frames, or a sheet (a PNG, often what an asset pack
  has) with them side by side. Each character has one palette of three colors.

    (characters
      [{:name :hero   :file \"hero.aseprite\"}
       {:name :acorn  :file \"acorn.aseprite\"}
       {:name :bee    :file \"bee.aseprite\" :palette :acorn}        ; shares the acorn's colors
       {:name :knight :file \"pack/knight.png\" :cell [16 24]        ; a sheet, a row at a time
        :tags {:run [0 5] :die [6 9]}}])                            ; first and last, from 0

  gives

    {:palettes   {:hero [15 21 54] ...}        ; NES colors 1, 2 and 3, darkest first
     :tiles      [[\"..1122..\" ...] ...]        ; eight strings each
     :characters {:hero {:size   [2 2]          ; in tiles
                         :palette :hero
                         :frames [{:tiles [0 1 2 3]       ; a row at a time
                                   :flips [0 0 0 0x40]    ; 0x40 flipped left to right, 0x80 upside
                                   :time 18} ...]         ;   down: the bits the PPU wants. Time in NES frames
                         :tags   {:walk [4 4] ...}} ...}} ; first frame, and how many

  A tile that's the same as another, or its mirror image, is stored once.

  Nothing is repainted. A pixel that isn't exactly a NES color (in Aseprite's table), or a
  character with a fourth color, is an error that says where. asset-tools.check finds
  them all at once."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [asset-tools.ase :as ase]
            [asset-tools.pictures :as pictures]
            [cartridj.palette :as palette]))

(def ^:private nes-number
  "{[r g b] NES color}. Several are black: $0F is the one to use."
  (assoc (into {} (map (fn [[n rgb]] [rgb n])) (reverse (map-indexed vector palette/rgb-palette-aseprite)))
         [0 0 0] 0x0F))

(defn- hex [[r g b]] (format "#%02X%02X%02X" r g b))

(defn- colors-of
  "An image's pixels as NES color numbers, nil where see-through."
  [{:keys [pixels]} where]
  (vec (map-indexed
        (fn [y row]
          (vec (map-indexed
                (fn [x [r g b a]]
                  (let [stop #(throw (ex-info (str where ", x" x " y" y ": " %) {:x x :y y}))]
                    (case (int a)
                      0 nil
                      255 (or (nes-number [r g b])
                              (stop (str (hex [r g b]) " isn't a NES color. The nearest is "
                                         (hex (palette/rgb-palette-aseprite (palette/nearest [r g b] palette/rgb-palette-aseprite))))))
                      (stop "a half see-through pixel"))))
                row)))
        pixels)))

(defn cells
  "An image cut into cells `w` by `h`, a row at a time."
  [{:keys [width height pixels]} [w h] where]
  (when-not (and (zero? (mod width w)) (zero? (mod height h)))
    (throw (ex-info (str where " is " width "x" height ", which isn't a whole number of " w "x" h " cells") {})))
  (vec (for [cy (range 0 height h), cx (range 0 width w)]
         {:width w :height h :pixels (mapv #(subvec % cx (+ cx w)) (subvec pixels cy (+ cy h)))})))

(defn aseprite? [file] (boolean (re-find #"(?i)\.(ase|aseprite)$" (str file))))

(defn read-frames
  "A file's frames: {:images [...] :times [milliseconds ...] :tags {:name [first last]}}.
  With `cell`, [w h], each picture in the file is a sheet of them."
  [file cell]
  (let [{:keys [times tags]} (if (aseprite? file) (ase/read-animation file) {:times [100]})
        images (if (aseprite? file) (mapv #(ase/read-image file %) (range (count times))) [(pictures/read-image file)])
        cut (if cell (mapv #(cells % cell file) images) (mapv vector images))]
    {:images (vec (apply concat cut))
     :times (vec (mapcat (fn [t c] (repeat (count c) t)) times cut))
     ;; (with several pictures to a frame, its tags aren't about the pictures)
     :tags (if cell {} (into {} (for [{:keys [name from to]} tags] [(keyword (str/replace name #"\s+" "-")) [from to]])))}))

(defn- light [n] (let [[r g b] (palette/rgb-palette-aseprite n)] (+ (* 0.3 r) (* 0.59 g) (* 0.11 b))))

(defn- read-character [{:keys [name file cell tags palette]}]
  (let [found (read-frames file cell)
        n (count (:images found))
        where (.getName (io/file file))
        {:keys [width height]} (first (:images found))]
    (when-not (and (zero? (mod width 8)) (zero? (mod height 8)))
      (throw (ex-info (str where " is " width "x" height ": a sprite's sides are multiples of 8") {})))
    {:name name :where where :palette (or palette name)
     :size [(quot width 8) (quot height 8)]
     :frames (vec (map-indexed (fn [i image] (colors-of image (str where (when (> n 1) (str ", frame " (inc i)))))) (:images found)))
     :times (mapv #(max 1 (Math/round (* % 0.0600988))) (:times found))
     :tags (into {} (for [[tag [from to]] (or tags (:tags found))]
                      (if (<= 0 from to (dec n))
                        [tag [from (inc (- to from))]]
                        (throw (ex-info (str where ": " tag " is frames " from " to " to ", and it has 0 to " (dec n)) {})))))}))

(defn- palettes-of
  "{name [color color color]}: what the characters that share each palette use."
  [characters]
  (into {}
        (for [[name sharing] (group-by :palette characters)
              :let [used (sort-by light (disj (into #{} (comp (mapcat :frames) cat cat) sharing) nil))]]
          (if (<= (count used) 3)
            [name (vec used)]
            (throw (ex-info (str "The palette " name " would need " (count used) " colors, and has room for 3: "
                                 (str/join ", " (for [c used]
                                                  (str (hex (palette/rgb-palette-aseprite c)) " ("
                                                       (str/join " " (for [{:keys [where frames]} sharing
                                                                           :when (some #{c} (flatten frames))] where)) ")"))))
                            {:palette name :colors used}))))))

(defn- flipped-across [tile] (mapv #(apply str (reverse %)) tile))
(defn- flipped-down [tile] (vec (reverse tile)))

(defn- add-tile
  "[seen tile-number flips]: `seen` is {drawing [number flips]}, with each tile in all four ways it can be drawn."
  [seen tile flips?]
  (if-let [[n flips] (seen tile)]
    [seen n flips]
    (let [n (count (distinct (map first (vals seen))))
          ways (if flips?
                 [[(flipped-down (flipped-across tile)) 0xC0] [(flipped-down tile) 0x80] [(flipped-across tile) 0x40] [tile 0]]
                 [[tile 0]])]
      [(reduce (fn [seen [drawing flips]] (assoc seen drawing [n flips])) seen ways) n 0])))

(defn characters
  "Read animated characters (see the namespace docstring). `{:flips? false}` stores
  mirror images as tiles of their own, for a game that doesn't look at :flips."
  ([wanted] (characters wanted {}))
  ([wanted {:keys [flips?] :or {flips? true}}]
   (let [read (mapv read-character wanted)
         palettes (palettes-of read)
         draw (fn [colors pixels] (mapv (fn [row] (apply str (map #(if % (inc (.indexOf ^java.util.List colors %)) ".") row))) pixels))
         [seen done]
         (reduce
          (fn [[seen done] {:keys [name palette size frames times tags]}]
            (let [[w h] size
                  [seen frames]
                  (reduce (fn [[seen frames] [pixels time]]
                            (let [rows (draw (palettes palette) pixels)
                                  [seen tiles flips]
                                  (reduce (fn [[seen tiles flips] [r c]]
                                            (let [tile (mapv #(subs % (* 8 c) (* 8 (inc c))) (subvec rows (* 8 r) (* 8 (inc r))))
                                                  [seen n flip] (add-tile seen tile flips?)]
                                              [seen (conj tiles n) (conj flips flip)]))
                                          [seen [] []] (for [r (range h), c (range w)] [r c]))]
                              [seen (conj frames {:tiles tiles :flips flips :time time})]))
                          [seen []] (map vector frames times))]
              [seen (assoc done name {:size size :palette palette :frames frames :tags tags})]))
          [{} {}] read)]
     {:palettes palettes
      :tiles (mapv first (sort-by (comp first val) (filter (fn [[_ [_ flips]]] (zero? flips)) seen)))
      :characters done})))

(defn poses
  "A big character, whose every picture has tiles of its own, to be switched in when it's
  shown (as an MMC3 cartridge can: cartridj.mmc3/switch-tiles). Each 8x8 tile can be in
  any one of `palettes`, [[color color color] ...], which are NES color numbers as the
  game has them. `file` and `cell` are as for `characters`.

    {:size [48 48]                      ; in pixels
     :poses [{:tiles [[\"..1122..\" ...] ...]
              :sprites [{:x 8 :y 0 :tile 0 :flips 0x40 :palette 1} ...]} ...]}

  :palette is which of `palettes`, from 0. Where there's nothing to see there's no sprite.
  It's an error for a picture to need more than `:most` tiles (64, the size of the piece
  an MMC3 switches)."
  [{:keys [file cell palettes most] :or {most 64}}]
  (let [{:keys [images]} (read-frames file cell)
        where (.getName (io/file file))]
    {:size [(:width (first images)) (:height (first images))]
     :poses
     (vec
      (for [[i {:keys [width height] :as image}] (map-indexed vector images)
            :let [where (str where ", picture " (inc i))
                  colors (colors-of image where)
                  [seen sprites]
                  (reduce
                   (fn [[seen sprites] [x y]]
                     (let [pixels (mapv #(subvec % x (+ x 8)) (subvec colors y (+ y 8)))
                           used (disj (set (flatten pixels)) nil)]
                       (if (empty? used)
                         [seen sprites]
                         (let [p (or (first (keep-indexed (fn [i p] (when (every? (set p) used) i)) palettes))
                                     (throw (ex-info (str where ": the tile at x" x " y" y " fits none of the palettes. It has "
                                                          (str/join ", " (map #(hex (palette/rgb-palette-aseprite %)) used)))
                                                     {:x x :y y :colors used})))
                               drawn (mapv (fn [row] (apply str (map #(if % (inc (.indexOf ^java.util.List (palettes p) %)) ".") row))) pixels)
                               [seen n flips] (add-tile seen drawn true)]
                           [seen (conj sprites {:x x :y y :tile n :flips flips :palette p})]))))
                   [{} []] (for [y (range 0 height 8), x (range 0 width 8)] [x y]))
                  tiles (mapv first (sort-by (comp first val) (filter (fn [[_ [_ flips]]] (zero? flips)) seen)))]]
        (if (<= (count tiles) most)
          {:tiles tiles :sprites sprites}
          (throw (ex-info (str where " needs " (count tiles) " tiles, and there's room for " most) {:tiles (count tiles)})))))}))

(defn write-edn!
  "`characters` as an EDN file for a game to read."
  [file made]
  (io/make-parents (io/file file))
  (spit file (str ";; Written by asset-tools.animations. Change the pictures, not this.\n"
                  "{:palettes " (pr-str (:palettes made))
                  "\n :tiles [" (str/join "\n         " (map pr-str (:tiles made))) "]"
                  "\n :characters\n {" (str/join "\n  " (map (fn [[k v]] (str (pr-str k) " " (pr-str v))) (:characters made))) "}}\n")))
