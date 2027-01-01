(ns asset-tools.convert
  "Turning any pixel art into a first draft in the NES's colors. JVM only.

  The other importers (asset-tools.sheets, .pictures, .sprites) are strict: every
  pixel has to be a color of the palette already, and nothing is repainted
  behind your back. Art that was drawn for something else breaks that
  everywhere. This is the step before them, which does repaint:

    original -> convert -> a PNG in NES colors -> your clean-up in an editor
             -> asset-tools.sheets or .pictures -> tiles

  - A pixel less than half opaque is see-through: the backdrop shows there.
  - The picture is cut into 16x16 blocks, from its top left corner, because a
    background's palettes are chosen per block. Crop with `:region` so that the
    blocks fall where you want them.
  - It picks a few colors that suit the whole picture (`:max-colors`), so that
    the same cream isn't cream here and pink there. Then it looks for the
    palettes (up to `:max-palettes`, four at most) of three colors that together
    change the picture least, and which each block should use. Neighbors are kept
    alike, so that a wall doesn't change color where one block ends and the next
    begins. Palettes the game already has can be given as `:palettes`: they're
    kept as they are, and only the slots left over are looked for.
  - Each pixel becomes the closest of its block's three colors and the
    backdrop. How close is measured in Oklab, where distance is about how
    different colors look, not in RGB. There's no dithering.
  - The NES has hardly any muted colors: matched as they are, soft browns come
    out gray. So before matching, colors are made more vivid (`:vivid`), and
    the picture's darkest and lightest are stretched to black and white
    (`:stretch?`), which also lets dark outlines be the backdrop's black.
  - Where that picks a color you don't want, say which you do: `:choices`.
  - `:scale` makes the picture smaller before any of that (asset-tools.scale).
    Half the size is a quarter of the tiles.
  - A background has room for 256 different tiles, so tiles that look nearly
    alike can be made the same (asset-tools.merge). `:merge` is how different
    they may look: 0.05 is hard to see, 0.1 costs some detail, 0.2 is rough.
    `:max-tiles` is how many you want, whatever that takes. With both, `:merge`
    is the limit, and it says so if that leaves too many.

  The blocks that lost the most are listed worst first, since those are where
  cleaning up by hand is worth it.

  From the command line, in libs/asset-tools:

    clojure -X:convert :in '\"house.png\"' :out '\"target/convert/house\"' \\
                       :region '[0 224 128 208]' :backdrop :black

  writes house.png (to clean up), house.edn (the palettes, and each block's)
  and house-compare.png (before, after, and which palette each block has)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [cartridj.palette :as palette]
            [asset-tools.animations :as animations]
            [asset-tools.merge :as merge]
            [asset-tools.pictures :as pictures]
            [asset-tools.scale :as scale])
  (:import [java.awt Color Font Graphics2D]
           [java.awt.image BufferedImage]
           [javax.imageio ImageIO]))

(def ^:private table palette/rgb-palette-aseprite)

(defn- oklab
  "[r g b] (0 to 255) as [lightness a b]: https://bottosson.github.io/posts/oklab/"
  [rgb]
  (let [[r g b] (map (fn [v] (let [v (/ v 255.0)]
                               (if (<= v 0.04045) (/ v 12.92) (Math/pow (/ (+ v 0.055) 1.055) 2.4))))
                     rgb)
        l (Math/cbrt (+ (* 0.4122214708 r) (* 0.5363325363 g) (* 0.0514459929 b)))
        m (Math/cbrt (+ (* 0.2119034982 r) (* 0.6806995451 g) (* 0.1073969566 b)))
        s (Math/cbrt (+ (* 0.0883024619 r) (* 0.2817188376 g) (* 0.6299787005 b)))]
    [(+ (* 0.2104542553 l) (* 0.7936177850 m) (* -0.0040720468 s))
     (+ (* 1.9779984951 l) (* -2.4285922050 m) (* 0.4505937099 s))
     (+ (* 0.0259040371 l) (* 0.7827717662 m) (* -0.8086757660 s))]))

(def ^:private nes-colors
  "The color numbers to choose from: one for each color that looks different, and
  $0F for black. Not $3D, which is nearly $10 but differs from one TV or emulator to the next."
  (->> (range 64)
       (remove #{0x3D})
       (remove #(and (= [0 0 0] (table %)) (not= % 0x0F)))
       (reduce (fn [acc n] (if (some #(= (table %) (table n)) acc) acc (conj acc n))) [])))

(def ^:private nes-lab (into {} (map (juxt identity (comp oklab table))) (range 64)))

(defn- distance
  "How different a color [lightness a b] looks from a NES color, squared."
  [lab n]
  (let [[l a b] lab, [l2 a2 b2] (nes-lab n)
        dl (- (double l) (double l2)), da (- (double a) (double a2)), db (- (double b) (double b2))]
    (+ (* dl dl) (* da da) (* db db))))

(defn- cost
  "How much a block (or several), {[lightness a b] pixels}, changes when drawn in `colors`."
  [histogram colors]
  (reduce-kv (fn [sum lab n] (+ sum (* n (reduce min (map #(distance lab %) colors))))) 0.0 histogram))

(defn- targets
  "What each color of the picture should look like on the NES, {[r g b] [lightness a b]},
  from `counts`, {[r g b] pixels}: see the namespace docstring for `vivid`,
  `stretch?` and `choices`."
  [counts vivid stretch? choices]
  (let [labs (into {} (map (juxt identity oklab)) (keys counts))
        ;; a color on fewer pixels than one in 200 doesn't decide the darkest or the lightest
        enough (/ (reduce + 0 (vals counts)) 200)
        common (sort (for [[rgb n] counts :when (>= n enough)] (first (labs rgb))))
        [low high] (if (and stretch? (seq common) (> (- (last common) (first common)) 0.2))
                     [(first common) (last common)]
                     [0.0 1.0])]
    (into {} (for [[rgb [l a b]] labs]
               [rgb (if-let [c (choices rgb)]
                      (nes-lab c)
                      [(-> (/ (- l low) (- high low)) (max 0.0) (min 1.0)) (* vivid a) (* vivid b)])]))))

(defn- parse-choices
  "{\"#2b2b45\" :black} as {[43 43 69] 0x0F}."
  [choices]
  (into {} (for [[k c] choices]
             (let [[_ & digits] (or (re-matches #"#?(\p{XDigit}{2})(\p{XDigit}{2})(\p{XDigit}{2})" (str k))
                                    (throw (ex-info (str "In :choices, a color of the picture is like \"#2b2b45\", not " (pr-str k)) {})))]
               [(mapv #(Integer/parseInt % 16) digits) (palette/color c)]))))

(defn- with
  "A palette's colors, and the backdrop's, if that's one to draw with (not nil)."
  [backdrop colors]
  (if backdrop (conj colors backdrop) colors))

(defn- best-colors
  "The colors that suit `histogram`, together with the backdrop: starting
  from `start`, swaps one at a time for a better one of `from` until none is."
  [histogram backdrop start from]
  (loop [colors start, now (cost histogram (with backdrop start))]
    (let [[better swapped] (apply min-key first
                                  (for [i (range (count start)), n from
                                        :let [c (assoc colors i n)]]
                                    [(cost histogram (with backdrop c)) c]))]
      (if (< better (- now 1e-9)) (recur swapped better) colors))))

(defn- grown
  "`n` colors of `from` for `histogram`, from nothing: the best one, then the
  best with that, and so on, and then swaps."
  [histogram backdrop n from]
  (let [colors (reduce (fn [colors _]
                         (conj colors (apply min-key #(cost histogram (with backdrop (conj colors %))) from)))
                       [] (range n))]
    (best-colors histogram backdrop colors from)))

(defn- choose
  "The number of the palette that changes a block least (the first of equals)."
  [histogram backdrop palettes]
  (first (apply min-key second (reverse (map-indexed (fn [i p] [i (cost histogram (with backdrop p))]) palettes)))))

(defn- settle
  "Give each block its best palette, then each palette (but the first `kept`)
  the best colors for its blocks, and again until nothing changes."
  [blocks backdrop palettes kept from]
  (loop [palettes palettes, tries 20]
    (let [by-palette (group-by #(choose % backdrop palettes) blocks)
          new (vec (map-indexed (fn [i p]
                                  (if (or (< i kept) (not (by-palette i)))
                                    p
                                    (best-colors (apply merge-with + (by-palette i)) backdrop p from)))
                                palettes))]
      (if (or (= new palettes) (zero? tries)) new (recur new (dec tries))))))

(defn- brightness [n] (first (nes-lab n)))

(defn- total [blocks backdrop palettes]
  (reduce + (map (fn [h] (reduce min (map #(cost h (with backdrop %)) palettes))) blocks)))

(defn find-palettes
  "Up to `most` palettes for `blocks` ([{[lightness a b] pixels}]), the `given`
  ones first, the others with colors out of `from`. They're added one at a time, each grown from one of the blocks that
  the others suit least: whichever of those helps the whole picture most."
  [blocks backdrop given most from]
  (let [kept (count given)
        settled (fn [palettes seed] (settle blocks backdrop (conj palettes (grown seed backdrop 3 from)) kept from))]
    (loop [palettes (vec given)]
      (let [now (when (seq palettes) (total blocks backdrop palettes))
            seeds (cond
                    (empty? blocks) nil
                    (empty? palettes) [(apply merge-with + blocks)]
                    :else (->> (distinct blocks)
                               (sort-by (fn [h] (- (reduce min (map #(cost h (with backdrop %)) palettes)))))
                               (take 12)))
            more (when (and (seq seeds) (< (count palettes) most))
                   (apply min-key #(total blocks backdrop %) (map #(settled palettes %) seeds)))]
        (if (and more (or (nil? now) (< (total blocks backdrop more) (- now 1e-9))))
          (recur more)
          (into (vec given) (map #(vec (sort-by brightness %))) (drop kept palettes)))))))

(def ^:private seam
  "How much a change of color between two blocks matters, against the colors being right."
  0.5)

(defn- assign
  "The palette of each block, {[column row] number}: the one that changes it
  least, but with a color that runs on from one block into the next staying the
  same, where that costs little. (Otherwise a wall changes color halfway.)"
  [drawn backdrop palettes]
  (let [everything (mapv #(with backdrop %) palettes)
        shown (memoize (fn [lab p] (apply min-key #(distance lab %) (everything p))))
        apart (memoize (fn [lab p q] (distance (nes-lab (shown lab p)) (shown lab q))))
        costs (into {} (for [[at h] drawn] [at (mapv #(cost h %) everything)]))
        next-to (into {} (for [[[c r] h] drawn]
                           [[c r] (for [at [[(dec c) r] [(inc c) r] [c (dec r)] [c (inc r)]]
                                        :let [other (drawn at)] :when other]
                                    [at (for [[lab n] h :let [m (other lab)] :when m] [lab (min n m)])])]))
        better (fn [chosen at]
                 (let [price (fn [p] (+ (get-in costs [at p])
                                        (* seam (reduce + (for [[other shared] (next-to at), [lab n] shared]
                                                            (* n (apart lab p (chosen other))))))))]
                   (apply min-key price (cons (chosen at) (range (count palettes))))))]
    (loop [chosen (update-vals drawn #(choose % backdrop palettes)), tries 10]
      (let [new (reduce (fn [chosen at] (assoc chosen at (better chosen at))) chosen (sort (keys drawn)))]
        (if (or (= new chosen) (zero? tries)) new (recur new (dec tries)))))))

(defn- crop [{:keys [width height] :as image} [x y w h :as region]]
  (if-not region
    image
    (do (when-not (and (<= 0 x (+ x w) width) (<= 0 y (+ y h) height) (pos? w) (pos? h))
          (throw (ex-info (str "The region " (pr-str region) " isn't in the picture, which is " width "x" height) {})))
        {:width w :height h
         :pixels (mapv #(subvec % x (+ x w)) (subvec (:pixels image) y (+ y h)))})))

(defn- whole-blocks
  "The image made up to whole blocks, with see-through pixels on the right and at the bottom."
  [{:keys [width height pixels]} block]
  (let [up (fn [n] (* block (quot (+ n (dec block)) block)))
        w (up width), h (up height), clear [0 0 0 0]]
    {:width w :height h
     :pixels (into (mapv #(into % (repeat (- w width) clear)) pixels)
                   (repeat (- h height) (vec (repeat w clear))))}))

(defn- merged
  "`made` (as from `convert`) with its nearly alike tiles made the same."
  [{:keys [size block backdrop palettes block-palettes colors] :as made} limit max-tiles]
  (let [[cols rows] size
        each (quot block 8)                ; tiles along a block
        palette-at (fn [tx ty] (get-in block-palettes [(quot ty each) (quot tx each)]))
        ;; as the PPU sees it: which of the palette's colors, whatever they are
        digits (fn [tx ty]
                 (let [p (get palettes (palette-at tx ty))]
                   (vec (for [y (range 8), x (range 8)
                              :let [c (get-in colors [(+ y (* 8 ty)) (+ x (* 8 tx))])]]
                          (if (or (nil? c) (= c backdrop)) 0 (inc (.indexOf ^java.util.List p c)))))))
        placed (into {} (for [ty (range (* each rows)), tx (range (* each cols))] [[tx ty] (digits tx ty)]))
        tiles (vec (distinct (map placed (sort (keys placed)))))
        number (zipmap tiles (range))
        uses (reduce (fn [uses [[tx ty] t]]
                       (if-let [p (palette-at tx ty)] (update-in uses [(number t) p] (fnil inc 0)) uses))
                     (vec (repeat (count tiles) {}))
                     placed)
        color (fn [p digit] (if (zero? digit) backdrop (get-in palettes [p (dec digit)])))
        {:keys [becomes furthest] left :tiles}
        (if (or limit max-tiles)
          (merge/fewer tiles uses (fn [p a b] (distance (nes-lab (color p a)) (color p b)))
                       {:limit limit :max-tiles max-tiles})
          {:becomes (vec (range (count tiles))) :tiles (count tiles) :furthest 0.0})]
    (assoc made
           :tiles left
           :tiles-before (count tiles)
           :furthest furthest
           :colors (vec (for [[y row] (map-indexed vector colors)]
                          (vec (for [[x c] (map-indexed vector row)
                                     :let [tx (quot x 8), ty (quot y 8), n (number (placed [tx ty])), m (becomes n)]]
                                 (if (= n m)
                                   c
                                   (let [d (get-in tiles [m (+ (* 8 (mod y 8)) (mod x 8))])]
                                     ;; see-through and the backdrop are the same to the NES, but not in an editor
                                     (if (zero? d) (when c backdrop) (color (palette-at tx ty) d)))))))))))

(defn convert
  "Convert an image (as from asset-tools.pictures/read-image). Options:

    :region        [x y width height], the part to use (default: all of it)
    :scale         how much smaller to make that first, like 0.5 (default 1)
    :scale-by      :average or :common: see asset-tools.scale (default :common)
    :backdrop      the game's backdrop color (default :black)
    :block         how big a piece has a palette of its own: 16, as in a background (the default),
                   or 8, as sprites can
    :palettes      palettes to use as they are, [[c1 c2 c3] ...]
    :max-palettes  how many, counting those (default 4)
    :max-colors    how many different colors, besides the backdrop, to look for in all (default 8)
    :vivid         how much more colorful to make the picture first (default 1.6; 1 is as it is)
    :stretch?      stretch its darkest and lightest to black and white (default true)
    :choices       {\"#rrggbb\" color}, for a color of the picture that should be this NES color
    :solid?        never use the backdrop for a pixel that isn't see-through, as for sprites, which
                   may be in front of anything (default false)
    :merge         how different tiles may look and still be made the same, 0 to 1 (default: not at all)
    :max-tiles     how many different tiles to get down to (default: however many there are)

  Returns
    :size            [columns rows], in blocks
    :block           as given
    :backdrop        its number
    :palettes        [[c1 c2 c3] ...], color numbers
    :block-palettes  a row at a time, the palette of each block (nil for an empty one)
    :colors          rows of color numbers, nil where it's see-through
    :tiles           how many different 8x8 tiles it takes
    :tiles-before    how many it took before nearly alike ones were made the same
    :furthest        how far off the tile that changed most by that is, 0 to about 1
    :worst           [{:at [column row] :change c} ...], the blocks that changed, most first:
                     c is how far off an average pixel is from what was
                     looked for, 0 to about 1 (black for white)
    :original        the image that was converted, cropped, scaled and made up to whole blocks"
  [image {:keys [region backdrop block solid? palettes max-palettes max-colors vivid stretch? choices max-tiles scale-by]
           factor :scale, limit :merge
           :or {factor 1 block 16 scale-by :common max-colors 8 backdrop :black max-palettes 4 vivid 1.6 stretch? true}}]
  (when-not (#{8 16} block)
    (throw (ex-info (str ":block is 16, or 8 for sprites, not " (pr-str block)) {})))
  (when-not (<= 1 max-palettes 4)
    (throw (ex-info (str "There are four palettes, so :max-palettes is 1 to 4, not " max-palettes) {})))
  (when (> (count palettes) max-palettes)
    (throw (ex-info (str (count palettes) " palettes given, and :max-palettes is " max-palettes) {})))
  (when-not (or (nil? limit) (and (number? limit) (<= 0 limit 1)))
    (throw (ex-info (str ":merge is a number from 0 to 1, not " (pr-str limit)) {})))
  (when-not (or (nil? max-tiles) (pos-int? max-tiles))
    (throw (ex-info (str ":max-tiles is a whole number, 1 or more, not " (pr-str max-tiles)) {})))
  (doseq [p palettes :when (not= 3 (count p))]
    (throw (ex-info (str "A palette is three colors, not " (pr-str p)) {})))
  (let [{:keys [width height pixels] :as image} (whole-blocks (scale/scaled (crop image region) factor scale-by) block)
        shows (palette/color backdrop)
        backdrop (when-not solid? shows)
        given (mapv #(mapv palette/color %) palettes)
        cols (quot width block), rows (quot height block)
        solid (fn [[r g b a]] (when (>= a 128) [r g b]))
        looks (targets (frequencies (keep solid (apply concat pixels))) vivid stretch? (parse-choices choices))
        histogram (into {} (for [r (range rows), c (range cols)]
                             [[c r] (frequencies (keep (comp looks solid)
                                                       (for [y (range block), x (range block)]
                                                         (get-in pixels [(+ y (* block r)) (+ x (* block c))]))))]))
        drawn (into (sorted-map) (filter (comp seq val)) histogram)
        blocks (vec (vals drawn))
        all-colors (vec (distinct (concat (apply concat given)
                                          (when (seq blocks)
                                            (grown (apply merge-with + blocks) backdrop max-colors nes-colors)))))
        palettes (find-palettes blocks backdrop given max-palettes all-colors)
        chosen (assign drawn backdrop palettes)
        nearest (memoize (fn [rgb p] (apply min-key #(distance (looks rgb) %) (with backdrop (palettes p)))))
        colors (vec (for [y (range height)]
                      (vec (for [x (range width)]
                             (when-let [rgb (solid (get-in pixels [y x]))]
                               (nearest rgb (chosen [(quot x block) (quot y block)])))))))]
    (merged
    {:size [cols rows]
     :block block
     :backdrop backdrop
     :palettes palettes
     :block-palettes (vec (for [r (range rows)] (vec (for [c (range cols)] (chosen [c r])))))
     :colors colors
     :worst (->> (for [[at h] drawn]
                   {:at at :change (Math/sqrt (/ (cost h (with backdrop (palettes (chosen at)))) (reduce + (vals h))))})
                 (filter #(> (:change %) 1e-6))
                 (sort-by (comp - :change))
                 vec)
     :original image}
     limit max-tiles)))

(defn- argb [[r g b]] (unchecked-int (bit-or 0xFF000000 (bit-shift-left r 16) (bit-shift-left g 8) b)))

(defn write-png!
  "The converted picture as a PNG in exactly the NES colors that the importers
  want, see-through where it was: the one to clean up in an editor."
  [file {:keys [colors]}]
  (let [image (BufferedImage. (count (first colors)) (count colors) BufferedImage/TYPE_INT_ARGB)]
    (doseq [[y row] (map-indexed vector colors), [x c] (map-indexed vector row) :when c]
      (.setRGB image x y (argb (table c))))
    (io/make-parents file)
    (ImageIO/write image "png" (io/file file))))

(def ^:private marks [[230 60 60] [60 140 240] [60 180 90] [240 170 40]])

(defn write-comparison!
  "Before, after, and which palette each block has, side by side and four
  times the size, with the palettes' colors underneath."
  [file {:keys [size block colors original backdrop palettes block-palettes]}]
  (let [scale 4, gap 16, top 28
        [cols rows] size
        w (* block scale cols), h (* block scale rows)
        width (max 640 (+ (* 3 w) (* 4 gap)))
        image (BufferedImage. width (+ top h 80) BufferedImage/TYPE_INT_RGB)
        ^Graphics2D pen (.createGraphics image)
        color! (fn [[r g b]] (.setColor pen (Color. (int r) (int g) (int b))))
        box! (fn [x y w h] (.fillRect pen (int x) (int y) (int w) (int h)))
        text! (fn [s x y] (.drawString pen (str s) (int x) (int y)))
        left (fn [i] (+ gap (* i (+ w gap))))
        panel! (fn [i title at]
                 (color! [235 235 235])
                 (text! title (left i) 19)
                 (color! (table backdrop))
                 (box! (left i) top w h)
                 (doseq [y (range (* block rows)), x (range (* block cols))]
                   (when-let [rgb (at x y)]
                     (color! rgb)
                     (box! (+ (left i) (* scale x)) (+ top (* scale y)) scale scale))))
        converted (fn [x y] (some-> (get-in colors [y x]) table))]
    (color! [48 48 52])
    (box! 0 0 width (.getHeight image))
    (.setFont pen (Font. "SansSerif" Font/PLAIN 14))
    (panel! 0 "Before" (fn [x y] (let [[r g b a] (get-in original [:pixels y x])
                                       under (table backdrop)]
                                   (mapv (fn [c u] (quot (+ (* a c) (* (- 255 a) u)) 255)) [r g b] under))))
    (panel! 1 "After" converted)
    (panel! 2 "Palette of each block" converted)
    (doseq [r (range rows), c (range cols)
            :let [p (get-in block-palettes [r c])] :when p
            :let [[red green blue] (marks p), x (+ (left 2) (* block scale c)), y (+ top (* block scale r))]]
      (.setColor pen (Color. (int red) (int green) (int blue) (int 90)))
      (box! x y (* block scale) (* block scale))
      (color! (marks p))
      (.drawRect pen x y (dec (* block scale)) (dec (* block scale))))
    (doseq [[i p] (map-indexed vector palettes)
            :let [x (+ gap (* i 150)), y (+ top h 20)]]
      (color! (marks i))
      (box! x y 14 32)
      (doseq [[j c] (map-indexed vector (cons backdrop p))]
        (color! (table c))
        (box! (+ x 18 (* j 28)) y 28 32)
        (color! [200 200 200])
        (text! (format "%02X" c) (+ x 23 (* j 28)) (+ y 47))))
    (.dispose pen)
    (io/make-parents file)
    (ImageIO/write image "png" (io/file file))))

(defn- hex [n] (format "0x%02X" n))

(defn- write-edn! [file {:keys [size backdrop palettes block-palettes tiles]}]
  (io/make-parents file)
  (spit file (str ";; GENERATED by asset-tools.convert. Name the palettes you keep, in the game's palettes.edn\n"
                  "{:size " (pr-str size) "\n :tiles " tiles "\n :backdrop " (hex backdrop)
                  "\n :palettes\n [" (str/join "\n  " (map #(str "[" (str/join " " (map hex %)) "]") palettes)) "]"
                  "\n :block-palettes\n [" (str/join "\n  " (map pr-str block-palettes)) "]}\n")))

(defn- beside
  "Images of the same height, side by side."
  [images]
  {:width (reduce + (map :width images))
   :height (:height (first images))
   :pixels (apply mapv #(into [] cat %&) (map :pixels images))})

(defn convert-sprites!
  "Like `convert-file!`, for an animated character: every frame of `:in` (an Aseprite file,
  or a sheet, with its `:cell` [width height]) at once, so that a color that's gray in one
  is gray in all of them. Each 8x8 tile has its own palette, as sprites can. Give the game's
  sprite palettes as `:palettes`, and as few more as `:max-palettes` allows (by default, none).
  The backdrop is never used for a pixel that isn't see-through.

  Writes `:out`.png, the frames side by side, for asset-tools.animations/poses (or to clean
  up first); and `:out`-compare.png."
  [{:keys [in out cell palettes max-palettes] factor :scale :or {factor 1} :as options}]
  (when-not (and in out)
    (throw (ex-info "Say what to convert, :in, and where to write it, :out (without .png)" {})))
  (let [small (mapv #(scale/scaled % factor (:scale-by options :average)) (:images (animations/read-frames in cell)))
        {:keys [width height]} (first small)
        _ (when-not (and (zero? (mod width 8)) (zero? (mod height 8)))
            (throw (ex-info (str in "'s frames would be " width "x" height ": a sprite's sides are multiples of 8") {})))
        given (when (seq palettes) {:max-palettes (or max-palettes (count palettes))})
        options (dissoc (merge {:vivid 1 :stretch? false} options given {:block 8 :solid? true})
                        :scale :region :merge :max-tiles)
        made (assoc (convert (beside small) options) :backdrop (palette/color (:backdrop options :black)))]
    (write-png! (str out ".png") made)
    (write-comparison! (str out "-compare.png") made)
    (println (str (count small) " frames of " width "x" height ", " (:tiles made) " different tiles, "
                  (count (:palettes made)) " palettes: wrote " out ".png and -compare.png"))))

(defn convert-file!
  "Convert the picture `:in` (a .png, .ase or .aseprite), writing `:out`.png,
  `:out`.edn and `:out`-compare.png. The other options are `convert`'s. The
  original is only read."
  [{:keys [in out] :as options}]
  (when-not (and in out)
    (throw (ex-info "Say what to convert, :in, and where to write it, :out (without .png)" {})))
  (when (= (.getCanonicalFile (io/file in)) (.getCanonicalFile (io/file (str out ".png"))))
    (throw (ex-info (str ":out would write over the original, " in) {})))
  (let [{:keys [size palettes tiles tiles-before furthest worst] :as made} (convert (pictures/read-image in) options)]
    (write-png! (str out ".png") made)
    (write-edn! (str out ".edn") made)
    (write-comparison! (str out "-compare.png") made)
    (println (str (first size) "x" (second size) " blocks, " tiles " different tiles (a background has room for 256), "
                  (count palettes) " palettes"))
    (when (< tiles tiles-before)
      (println (format "made alike: %d tiles are now %d, the furthest off by %.2f" tiles-before tiles furthest)))
    (when (and (:max-tiles options) (> tiles (:max-tiles options)))
      (println (str "that's more than " (:max-tiles options) ": the rest differ by more than :merge allows")))
    (println "changed most, [column row]:"
             (str/join ", " (for [{:keys [at change]} (take 6 worst)] (format "%s %.2f" (pr-str at) change))))
    (println "wrote" (str out ".png, .edn and -compare.png"))))
