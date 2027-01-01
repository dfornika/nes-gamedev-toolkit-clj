(ns shroomie.import
  "Turns the art in resources/assets (at the top of the repository, where
  aseprite-live watches it) into the data in shroomie.art:

    forest.aseprite, forest.txt   the background's blocks, and what each one is
    roofs.aseprite, roofs.txt     the same for the rooftops, at night
    level.txt, climb.txt, hollow.txt, chase.txt   the maps
    mushroom.aseprite             Shroomie, and his animations
    acorn, beetle, bee, fungus, key, bat, bed.aseprite
    raccoon.aseprite              the raccoon, made from detailed/raccoon.aseprite
                                  (detailed/finish-raccoon.lua says how)
    squirrel.aseprite             the squirrel, from detailed/squirrel.aseprite likewise
    title.png, title.edn          the title picture, made from detailed/title.aseprite
                                  (detailed/build-title.lua says how). They go in
                                  shroomie.title-art

    clojure -T:build art

  Run it again when any of those change. What it writes is kept in the
  repository, so building the game doesn't need this. Every pixel has to be
  one of its palette's three colors already, or it says where it isn't."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [asset-tools.animations :as animations]
            [asset-tools.ase :as ase]
            [asset-tools.png :as png]
            [clojure.edn :as edn]
            [cartridj.palette :as palette]))

(def assets "../../resources/assets/")
(def output "src/cljc/shroomie/art.cljc")
(def title-output "src/cljc/shroomie/title_art.cljc")

(defn- nes-color [hex where]
  (let [rgb (mapv #(Integer/parseInt (subs hex % (+ 2 %)) 16) [0 2 4])
        n (palette/nearest rgb palette/rgb-palette-aseprite)]
    (when-not (= rgb (palette/rgb-palette-aseprite n))
      (throw (ex-info (str where ": #" hex " isn't a color in Aseprite's NES palette") {})))
    n))

(defn- about-sheet
  "forest.txt or roofs.txt: {:backdrop hex :palettes [[name [hex hex hex]] ...] :sheet [row ...]
  :solid #{char} :one-way #{char} :things #{char}}"
  [file]
  (reduce (fn [acc line]
            (let [[what & [x :as more]] (str/split (str/trim line) #"\s+")]
              (case what
                "backdrop" (assoc acc :backdrop x)
                "palette" (update acc :palettes conj [(keyword x) (vec (rest more))])
                "sheet" (update acc :sheet conj x)
                "solid" (assoc acc :solid (set x))
                "one-way" (assoc acc :one-way (set x))
                "hazard" (assoc acc :hazard (set x))
                "things" (assoc acc :things (set x))
                (throw (ex-info (str file ": what's " (pr-str what) "?") {})))))
          {:palettes [] :sheet [] :hazard #{}}
          (remove #(or (str/blank? %) (str/starts-with? % ";"))
                  (str/split-lines (slurp (str assets file))))))

(defn- cell
  "The 16x16 pixels at column `c`, row `r` of an image, as hex colors, nil where see-through."
  [{:keys [pixels]} c r where]
  (vec (for [y (range 16)]
         (vec (for [x (range 16)
                    :let [[red green blue a] (get-in pixels [(+ (* 16 r) y) (+ (* 16 c) x)])]]
                (case (int a)
                  0 nil
                  255 (format "%02X%02X%02X" red green blue)
                  (throw (ex-info (str where ": a half see-through pixel at x" x " y" y) {}))))))))

(defn- drawing
  "Pixels as rows of . 1 2 3, in the colors of `colors` (nil and the backdrop are .)."
  [pixels colors backdrop]
  (let [number (into (assoc {nil "."} backdrop ".") (map vector colors ["1" "2" "3"]))]
    (mapv #(apply str (map number %)) pixels)))

(defn- block [char pixels {:keys [palettes backdrop solid one-way hazard]}]
  (let [used (disj (set (flatten pixels)) nil backdrop)
        [name colors] (first (filter #(every? (set (second %)) used) palettes))]
    (when-not name
      (throw (ex-info (str "the block " char " fits none of the palettes: it has " (str/join " " used)) {})))
    {:palette name
     :kind (cond (solid char) :solid (one-way char) :one-way (hazard char) :hazard :else :empty)
     :pixels (drawing pixels colors backdrop)}))

(def raccoon-palette "Black, gray and white. (His scarf is the red mushroom's red.)" [0x0F 0x00 0x30])

(def squirrel-palette "Black, orange and cream." [0x0F 0x27 0x37])

(defn- lines [indent xs] (str/join (str "\n" (apply str (repeat indent \space))) (map pr-str xs)))

(defn- title
  "The title picture: {:tiles [drawing ...] :grid [960 tile numbers]}, and its :backdrop, :palettes and :block-palettes."
  []
  (let [{:keys [pixels width height]} (png/read-image (str assets "title.png"))
        {:keys [backdrop palettes block-palettes]} (edn/read-string (slurp (str assets "title.edn")))
        _ (when-not (= [256 240] [width height])
            (throw (ex-info (str "title.png is " width "x" height ", and a screen is 256x240") {})))
        rgb palette/rgb-palette-aseprite
        digits (for [p palettes] (into {(rgb backdrop) "."} (map vector (map rgb p) ["1" "2" "3"])))
        digits (vec digits)
        drawings (for [r (range 30), c (range 32)
                       :let [p (or (get-in block-palettes [(quot r 2) (quot c 2)]) 0)]]
                   (vec (for [y (range 8)]
                          (apply str (for [x (range 8)
                                           :let [[red green blue a] (get-in pixels [(+ y (* 8 r)) (+ x (* 8 c))])]]
                                       (if (zero? a)
                                         "."
                                         (or ((digits p) [red green blue])
                                             (throw (ex-info (str "title.png: the color " (format "#%02X%02X%02X" red green blue) " at x"
                                                                  (+ x (* 8 c)) " y" (+ y (* 8 r)) " isn't in its block's palette") {})))))))))
        tiles (vec (distinct drawings))
        number (zipmap tiles (range))]
    {:backdrop backdrop :palettes palettes :block-palettes (mapv #(or % 0) (apply concat block-palettes))
     :tiles tiles :grid (mapv number drawings)}))

(defn- import-title! []
  (let [{:keys [backdrop palettes block-palettes tiles grid]} (title)]
    (spit title-output
          (str "(ns shroomie.title-art\n"
               "  \"The title picture, as data.\n\n"
               "  GENERATED by shroomie.import (clojure -T:build art) from title.png and title.edn in\n"
               "  resources/assets at the top of the repository. Change those, not this.\")\n\n"
               "(def backdrop " backdrop ")\n\n(def palettes " palettes ")\n\n"
               "(def block-palettes\n  [" (str/join "\n   " (map #(str/join " " %) (partition 16 block-palettes))) "])\n\n"
               "(def grid\n  [" (str/join "\n   " (map #(str/join " " %) (partition 32 grid))) "])\n\n"
               "(def tiles\n  [" (lines 3 tiles) "])\n"))
    (println "Wrote" title-output "-" (count tiles) "tiles")))

(defn- blocks-of "Everything on the sheet `file`, by its character: see `block`." [file {:keys [sheet] :as about}]
  (let [picture (ase/read-image (str assets file))]
    (into (sorted-map)
          (for [[r row] (map-indexed vector sheet)
                [c ch] (map-indexed vector row)
                :when (not= ch \_)]
            [ch (block ch (cell picture c r (str file ", block " ch)) about)]))))

(defn- written-blocks [blocks]
  (str/join "\n   " (for [[ch {:keys [palette kind pixels]}] blocks]
                      (str (pr-str ch) " {:palette " palette " :kind " kind
                           "\n      :pixels [" (lines 16 pixels) "]}"))))

(defn import! []
  (import-title!)
  (let [{:keys [palettes backdrop things] :as about} (about-sheet "forest.txt")
        blocks (blocks-of "forest.aseprite" about)
        roofs (about-sheet "roofs.txt")
        roof-blocks (blocks-of "roofs.aseprite" roofs)
        [rows climb hollow chase] (for [file ["level.txt" "climb.txt" "hollow.txt" "chase.txt"]]
                                    (remove str/blank? (str/split-lines (slurp (str assets file)))))
        unknown (concat (remove (into (conj things \.) (keys blocks)) (set (apply concat (concat rows climb hollow))))
                        (remove (into (conj (:things roofs) \.) (keys roof-blocks)) (set (apply concat chase))))
        sprites (animations/characters
                 (for [[name palette] [[:mushroom :mushroom] [:acorn :acorn] [:beetle :beetle] [:bee :acorn] [:fungus :acorn] [:key :acorn] [:bat :bat] [:bed :bed]]]
                   {:name name :palette palette :file (str assets (clojure.core/name name) ".aseprite")}))
        ;; the sprite palettes, by number, as he finds them: see shroomie.pictures
        [red nut] (map (:palettes sprites) [:mushroom :acorn])
        raccoon (animations/poses {:file (str assets "raccoon.aseprite")
                                   :palettes [red (assoc red 1 0x11) nut raccoon-palette]})
        squirrel (animations/poses {:file (str assets "squirrel.aseprite")
                                    :palettes [red (assoc red 1 0x11) nut squirrel-palette]})
        numbers (fn [colors where] (mapv #(nes-color % where) colors))]
    (when (seq unknown)
      (throw (ex-info (str "A map has characters that aren't in forest.txt, or for chase.txt, roofs.txt: " (str/join " " unknown)) {})))
    (spit output
          (str "(ns shroomie.art\n"
               "  \"Shroomie's art and map, as data.\n\n"
               "  GENERATED by shroomie.import (clojure -T:build art) from the files in\n"
               "  resources/assets at the top of the repository. Change those, not this.\")\n\n"
               "(def backdrop " (nes-color backdrop "forest.txt") ")\n\n"
               "(def background-palettes\n  ["
               (lines 3 (for [[n colors] palettes] [n (numbers colors "forest.txt")])) "])\n\n"
               "(def sprite-palettes\n  {" (str/join "\n   " (for [[n colors] (:palettes sprites)] (str n " " colors))) "})\n\n"
               "(def blocks\n  \"The 16x16 blocks, by their character in the map.\"\n  {"
               (written-blocks blocks)
               "})\n\n"
               "(def roofs-backdrop " (nes-color (:backdrop roofs) "roofs.txt") ")\n\n"
               "(def roofs-palettes\n  ["
               (lines 3 (for [[n colors] (:palettes roofs)] [n (numbers colors "roofs.txt")])) "])\n\n"
               "(def roofs-blocks\n  \"The blocks of the fourth map.\"\n  {"
               (written-blocks roof-blocks)
               "})\n\n"
               "(def rows\n  \"The map: P is where Shroomie starts, * an acorn, % a beetle, & a bee, C the later start,\n  R the raccoon, ^ springy fungus, . nothing.\"\n  [" (lines 3 rows) "])\n\n"
               "(def climb-rows\n  \"The second map, up the great tree. (C: later starts, as many as you like.)\"\n  [" (lines 3 climb) "])\n\n"
               "(def hollow-rows\n  \"The third map, down inside it: a room is 15 rows. (!: its key.)\"\n  [" (lines 3 hollow) "])\n\n"
               "(def chase-rows\n  \"The fourth map, over the rooftops. (& a bat, C: later starts, R: where the squirrel stops, @ where he leaves the bed.)\"\n  [" (lines 3 chase) "])\n\n"
               "(def sprite-tiles\n  [" (lines 3 (:tiles sprites)) "])\n\n"
               "(def characters\n  \"As asset-tools.animations gives them: each picture's tiles, and which are flipped.\"\n  {"
               (str/join "\n\n   " (for [[n {:keys [tags frames]}] (:characters sprites)]
                                     (str n " {:tags " (pr-str tags) "\n    :frames [" (lines 13 frames) "]}")))
               "})\n\n"
               "(def raccoon-palette " raccoon-palette ")\n\n"
               "(def squirrel-palette " squirrel-palette ")\n\n"
               (str/join "\n\n" (for [[name who] [["raccoon" raccoon] ["squirrel" squirrel]]] (str
               "(def " name "\n  \"As asset-tools.animations/poses gives him: a picture's tiles, and the sprites that make it.\"\n  ["
               (str/join "\n\n   " (for [{:keys [tiles sprites]} (:poses who)]
                                     (str "{:tiles [" (lines 12 tiles) "]\n    :sprites ["
                                          (lines 14 (for [{:keys [x y tile flips palette]} sprites] [x y tile flips palette])) "]}")))
               "])\n")))))
    (println "Wrote" output "-" (count blocks) "blocks," (count (:tiles sprites)) "sprite tiles, a map" (count (first rows)) "blocks wide, and a raccoon of"
             (str/join " " (map (comp count :sprites) (:poses raccoon))) "sprites, and a squirrel of" (str/join " " (map (comp count :sprites) (:poses squirrel))))))
