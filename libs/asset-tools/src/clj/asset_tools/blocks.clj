(ns asset-tools.blocks
  "A sheet of background blocks, and maps drawn with them as text. JVM only: it runs when you
  prepare a game's art, and gives data that the game is built from.

  A sheet is a picture (an Aseprite file or a PNG) with a grid of 16x16 blocks, and a text file
  that says what they are: a character for each, the one it has in the maps.

    ; lines that start with ; are notes
    backdrop 386D00
    palette ground 49AA10 C37100 794100
    palette stone  000000 797979 B2B2B2
    sheet [=]#
    sheet t_w^
    solid [=]#
    one-way t
    hazard ^
    things P*

    backdrop   the color behind everything
    palette    a name, and colors 1, 2 and 3. As many lines as there are palettes, in the game's order
    sheet      the blocks of a row of the picture, left to right. _ isn't used (or is left for later)
    solid, one-way, ladder, hazard ...   the blocks that are of that kind, any of
               cartridj.screen/kinds. The rest are :empty
    things     characters in the maps that aren't blocks: where the player starts, enemies

  Colors are as Aseprite shows them, and have to be in its NES palette.

    (read-blocks \"forest.txt\" \"forest.aseprite\")

  gives

    {:backdrop 10
     :palettes [[:ground [41 23 8]] [:stone [15 0 16]]]       ; NES colors
     :blocks   {\\# {:palette :stone :kind :solid
                    :pixels [\"1222222222222221\" ...]} ...}   ; 16 strings: . is the backdrop
     :things   #{\\P \\*}}

  Each block goes in the first palette that has all its colors. Nothing is repainted: what
  doesn't fit is an error, with everything that's wrong in it.

  (To cut up something big that was drawn freehand, see asset-tools.pictures; and for
  drawings with names, asset-tools.sheets.)"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [asset-tools.pictures :as pictures]
            [cartridj.palette :as palette]
            [cartridj.screen :as screen]))

(def ^:private kinds
  "{\"solid\" :solid ...}: those that can be asked for."
  (into {} (for [k (keys screen/kinds) :when (not (#{:empty :ladder-top} k))] [(name k) k])))

(defn- file-name [file] (.getName (io/file file)))

(defn- complain! [file problems]
  (when (seq problems)
    (throw (ex-info (str (file-name file) ":\n  " (str/join "\n  " problems)) {:problems (vec problems)}))))

(defn- text-lines [file] (remove str/blank? (str/split-lines (slurp (io/file file)))))

(defn- rgb-of "\"386D00\" as [r g b], or nil." [hex]
  (when (re-matches #"[0-9A-Fa-f]{6}" (str hex))
    (mapv #(Integer/parseInt (subs hex % (+ 2 %)) 16) [0 2 4])))

(defn- hex [[r g b]] (format "%02X%02X%02X" r g b))

(defn- nes-number "The NES color that's exactly this, or nil." [rgb]
  (let [n (palette/nearest rgb palette/rgb-palette-aseprite)]
    (when (= rgb (palette/rgb-palette-aseprite n)) n)))

(defn- read-about
  "The text file: {:backdrop [r g b] :palettes [[name [rgb rgb rgb]] ...] :sheet [row ...] :kinds {char kind} :things #{char}}"
  [file]
  (let [stop #(complain! file [(apply str %&)])
        color (fn [x]
                (let [rgb (or (rgb-of x) (stop (pr-str x) " isn't a color, like 386D00"))]
                  (when-not (nes-number rgb)
                    (stop x " isn't in Aseprite's NES palette. The nearest is "
                          (hex (palette/rgb-palette-aseprite (palette/nearest rgb palette/rgb-palette-aseprite)))))
                  rgb))
        about (reduce (fn [acc line]
                        (let [[what x & more :as words] (str/split (str/trim line) #"\s+")
                              wanted (if (= what "palette") 5 2)]
                          (when-not (or (kinds what) (#{"backdrop" "palette" "sheet" "things"} what))
                            (stop "what's " (pr-str what) "? There are: backdrop, palette, sheet, things, " (str/join ", " (sort (keys kinds)))))
                          (when-not (= wanted (count words))
                            (stop (pr-str line) (if (= what "palette") ": a palette is a name and three colors" " should be two words")))
                          (case what
                            "backdrop" (assoc acc :backdrop (color x))
                            "palette" (update acc :palettes conj [(keyword x) (mapv color more)])
                            "sheet" (update acc :sheet conj x)
                            "things" (update acc :things into x)
                            (update acc :kinds into (for [ch x] [ch (kinds what)])))))
                      {:palettes [] :sheet [] :kinds {} :things #{}}
                      (remove #(str/starts-with? (str/trim %) ";") (text-lines file)))
        on-sheet (remove #{\_} (apply concat (:sheet about)))]
    (complain! file
               (concat (when-not (:backdrop about) ["there's no backdrop"])
                       (for [[ch n] (sort (frequencies on-sheet)) :when (> n 1)] (str ch " is on the sheet " n " times"))
                       (for [ch (sort (keys (:kinds about))) :when (not (some #{ch} on-sheet))]
                         (str ch " is " (name ((:kinds about) ch)) ", and isn't on the sheet"))
                       (for [ch (sort (:things about)) :when (some #{ch} on-sheet)] (str ch " is a thing, and on the sheet too"))))
    about))

(defn- read-block
  "One block of a picture as {:palette :kind :pixels}, or {:problem text}."
  [{:keys [pixels width height]} [c r] ch {:keys [backdrop palettes kinds]}]
  (let [x0 (* 16 c), y0 (* 16 r)]
    (if (or (> (+ x0 16) width) (> (+ y0 16) height))
      {:problem (str "the picture is " width "x" height ", and ends before it")}
      (let [cell (for [y (range y0 (+ y0 16))] (subvec (pixels y) x0 (+ x0 16)))
            half (first (for [[y row] (map-indexed vector cell), [x [_ _ _ a]] (map-indexed vector row) :when (not (#{0 255} a))] [x y]))
            colors (for [row cell] (for [[r g b a] row] (let [rgb [r g b]] (when-not (or (zero? a) (= rgb backdrop)) rgb))))
            used (disj (set (apply concat colors)) nil)
            [name three] (first (filter #(every? (set (second %)) used) palettes))]
        (cond
          half {:problem (str "a half see-through pixel at x" (first half) " y" (second half))}
          (nil? name) {:problem (str "it fits none of the palettes, with " (str/join " " (sort (map hex used))))}
          :else {:palette name
                 :kind (kinds ch :empty)
                 :pixels (let [number (into {nil "."} (map vector three ["1" "2" "3"]))]
                           (mapv #(apply str (map number %)) colors))})))))

(defn read-blocks
  "The blocks of `picture-file`, which `about-file` describes. See the namespace docstring."
  [about-file picture-file]
  (let [{:keys [backdrop palettes sheet things] :as about} (read-about about-file)
        picture (pictures/read-image picture-file)
        blocks (into (sorted-map)
                     (for [[r row] (map-indexed vector sheet), [c ch] (map-indexed vector row) :when (not= ch \_)]
                       [ch (read-block picture [c r] ch about)]))]
    (complain! picture-file (for [[ch {:keys [problem]}] blocks :when problem] (str "block " ch ": " problem)))
    {:backdrop (nes-number backdrop)
     :palettes (vec (for [[n colors] palettes] [n (mapv nes-number colors)]))
     :blocks blocks
     :things things}))

(defn read-map
  "A map drawn as text, a character for each block: its rows. All of them have to be
  as long as each other, and every character one of `blocks`' (from `read-blocks`) blocks or things, or . for nothing."
  [file {:keys [blocks things]}]
  (let [rows (vec (text-lines file))
        known (into (conj (set things) \.) (keys blocks))]
    (complain! file
               (concat (for [[i row] (map-indexed vector rows) :when (not= (count row) (count (first rows)))]
                         (str "row " (inc i) " is " (count row) " blocks long, and the first is " (count (first rows))))
                       (for [[i row] (map-indexed vector rows), ch (distinct (remove known row))]
                         (str "row " (inc i) ", column " (inc (str/index-of row ch)) ": " ch " isn't a block or a thing"))))
    rows))
