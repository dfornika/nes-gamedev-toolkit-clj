(ns asset-tools.blocks-test
  "Sheets of blocks, and maps, from files made here."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [asset-tools.blocks :as blocks])
  (:import [java.io File]))

(def ^:private colors {\g 0x49AA10 \b 0xC37100 \d 0x794100 \k 0x000000 \s 0x797979 \w 0xB2B2B2 \~ 0x386D00 \x 0x010203})

(defn- picture
  "A PNG of `rows` of characters, each a square 8 pixels a side: 2x2 to a block. (. is see-through, ? half so)"
  [& rows]
  (let [w (* 8 (count (first rows))), h (* 8 (count rows))
        image (java.awt.image.BufferedImage. w h java.awt.image.BufferedImage/TYPE_INT_ARGB)]
    (doseq [y (range h), x (range w) :let [ch (get-in (vec rows) [(quot y 8) (quot x 8)])] :when (not= ch \.)]
      (.setRGB image x y (unchecked-int (if (= ch \?) 0x80000000 (bit-or 0xFF000000 (colors ch))))))
    (let [file (doto (File/createTempFile "sheet" ".png") .deleteOnExit)]
      (javax.imageio.ImageIO/write image "png" file)
      file)))

(defn- text [& lines]
  (doto (File/createTempFile "about" ".txt") .deleteOnExit (spit (str/join "\n" lines))))

(def ^:private start
  ["; the forest" "" "backdrop 386D00" "palette ground 49AA10 C37100 794100" "palette stone 000000 797979 B2B2B2"])

(defn- about [& more] (apply text (concat start more)))

(def ^:private sheet (picture "ggksk." "bd.w.~"
                              "..ww~~" "..ww~~"))

(deftest a-sheet
  (let [{:keys [backdrop palettes blocks things]}
        (blocks/read-blocks (about "sheet =#t" "sheet _^." "solid =#" "one-way t" "hazard ^" "things P*") sheet)]
    (is (= 10 backdrop))
    (is (= [[:ground [26 23 7]] [:stone [15 0 16]]] palettes) "NES colors, in the order they're given")
    (is (= #{\P \*} things))
    (is (= {\= [:ground :solid] \# [:stone :solid] \t [:stone :one-way] \^ [:stone :hazard] \. [:ground :empty]}
           (update-vals blocks (juxt :palette :kind))))
    (is (= [16 #{16}] [(count (:pixels (blocks \=))) (set (map count (:pixels (blocks \=))))]))
    (is (= ["1111111111111111" "2222222233333333"] [(first (:pixels (blocks \=))) (last (:pixels (blocks \=)))]))
    (testing "the backdrop's color is the same as nothing there"
      (is (= ["11111111........" "................"] ((juxt first last) (:pixels (blocks \t))))))))

(deftest mistakes-in-the-text
  (let [wrong (fn [re & lines] (is (thrown-with-msg? Exception re (blocks/read-blocks (apply text lines) sheet))))
        also (fn [re & lines] (apply wrong re (concat start lines)))]
    (also #"what's \"slippery\"\? There are: .*hazard" "slippery =")
    (also #"\"solid = #\" should be two words" "solid = #")
    (also #"a palette is a name and three colors" "palette sky 000000 797979")
    (also #"\"green\" isn't a color" "palette sky 000000 797979 green")
    (also #"010203 isn't in Aseprite's NES palette. The nearest is 000000" "palette sky 010203 797979 B2B2B2")
    (also #"= is on the sheet 2 times" "sheet ==")
    (also #"# is solid, and isn't on the sheet" "sheet =" "solid =#")
    (also #"= is a thing, and on the sheet too" "sheet =" "things =")
    (wrong #"there's no backdrop" "palette stone 000000 797979 B2B2B2" "sheet _#")))

(deftest mistakes-in-the-picture
  (testing "all of them at once"
    (is (thrown-with-msg? Exception #"(?s)block A: it fits none of the palettes, with 010203.*block B: a half see-through pixel at x8 y0.*block C: .* with 000000 49AA10"
                          (blocks/read-blocks (about "sheet ABC") (picture "xxk?kg" "xxkkkk")))))
  (is (thrown-with-msg? Exception #"block t: the picture is 32x16, and ends before it"
                        (blocks/read-blocks (about "sheet =#t") (picture "ggks" "bdkk")))))

(deftest maps
  (let [found (blocks/read-blocks (about "sheet =#" "things P*") sheet)]
    (is (= ["..P*" "==##"] (blocks/read-map (text "..P*" "" "==##" "") found)))
    (is (thrown-with-msg? Exception #"(?s)row 2 is 3 blocks long, and the first is 4.*row 2, column 3: Q isn't a block or a thing"
                          (blocks/read-map (text "..P*" "==Q") found)))))
