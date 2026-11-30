(ns poco.world
  "Where The Legend of PoCo happens: its screens, drawn as text.

  A screen is one screenful of the world: 15 rows of 16 characters, a character for each
  16x16 block of the picture. What the characters mean is `legend`:

    .  grass         f  flowers       =  path
    T  tree (solid)  ~  water (solid) #  brick wall (solid)
    d  door          _  black floor (indoors)   s  the wooden sword, to pick up
    S  sign (solid): face it and press A to read it
    F  flame, C  cauldron (solid; a burning cauldron is a flame over a cauldron)
    R  road: the path in gray (only in a screen with `:palettes :streets`)
    o  a hole in the sand: a door, to the cave
    B  the black bar at the top of the screen: the whole first row, always

  A door takes you inside (or back out): `:door` says where to, and where
  you appear there. Walk into any `d` block. A screen with more than one door
  has `:doors` instead, a list of them, each with the block it's in
  (`:at [column row]`) as well as where it goes: two houses, two screens. A
  door with no `:at` is every `d` block that isn't named by another.

  `:npcs` are people standing on a screen, who talk when faced and A is
  pressed; `:enemies` stand there too (and will do more). Neither can be
  walked through.

  Walk off the edge of a screen, through a gap in its border, and you're in
  the screen that's on that side: `:exits` says which. (The gaps and the
  exits have to match up: leave a gap with no exit, and you just can't walk
  out of it.) Screens are numbered in the order they're listed: that's all
  the game knows about them.

  Add a screen, or change one, then `(play! (poco.core/build))`.

                 north-east
        river ->  woods
          ^         ^
        home  ->  park

  (This is a tiny map to start with. Bigger is just more screens.)"
  (:require [cartridj.screen :as screen]
            [cartridj.tileset :as tileset]
            [poco.art :as art]))

(def legend
  {\. :grass, \f :flowers, \T :tree, \~ :water, \= :path, \# :brick,
   \d :door, \_ :void, \s :sword, \S :sign
   \F :flame, \C :cauldron, \R :road, \B :bar, \o :hole})

(def bar-row
  "The first row of every screen's map: the black bar at the top of the screen,
  where the hearts are drawn. (The top of the screen, with its gap for an
  exit up, is the second row.)"
  (apply str (repeat 16 \B)))

(def screens
  "[[name {:rows (15 of 16 characters) :exits {:up :down :left :right screen-name}}] ...]"
  [[:oriole-west
    {:exits {:up :field-left, :right :oriole-centre}
     :palettes :streets   ; no water here: the third palette is gray, for the road
     :door {:to :jeffs-house, :x 120, :y 176, :facing :up}
     :sign ["WELCOME TO" "PORT COQUITLAM!"]
     :rows ["BBBBBBBBBBBBBBBB"
            "TTTTTTTT=TTTTTTT"
            "T..f............"
            "T.......####T..."
            "T.......##d#T..."
            "T......SRR..T..."
            "T...RRRRRRRRRRRR"
            "T...RRRRRRRRRRRR"
            "T...RRRRRRRRRRRR"
            "T...RRR........."
            "T.T.RRR.....f..."
            "T...RRR........."
            "T...RRR........."
            "T...RRR........."
            "T...RRR........T"]}]

   [:jeffs-house
    {:palettes :indoors   ; its own backdrop and palettes: black (see :palette-sets in tiles.edn)
     :door {:to :oriole-west, :x 160, :y 76, :facing :down}
     ;; the item lying on the screen, and which block it's in (column, row)
     :pickup {:item :sword, :at [7 7]}
     ;; someone to talk to: `kind` says which picture (sprites/npcs/poses.edn), x and y
     ;; where (the top left of their 16x32), and `says` what they say (two lines).
     :npcs [{:kind :dad, :x 112, :y 72
             :says ["IT IS DANGEROUS TO GO ALONE!" "TAKE THE SWORD."]}]
     :rows ["BBBBBBBBBBBBBBBB"
            "################"
            "#______________#"
            "#______________#"
            "#______________#"
            "#___F______F___#"
            "#______________#"
            "#______s_______#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#######dd#######"]}]

   [:oriole-east
    {:exits {:left :oriole-centre, :up :field-right}
     :palettes :streets
     ;; `hp`: how many hits it takes; `when-close`: what it does when the
     ;; player is near: :chase, :flee, or :either (it picks, each time)
     :enemies [{:kind :teenager, :x 176, :y 80, :hp 3, :when-close :either}]
     :rows ["BBBBBBBBBBBBBBBB"
            "TTTTTT===TTTTTTT"
            "..f...RRR....f.T"
            ".####.RRR..###.T"
            ".####.RRR..###.T"
            "......RRR..f...T"
            "RRRRRRRRRRRRRRRR" ; the gap on the left
            "RRRRRRRRRRRRRRRR"
            "RRRRRRRRRRRRRRRR"
            "......RRR......T"
            ".####.RRR.####.T"
            ".####.RRR.####.T"
            "......RRR....f.T"
            "......RRR......T"
            "T.....RRR......T"]}]

   [:brents-house
    {:palettes :indoors   ; its own backdrop and palettes: black (see :palette-sets in tiles.edn)
     :door {:to :oriole-centre, :x 172, :y 76, :facing :down}
     ;; the item lying on the screen, and which block it's in (column, row)
     ;; someone to talk to: `kind` says which picture (sprites/npcs/poses.edn), x and y
     ;; where (the top left of their 16x32), and `says` what they say (two lines).
     :npcs []
     :rows ["BBBBBBBBBBBBBBBB"
            "################"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#######dd#######"]}]

   [:tylers-house
    {:palettes :indoors   ; its own backdrop and palettes: black (see :palette-sets in tiles.edn)
     :door {:to :oriole-centre, :x 62, :y 76, :facing :down}
     ;; the item lying on the screen, and which block it's in (column, row)
     ;; someone to talk to: `kind` says which picture (sprites/npcs/poses.edn), x and y
     ;; where (the top left of their 16x32), and `says` what they say (two lines).
     :npcs []
     :rows ["BBBBBBBBBBBBBBBB"
            "################"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#######dd#######"]}]

   [:oriole-centre
    {:exits {:left :oriole-west, :right :oriole-east, :up :field-mid}
     :palettes :streets
     :doors [{:at [4 4] :to :tylers-house, :x 120, :y 176, :facing :up}
             {:at [11 4] :to :brents-house, :x 120, :y 176, :facing :up}]
     ;; `hp`: how many hits it takes; `when-close`: what it does when the
     ;; player is near: :chase, :flee, or :either (it picks, each time)
     :enemies [{:kind :teenager, :x 176, :y 80, :hp 3, :when-close :either}]
     :rows ["BBBBBBBBBBBBBBBB"
            "TTTTTT==TTTTTTTT"
            "..f..........f.."
            "..####...####..."
            "..##d#...##d#..."
            "...........f...."
            "RRRRRRRRRRRRRRRR"
            "RRRRRRRRRRRRRRRR"
            "RRRRRRRRRRRRRRRR"
            "................"
            "...........T...."
            "..####....####.."
            "..####....####.."
            "................"
            "TRRRRRRRRRRRRRRT"]}]

   [:hyde-creek
    {:exits {:down :field-right}
     :rows ["BBBBBBBBBBBBBBBB"
            "TTTTTTTTTTTTTTTT"
            "T..~~~~~~~~~~~~~"
            "T~~~~~~~~~~~~~=="
            "T~~============."
            "====...........T"
            "T..............T"
            "T..............T"
            "T..............T"
            "T..............T"
            "T...........f..T"
            "T..............T"
            "T.........f....T"
            "T..f...........T"
            "T............TTT"]}]

   [:field-right
    {:exits {:up :hyde-creek, :down :oriole-east, :left :field-mid}
     :door {:to :cave}   ; the hole in the sand by the ditch: the way down into the cave (poco.cave)
     :rows ["BBBBBBBBBBBBBBBB"
            "T............TTT"
            "...............T"
            ".............T.T"
            "...............T"
            "............T..T"
            "................" ; the gap on the left
            "...~............"
            "...~.......T...T"
            "...~........T..T"
            "...~...........T"
            "..=~........T..T"
            ".o=~.....T.....T"
            "TT==.T........TT"
            "TTTTTT===TTTTTTT"]}]

   [:field-mid
    {:exits {:down :oriole-centre, :left :field-left :right :field-right}
     :palettes :streets
     :rows ["BBBBBBBBBBBBBBBB"
            "...............T"
            "................"
            "................"
            "...RRRRRRRRRR..."
            "...RRRRRRRRRR..."
            "...RRRRRRRRRR..." ; the gap on the left
            "...RRRRRRRRRR..."
            "...RRRRRRRRRR..."
            "...RRRRRRRRRR..."
            "...RRRRRRRRRR..."
            "...RRRRRRRRRR..."
            "................"
            "TT............TT"
            "TTTTTT==TTTTTTTT"]}]

   [:field-left
    {:exits {:down :oriole-west :right :field-mid}
     :palettes :streets
     :rows ["BBBBBBBBBBBBBBBB"
            "TTTTT..........."
            "T..............."
            "T..............."
            "T..............."
            "T..............."
            "T..............." ; the gap on the left
            "T..............."
            "T..............."
            "T..............."
            "T..............."
            "T..............."
            "T..............."
            "TT..T.......T.TT"
            "TTTTTTTT=TTTTTTT"]}]])

(def screen-names (mapv first screens))

(defn doors
  "A screen's doors, as a list: its `:doors`, or its one `:door`. Those that
  name their block (`:at`) come first, so one without is only what's left."
  [screen]
  (sort-by (comp nil? :at) (or (:doors screen) (some-> (:door screen) vector))))

(defn screen-number
  "The number the game keeps for the screen called `name`."
  [name]
  (or (first (keep-indexed (fn [i n] (when (= n name) i)) screen-names))
      (throw (ex-info (str "There's no screen called " (pr-str name) ". The screens: " screen-names) {}))))

(def cave-mouth
  "Where the player comes out when they leave the cave (poco.cave): the screen
  with the door into it (a `:to :cave` in `screens`), and where they stand."
  {:screen :field-right :x 34 :y 170 :facing :right})

(def start
  "The screen the game starts in, and where the player stands."
  {:screen :oriole-west :x 24 :y 96})

(defn- metatiles-for
  "The blocks of screen `name`, colored by its palette set, and only those
  its rows use: it's an error to use a block whose palette the set doesn't have."
  [name {:keys [rows] :as screen}]
  (let [set-name (:palettes screen)
        all (art/metatiles-in set-name)
        used (distinct (for [row rows, ch row] (or (legend ch)
                                                   (throw (ex-info (str "The screen " (pr-str name) " has " (pr-str ch) ", which isn't in the legend") {})))))]
    (into {} (for [id used
                   :let [{:keys [palette palette-name] :as m} (all id)]]
               (do (when-not palette
                     (throw (ex-info (str "The screen " (pr-str name) " uses " (pr-str id) ", which is in the palette "
                                          (pr-str palette-name) ", but the screen's palettes (" (pr-str (or set-name :world)) ": "
                                          (pr-str (:palettes (art/palette-set set-name))) ") don't have it.") {})))
                   [id (dissoc m :palette-name)])))))

(def screen-data
  "Each screen drawn, as cartridj.runtime wants it (what cartridj.screen/screen
  makes), named for the screen: {:oriole-west ...}. Plus the title."
  (merge
   (into {} (for [[name details] screens]
              [name (screen/screen {:metatiles (metatiles-for name details) :legend legend :rows (:rows details)
                                    :font-base (tileset/tile art/tiles :font)})]))
   {:title (screen/screen
            {:metatiles {:sky {:tiles [0 0 0 0] :palette 3}}
             :legend {\. :sky}
             :rows (vec (repeat 15 "................"))
             :font-base (tileset/tile art/tiles :font)
             :text [[7 8 "THE LEGEND OF"]
                    [13 11 "POCO"]
                    [10 18 "PRESS START"]]})}))
