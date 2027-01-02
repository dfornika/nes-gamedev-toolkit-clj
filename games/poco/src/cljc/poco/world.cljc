(ns poco.world
  "Where The Legend of PoCo happens: its screens, drawn as text.

  A screen is one screenful of the world: 15 rows of 16 characters, a character for each
  16x16 block of the picture. What the characters mean is `legend`:

    .  grass         f  flowers       =  path
    T  tree (solid)  ~  water (solid) #  brick wall (solid)
    A  a tall fir's top, and under it  I  its trunk (both solid)
    ^ over |  a tall fir, t a small one, , the ground and : the trail, in the dark forest
              (only in a screen with `:palettes :forest`)
    (the path's and the water's edges and corners are put in for you: see `with-edges`)
    d  door          _  black floor (indoors)   s  the wooden sword, to pick up
    c  a shop's counter, and for sale (see `:wares`)  P  pizza,  M  milk: indoors too
    w  a shop's awning, W  its window (only in a screen with `:palettes :streets`)
    p  a slice of pizza, to pick up (only in a screen with `:palettes :indoors`)
    S  sign (solid): face it and press A to read it
    F  flame, C  cauldron (solid; a burning cauldron is a flame over a cauldron)
    R  road: the path in gray (only in a screen with `:palettes :streets`)
    r  the same, for Jeff's end of the street (with `:palettes :cedar-street`)
    o  a hole in the sand: a door, to the cave
    a  Prairie Avenue's road, -  its line, l  a parking stall, k  its north sidewalk, K  the south one (only in a screen with
       `:palettes :prairie` or `:mall`, like v, the way to a front door)
    N over n  a tall cedar hedge, h  a low hedge (all solid)
    b  floorboards, j  with a joint, z  a slice of pizza on them to pick up, y  a sword, e  the way out (a door); H, u and U the
       papered wall behind, from the top, < > the walls at the sides, L m J the one in front (with `:palettes :home`, or a friend's room's)
    B  the black bar at the top of the screen: the whole first row, always

  A door takes you inside (or back out): `:door` says where to, and where
  you appear there. Walk into any `d` block. A screen with more than one door
  has `:doors` instead, a list of them, each with the block it's in
  (`:at [column row]`) as well as where it goes: two houses, two screens. A
  door with no `:at` is every `d` block that isn't named by another.

  `:npcs` are people standing on a screen, who talk when faced and A is
  pressed; `:enemies` stand there too (and will do more). Neither can be
  walked through.

  `:pictures` are things drawn whole, in a pixel editor (a house: see
  :pictures in tiles.edn), and where the top left block of each goes: it
  covers whatever the rows say there.

  `:pickup` is the item lying on a screen, and which block it's in. Once it's taken that's drawn as
  the black floor, or as the block it's `:on`.

  `:area` is the part of the world a screen is in, any name you like: `:area :forest`. The screens
  of an area share a set of 256 tiles and a list of 256 kinds of block, made from
  what their maps use, so a new area is room for new art (see `areas`). Without one, a
  screen with a picture is in an area named for the picture, and any other is in :world.

  Walk off the edge of a screen, through a gap in its border, and you're in
  the screen that's on that side: `:exits` says which. (The gaps and the
  exits have to match up: leave a gap with no exit, and you just can't walk
  out of it.) Screens are numbered in the order they're listed: that's all
  the game knows about them.

  Add a screen, or change one, then `(play! (poco.core/build))`.

                                                 hyde-creek
                                                      |
        field-left   ----------    field-mid   - field-right - dark-forest
            |                          |              |
        oriole-west - oriole-tylers - oriole-centre - oriole-east
            |                                         |
        prairie-west  -  prairie-centre  -  prairie-east
            |
        strip-mall   (really to the left of prairie-west)

  (This is a tiny map to start with. Bigger is just more screens.)"
  (:require [cartridj.screen :as screen]
            [cartridj.tileset :as tileset]
            [poco.art :as art]))

(def ^:private map-legend
  {\. :grass, \f :flowers, \T :tree, \A :fir-top, \I :fir-trunk,
   \^ :dark-fir-top, \| :dark-fir-trunk, \t :dark-tree, \, :forest-floor, \: :forest-trail, \~ :water, \= :path, \# :brick,
   \d :door, \_ :void, \s :sword, \p :pizza, \c :counter, \P :pizza-for-sale, \M :milk-for-sale, \w :awning, \W :shop-window, \S :sign
   \F :flame, \C :cauldron, \R :road, \r :cedar-road, \B :bar, \o :hole
   \a :asphalt, \l :parking, \- :center-line, \k :sidewalk, \K :south-sidewalk, \v :walkway, \h :hedge
   \N :cedar-hedge-top, \n :cedar-hedge
   \b :boards, \j :boards-joint, \z :pizza-on-boards, \y :sword-on-boards, \e :doorway, \H :paper-top, \u :paper, \U :paper-foot
   \< :wall-left, \> :wall-right, \m :wall-bottom, \L :wall-bottom-left, \J :wall-bottom-right})

(def ^:private made-letters
  "A character for each block that isn't typed in a map but put there by the build, {block-id
  character}: each block of each picture (art/pictures), and the edged ones (the path's corners: :edged in
  tiles.edn). They're ones nobody types (Unicode keeps them free for private use), so that a screen
  is still rows of characters. See `with-pictures` and `with-edges`."
  (into {} (map-indexed (fn [i id] [id (char (+ 0xE000 i))]))
        (sort (concat (mapcat (comp vals :blocks val) art/pictures)
                      (for [{:keys [id edged]} (:metatiles art/background) :when (and edged (not= id edged))] id)))))

(def legend
  "What each character of a map is: `map-legend`, and the blocks the build puts in."
  (into map-legend (map (fn [[id ch]] [ch id])) made-letters))

(defn- with-pictures
  "A screen with its `:pictures`, [{:picture name :at [column row]}], put in its
  :rows, over what's drawn there. (Where a block of a picture is empty,
  the map shows.)"
  [name {:keys [pictures rows] :as screen}]
  (assoc screen :rows
         (reduce (fn [rows {:keys [picture] [c0 r0] :at}]
                   (let [{:keys [blocks] [w h] :size} (or (art/pictures picture)
                                                          (throw (ex-info (str "The screen " (pr-str name) " has the picture " (pr-str picture)
                                                                               ", which isn't in tiles.edn's :pictures") {})))]
                     (when-not (and (<= 0 c0 (- 16 w)) (<= 1 r0 (- 15 h)))
                       (throw (ex-info (str "The screen " (pr-str name) " has the picture " (pr-str picture) " at " (pr-str [c0 r0])
                                            ", but it's " w " by " h " blocks: that's off the screen, or over the bar") {})))
                     (vec (for [[r row] (map-indexed vector rows)]
                            (apply str (for [[c ch] (map-indexed vector row)]
                                         (get made-letters (blocks [(- c c0) (- r r0)]) ch)))))))
                 (vec rows)
                 pictures)))

(defn- with-edges
  "Rows of a map with the blocks that have edges (:edged in tiles.edn: the path) changed for the ones
  that fit their neighbors: an edge towards anything that isn't the same, or one of its :joins.
  Past the side of the screen it goes on."
  [rows]
  (let [rows (vec rows)
        at (fn [c r] (map-legend (get-in rows [r c])))
        edged (into {} (map (juxt :id identity)) (:edged art/background))]
    (vec (for [[r row] (map-indexed vector rows)]
           (apply str (for [[c ch] (map-indexed vector row)
                            :let [{:keys [id joins]} (edged (at c r))
                                  same? (conj (set joins) id)]]
                        (if-not id
                          ch
                          (let [number (art/edges-number
                                        (vec (for [[dc dr] art/around
                                                   :let [c (+ c dc) r (+ r dr)]]
                                               (or (not (and (< -1 c (count (first rows))) (< -1 r (count rows))))
                                                   (contains? same? (at c r))))))]
                            (get made-letters (art/edged-id id number) ch)))))))))

(def bar-row
  "The first row of every screen's map: the black bar at the top of the screen,
  where the hearts are drawn. (The top of the screen, with its gap for an
  exit up, is the second row.)"
  (apply str (repeat 16 \B)))

(def ^:private drawn-screens
  "The screens as they're typed: see `screens`."
  [[:oriole-west
    {:exits {:up :field-left, :right :oriole-tylers, :down :prairie-west}
     :palettes :cedar-street   ; no water here: the third palette is for the house, and the road
     :pictures [{:picture :jeffs-house :at [7 2]}]
     :door {:to :jeffs-house, :x 120, :y 176, :facing :up}
     :sign ["WELCOME TO" "PORT COQUITLAM!"]
     :rows ["BBBBBBBBBBBBBBBB"
            "TTTTT=TTTTTTTTTT"
            "T..f............"   ; Jeff's house is in the dots on the right, from here
            "T..............."
            "T..............."
            "T..............."
            "T..............."
            "T.....S........."   ; to here
            "T...rrrrrrrrrrrr"
            "T...rrrrrrrrrrrr"
            "T...rrrrrrrrrrrr"
            "T.T.rrr.....f..."
            "T...rrr........."
            "T...rrr........."
            "T...rrr........T"]}]

   [:jeffs-house
    {:palettes :jeffs-room
     :area :jeffs-room
     ;; Ron has his back to the fire, and the sword is in front of him
     :pictures [{:picture :fireplace :at [6 1]} {:picture :window :at [2 1]} {:picture :armchair :at [4 5]} {:picture :stereo :at [10 3]}
                {:picture :fish :at [11 2]} {:picture :clock :at [14 2]} {:picture :braided-rug :at [10 6]} {:picture :sofa :at [10 9]}
                {:picture :kitchen-table :at [1 9]}]
     :door {:to :oriole-west, :x 197, :y 108, :facing :down}
     ;; the item lying on the screen, and which block it's in (column, row)
     :pickup {:item :sword, :at [7 7], :on :boards}
     ;; someone to talk to: `kind` says which picture (sprites/npcs/poses.edn), x and y
     ;; where (the top left of their 16x32), and `says` what they say (see poco.talk).
     :npcs [{:kind :ron, :x 112, :y 72
             :says ["IT IS DANGEROUS TO GO ALONE!" "TAKE THE SWORD."]}]
     :rows ["BBBBBBBBBBBBBBBB"
            "<HHHHHHHHHHHHHH>"
            "<uuuuuuuuuuuuuu>"
            "<UUUUUUUUUUUUUU>"
            "<bbbbjbbbbbjbbb>"
            "<bjbbbbbjbbbbbb>"
            "<bbbjbbbbbbbbbj>"
            "<jbbbbjybbbbbbb>"
            "<bbbbbbbbbbbbbb>"
            "<bbbbbbbjbbbbjb>"
            "<bbbbbbjbbbbbbb>"
            "<bbbjbbbbbbjbbb>"
            "<bjbbbbbjbbbbjb>"
            "<bbbbbjbbbbbbbb>"
            "LmmmmmmeemmmmmmJ"]}]

   ;; Tyler's house has a screen to itself: it's in Jeff's colors, and Brent's needs others
   [:oriole-tylers
    {:exits {:left :oriole-west, :right :oriole-centre}
     :palettes :cedar-street
     :pictures [{:picture :tylers-house :at [4 2]}]
     :door {:to :tylers-house, :x 120, :y 176, :facing :up}   ; up the stairs
     :rows ["BBBBBBBBBBBBBBBB"
            "TTTTTTTTTTTTTTTT"
            ".............f.."   ; Tyler's house is in the dots in the middle, from here
            "................"
            ".............T.."
            "..f............."
            "................"
            "................"   ; to here
            "rrrrrrrrrrrrrrrr"
            "rrrrrrrrrrrrrrrr"
            "rrrrrrrrrrrrrrrr"
            "......T......f.."
            "..####....####.."
            "..####....####.."
            "TTTTTTTTTTTTTTTT"]}]

   [:oriole-east
    {:exits {:left :oriole-centre, :up :field-right, :down :prairie-east}
     :palettes :streets
     ;; `hp`: how many hits it takes; `when-close`: what it does when the
     ;; player is near: :chase, :flee, or :either (it picks, each time)
     :enemies [{:kind :teenager, :x 176, :y 112, :hp 3, :when-close :either}]
     :rows ["BBBBBBBBBBBBBBBB"
            "TTTTTT===TTTTTTT"
            "..f...RRR....f.T"
            "......RRR......T"
            "......RRR......T"
            ".####.RRR..###.T"
            ".####.RRR..###.T"
            "......RRR..f...T"
            "RRRRRRRRRRRRRRRR" ; the gap on the left
            "RRRRRRRRRRRRRRRR"
            "RRRRRRRRRRRRRRRR"
            "......RRR......T"
            ".####.RRR.####.T"
            ".####.RRR.####.T"
            "T.....RRR......T"]}]

   [:brents-house
    {:palettes :brents-room
     :area :brents-room
     ;; a piano and a stereo, and the kitchen on the right
     :pictures [{:picture :mountains :at [2 1]} {:picture :piano :at [2 3]} {:picture :stool :at [3 5]} {:picture :stereo :at [6 3]}
                {:picture :kitchen-counter :at [10 3]} {:picture :window :at [11 1]} {:picture :fridge :at [14 2]} {:picture :rug :at [2 7]}
                {:picture :sofa :at [3 10]} {:picture :kitchen-table :at [9 8]}]
     :door {:to :oriole-centre, :x 208, :y 108, :facing :down}
     :rows ["BBBBBBBBBBBBBBBB"
            "<HHHHHHHHHHHHHH>"
            "<uuuuuuuuuuuuuu>"
            "<UUUUUUUUUUUUUU>"
            "<bbbbjbbbbbjbbb>"
            "<bjbbbbbjbbbbbb>"
            "<bbbjbbbbbbbbbj>"
            "<jbbbbjbbbbbbbb>"
            "<bbbbbbbbbbbbbb>"
            "<bbbbbbbjbbbbjb>"
            "<bbbbbbjbbbbbbb>"
            "<bbbjbbbbbbjbbb>"
            "<bjbbbbbjbbbbjb>"
            "<bbbbbjbbbbbbbb>"
            "LmmmmmmeemmmmmmJ"]}]

   [:tylers-house
    {:palettes :tylers-room
     :area :tylers-room
     ;; Tyler's bedroom, with a train set out on the floor
     :pictures [{:picture :bed :at [1 3]} {:picture :poster :at [4 1]} {:picture :dresser :at [3 3]} {:picture :window :at [6 1]}
                {:picture :tv :at [8 3]} {:picture :console :at [9 5]} {:picture :desk :at [12 3]} {:picture :stool :at [13 5]}
                {:picture :armchair :at [8 9]} {:picture :train-set :at [2 8]} {:picture :bookcase :at [13 8]}]
     :door {:to :oriole-tylers, :x 114, :y 108, :facing :down}
     :rows ["BBBBBBBBBBBBBBBB"
            "<HHHHHHHHHHHHHH>"
            "<uuuuuuuuuuuuuu>"
            "<UUUUUUUUUUUUUU>"
            "<bbbbjbbbbbjbbb>"
            "<bjbbbbbjbbbbbb>"
            "<bbbjbbbbbbbbbj>"
            "<jbbbbjbbbbbbbb>"
            "<bbbbbbbbbbbbbb>"
            "<bbbbbbbjbbbbjb>"
            "<bbbbbbjbbbbbbb>"
            "<bbbjbbbbbbjbbb>"
            "<bjbbbbbjbbbbjb>"
            "<bbbbbjbbbbbbbb>"
            "LmmmmmmeemmmmmmJ"]}]

   [:oriole-centre
    {:exits {:left :oriole-tylers, :right :oriole-east, :up :field-mid}
     :palettes :streets
     :door {:to :brents-house, :x 120, :y 176, :facing :up}
     ;; `hp`: how many hits it takes; `when-close`: what it does when the
     ;; player is near: :chase, :flee, or :either (it picks, each time)
     :enemies [{:kind :teenager, :x 176, :y 112, :hp 3, :when-close :either}
               {:kind :teenager, :x 112, :y 148, :hp 3, :when-close :either}]
     :pictures [{:picture :brents-house :at [7 2]}]
     :rows ["BBBBBBBBBBBBBBBB"
            "TTTTT=TTTTTTTTTT"
            "..f..=.........."   ; Brent's house is in the dots on the right, from here
            ".....=.........."
            ".....=.........."
            ".T...=.........."
            "...f.=.........."
            ".....=.........."   ; to here
            "RRRRRRRRRRRRRRRR"
            "RRRRRRRRRRRRRRRR"
            "RRRRRRRRRRRRRRRR"
            "...........T...."
            "..####....####.."
            "..####....####.."
            "TRRRRRRRRRRRRRRT"]}]

   [:hyde-creek
    {:exits {:down :field-right}
     :enemies [{:kind :teenager, :x 88, :y 112, :hp 3, :when-close :either}
               {:kind :teenager, :x 168, :y 144, :hp 3, :when-close :flee}]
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
    {:exits {:up :hyde-creek, :down :oriole-east, :left :field-mid, :right :dark-forest}
     :enemies [{:kind :teenager, :x 144, :y 64, :hp 3, :when-close :either}]   ; off to the side: the way to the cave is on the left
     :door {:to :cave}   ; the hole in the sand by the ditch: the way down into the cave (poco.cave)
     :rows ["BBBBBBBBBBBBBBBB"
            "T............TTT"
            "..............AT"
            "............A.IT"
            "............I.TT"
            "...........T...T"
            "..............==" ; the gap on the left, and on the right the trail into the forest
            "...~.........A.."
            "...~.......A.I.T"
            "...~.......IT..T"
            "...~..........AT"
            "..=~........A.IT"
            ".o=~.....T..I..T"
            "TT==.T........TT"
            "TTTTTT===TTTTTTT"]}]

   [:field-mid
    {:exits {:down :oriole-centre, :left :field-left :right :field-right}
     :palettes :streets
     ;; the gang: the pavement is theirs
     :enemies [{:kind :teenager, :x 72, :y 64, :hp 3, :when-close :either}
               {:kind :teenager, :x 152, :y 64, :hp 3, :when-close :chase}
               {:kind :teenager, :x 88, :y 136, :hp 3, :when-close :either}
               {:kind :teenager, :x 168, :y 136, :hp 3, :when-close :flee}]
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
            "TTTTT=TTTTTTTTTT"]}]

   [:field-left
    {:exits {:down :oriole-west :right :field-mid}
     :palettes :streets
     :enemies [{:kind :teenager, :x 72, :y 80, :hp 3, :when-close :flee}
               {:kind :teenager, :x 168, :y 120, :hp 3, :when-close :either}]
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
            "TTTTT=TTTTTTTTTT"]}]

   ;; Prairie Avenue, south of Oriole and beside it: the roads at each end of Oriole come down to it
   [:prairie-west
    {:exits {:up :oriole-west, :left :strip-mall, :right :prairie-centre}
     :area :prairie
     :palettes :prairie
     :sign ["PRAIRIE AVENUE"]
     :pictures [{:picture :bungalow :at [9 2]}]
     :rows ["BBBBBBBBBBBBBBBB"
            "T...aaa........T"
            "T...aaa........T"
            "T.f.aaa........T"
            "T...aaa........T"
            "T...aaa........T"
            "T...aaa.f..v.f.T"
            "hhh.aaaShhhvhhhh"
            "kkkkaaakkkkkkkkk"
            "aaaaaaaaaaaaaaaa"
            "----------------"
            "aaaaaaaaaaaaaaaa"
            "KKKKKKKKKKKKKKKK"
            "T..f.......f...."
            "hhhhhhhhhhhhhhhh"]}]

   ;; the strip mall at the west end of Prairie Avenue, with the corner store
   [:strip-mall
    {:exits {:right :prairie-west}
     :area :mall
     :palettes :mall   ; (no grass: its palette is the signs')
     :pictures [{:picture :mall :at [1 2]}]
     :door {:to :honey-and-milk, :x 120, :y 176, :facing :up}
     :rows ["BBBBBBBBBBBBBBBB"
            "TTTTTTTTTTTTTTTT"
            "T______________T"
            "T______________T"
            "T______________T"
            "T______________T"
            "TkkkkkkkkkkkkkkT"
            "TllllllllllllllT"
            "Taaaaaaaaaaaaaaa"
            "Taaaaaaaaaaaaaaa"
            "Taaaaaaaaaaaaaaa"
            "Taaaaaaaaaaaaaaa"
            "TKKKKKKKKKKKKKKK"
            "NNNNNNNNNNNNNNNN"
            "nnnnnnnnnnnnnnnn"]}]

   [:honey-and-milk
    {:palettes :indoors
     :door {:to :strip-mall, :x 48, :y 76, :facing :down}
     :npcs [{:kind :shopkeeper, :x 112, :y 80
             :talks [{:done :asked-for-milk, :not-done :brought-milk
                      :says ["MILK FOR YOUR MOM? THAT'S 6 COINS." "FACE IT AND PRESS A."]}
                     {:says ["PIZZA IS 3 COINS." "MILK IS 6." "FACE ONE AND PRESS A."]}]}]
     ;; what's for sale: the item, the block it's in (column, row), and what it costs (1 to 9 coins)
     :wares [{:item :pizza, :at [4 6], :price 3}
             {:item :milk, :at [11 6], :price 6}]
     :rows ["BBBBBBBBBBBBBBBB"
            "################"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#cccPcc_cccMccc#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#______________#"
            "#######dd#######"]}]

   [:prairie-centre
    {:exits {:left :prairie-west, :right :prairie-east}
     :area :dans-street   ; (its tiles don't fit with the rest of the street's)
     :palettes :prairie
     ;; Dan's house, behind its cedar hedge, with the big trees beside it
     :pictures [{:picture :cedars :at [0 1]} {:picture :dans-house :at [4 1]} {:picture :big-fir :at [13 1]}]
     :door {:to :dans-house, :x 120, :y 176, :facing :up}
     :rows ["BBBBBBBBBBBBBBBB"
            "................"
            "................"
            "................"
            "................"
            "................"
            "NNNNNNNNvNNNNNNN"
            "nnnnnnnnvnnnnnnn"
            "kkkkkkkkkkkkkkkk"
            "aaaaaaaaaaaaaaaa"
            "----------------"
            "aaaaaaaaaaaaaaaa"
            "KKKKKKKKKKKKKKKK"
            "..f......f......"
            "hhhhhhhhhhhhhhhh"]}]

   [:prairie-east
    {:exits {:left :prairie-centre, :up :oriole-east}
     :area :prairie
     :palettes :prairie
     :pictures [{:picture :bungalow :at [9 2]}]
     :rows ["BBBBBBBBBBBBBBBB"
            "T.....aaa......T"
            "TA.A..aaa......T"
            "TI.I..aaa......T"
            "T..f..aaa......T"
            "TA....aaa......T"
            "TI..f.aaa..v.f.T"
            "hhhhh.aaahhvhhhT"
            "kkkkkkaaakkkkkkT"
            "aaaaaaaaaaaaaaaT"
            "--------------aT"
            "aaaaaaaaaaaaaaaT"
            "KKKKKKKKKKKKKKKT"
            ".....f.....f...T"
            "hhhhhhhhhhhhhhhT"]}]

   [:dans-house
    {:palettes :home
     :area :dans-house
     ;; the living room, and the kitchen in the corner of it
     :pictures [{:picture :fridge :at [2 2]} {:picture :window :at [3 1]} {:picture :kitchen-counter :at [3 3]}
                {:picture :bookcase :at [8 2]} {:picture :mountains :at [11 1]} {:picture :tv :at [11 3]} {:picture :plant :at [14 4]}
                {:picture :rug :at [9 6]} {:picture :sofa :at [10 9]} {:picture :kitchen-table :at [2 9]}]
     ;; there's always another slice at home: it's here whenever the player isn't carrying one
     :pickup {:item :pizza, :at [8 6], :on :boards}
     :door {:to :prairie-centre, :x 128, :y 76, :facing :down}
     ;; Dan's mom and dad. Mom sends the player to Honey and Milk for some milk, and there's a heart in it
     ;; for them (:talks: see poco.story)
     :npcs [{:kind :bruno, :name "DAD", :x 192, :y 76
             :talks [{:not-done :asked-for-milk
                      :says ["YOUR MOM'S LOOKING FOR YOU."]}
                     {:says ["BE HOME BEFORE THE STREET LIGHTS COME ON."]}]}
            {:kind :denise, :name "MOM", :x 80, :y 68
             :talks [{:has :milk, :not-done :brought-milk
                      :says ["OH, YOU GOT THE MILK! THANK YOU!" :page "THAT'LL MAKE YOU STRONG." "YOU HAVE ONE MORE HEART!"]
                      :takes :milk, :does #{:asked-for-milk :brought-milk}, :heart true}
                     {:not-done :asked-for-milk
                      :says ["WE'RE OUT OF MILK!" "CAN YOU GET SOME FROM HONEY AND MILK?" "IT'S AT THE WEST END OF THE STREET. IT COSTS 6 COINS."]
                      :does :asked-for-milk}
                     {:not-done :brought-milk
                      :says ["DID YOU GET THE MILK?" "HONEY AND MILK IS WEST DOWN THE STREET."]}
                     {:says ["THANKS AGAIN FOR THE MILK." "THERE'S PIZZA IF YOU'RE HUNGRY."]}]}]
     :rows ["BBBBBBBBBBBBBBBB"
            "<HHHHHHHHHHHHHH>"
            "<uuuuuuuuuuuuuu>"
            "<UUUUUUUUUUUUUU>"
            "<bbbbjbbbbbjbbb>"
            "<bjbbbbbjbbbbbb>"
            "<bbbjbbbzbbbbbj>"
            "<jbbbbjbbbbbbbb>"
            "<bbbbbbbbbbbbbb>"
            "<bbbbbbbjbbbbjb>"
            "<bbbbbbjbbbbbbb>"
            "<bbbjbbbbbbjbbb>"
            "<bjbbbbbjbbbbjb>"
            "<bbbbbjbbbbbbbb>"
            "LmmmmmmeemmmmmmJ"]}]

   ;; the trail from the field goes into the trees, down and round, to a fire that somebody's left burning
   [:dark-forest
    {:exits {:left :field-right}
     :area :forest
     :palettes :forest   ; its own backdrop and palettes: black, and olive
     :rows ["BBBBBBBBBBBBBBBB"
            "^^^^^^^^^^^^^^^^"
            "||||||||||||||||"
            "^^^,,,^^^^,,,,^^"
            "|||,t,||||,,,,||"
            "t,,,,,,,,,,,F,,^"
            ":::::,,t,,:::,,|"
            ",,,,:,,,,,:,,,,^"
            "^^^,:,^^,,:,,,,|"
            "|||,:,||,,:,t,,^"
            "^^,,:,,,,,:,,,,|"
            "||t,:::::::,^^^^"
            "^^^,,,,,,,,,||||"
            "|||^^^^^^^^^^^^^"
            "ttt|||||||||||||"]}]])

(def screens
  "[[name {:rows (15 of 16 characters) :exits {:up :down :left :right screen-name}}] ...],
  with the pictures in the rows, and the path's edges."
  (vec (for [[name screen] drawn-screens] [name (update (with-pictures name screen) :rows with-edges)])))

(def most-in-area "The most tiles, and the most kinds of block, an area can have: their numbers are a byte." 256)

(defn area-of
  "The area that `screen` (its map in `screens`) is in: its :area, or the name of its first picture, or :world."
  [{:keys [area pictures]}]
  (or area (:picture (first pictures)) :world))

(defn blocks-in
  "The ids of the different blocks in a map's `rows`, in order."
  [name rows]
  (into (sorted-set)
        (for [row rows, ch row]
          (or (legend ch)
              (throw (ex-info (str "The screen " (pr-str name) " has " (pr-str ch) ", which isn't in the legend") {}))))))

(defn areas-of
  "The areas of `screens`, in the order they're first seen: [[area {:blocks [id ...] :tiles [tile ...]}] ...].
  A block's number in the area is its place in :blocks, and a tile's is its place in :tiles."
  [screens]
  (let [in-area (group-by (comp area-of second) screens)]
    (vec (for [area (distinct (map (comp area-of second) screens))
               :let [blocks (vec (into (sorted-set) (mapcat (fn [[name {:keys [rows]}]] (blocks-in name rows))) (in-area area)))
                     tiles (art/tile-set blocks)]]
           (do (doseq [[what n] [["tiles" (count tiles)] ["kinds of block" (count blocks)]]]
                 (when (> n most-in-area)
                   (throw (ex-info (str "The area " (pr-str area) " needs " n " " what ", and there's room for " most-in-area
                                        ". Give some of its screens another :area (it has " (pr-str (mapv first (in-area area))) ")")
                                   {:area area}))))
               [area {:blocks blocks :tiles tiles}])))))

(def areas "The world's areas: see `areas-of`." (areas-of screens))

(defn area-number
  "The number the game keeps for an area."
  [area]
  (first (keep-indexed (fn [i [a _]] (when (= a area) i)) areas)))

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
  {:screen :oriole-west :x 24 :y 128})

(defn- metatiles-for
  "The blocks of screen `name`, colored by its palette set, and only those
  its rows use: it's an error to use a block whose palette the set doesn't have."
  [name {:keys [rows] :as screen}]
  (let [set-name (:palettes screen)
        all (art/metatiles-in set-name)
        used (blocks-in name rows)]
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
   (let [numbers (into {} (map (fn [[area {:keys [tiles]}]] [area (art/block-in tiles)])) areas)]
     (into {} (for [[name details] screens
                    :let [block (numbers (area-of details))]]
                [name (screen/screen {:metatiles (into {} (map (fn [[id m]] [id (assoc m :tiles (block id))]))
                                                       (metatiles-for name details))
                                      :legend legend :rows (:rows details)
                                      :font-base (tileset/tile art/tiles :font)})])))
   {:title (screen/screen
            {:metatiles {:sky {:tiles [0 0 0 0] :palette 3}}
             :legend {\. :sky}
             :rows (vec (repeat 15 "................"))
             :font-base (tileset/tile art/tiles :font)
             :text [[7 8 "THE LEGEND OF"]
                    [13 11 "POCO"]
                    [10 18 "PRESS START"]]})}))
