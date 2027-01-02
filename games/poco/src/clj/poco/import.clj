(ns poco.import
  "Turns the pictures in resources/assets/sprites/player and /enemies (drawn
  in Aseprite, one PNG per frame, 16x32) into the data poco.core builds from:
  resources/assets/sprites/sprites.edn, which says which colors are in the
  sprite palettes, what the tiles look like, and where each frame's eight
  sprites go. See asset-tools.sprites for what it checks.

    clojure -T:build import                          ; every picture
    clojure -T:build import :only '[\"player-03\"]'   ; just some

  Run it again when the pictures change. The EDN it writes is kept in the
  repository, so building the game needs no PNG reader.

  The background's tiles come from sheets (see `import-tiles`):

    clojure -T:build tiles

  And the music from MIDI files (see `import-music`):

    clojure -T:build music"
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [asset-tools.midi :as midi]
            [cartridj.palette :as palette]
            [asset-tools.pictures :as pictures]
            [clojure.java.io :as io]
            [asset-tools.sheets :as sheets]
            [asset-tools.sprites :as sprites]))

(def pictures
  "The folders of PNGs, one picture per frame: the characters share the
  sprite palettes, so they're imported together."
  ["resources/assets/sprites/player" "resources/assets/sprites/enemies" "resources/assets/sprites/effects"
   "resources/assets/sprites/npcs"])
(def output "resources/assets/sprites/sprites.edn")

(defn- in-game
  "The names of every picture to import: all of the player's, enemies' and
  effects', and of the people's (sprites/npcs) just the ones that
  npcs/poses.edn uses: the others aren't in the game yet, and their colors
  would have to fit too."
  []
  (let [names (fn [dir] (for [f (.listFiles (io/file dir))
                              :let [n (.getName f)]
                              :when (.endsWith n ".png")]
                          (subs n 0 (- (count n) 4))))
        used (->> (edn/read-string (slurp "resources/assets/sprites/npcs/poses.edn"))
                  (tree-seq coll? seq)
                  (filter keyword?)
                  (map name)
                  (filter #(re-find #"-\d+$" %)))]
    (vec (distinct (concat (mapcat names (butlast pictures)) used)))))

(def shared-palettes
  "The sprite palettes that are always loaded (NES color numbers). The first is the
  player's and nobody else's, so that another player can be him in other colors:
  dark (hair, trousers and shoes), shirt, and skin. The second is for everything that
  stays the same whoever is playing: the hearts, the coins, the explosion, the slash, and
  whoever's drawn in brown, red and skin."
  [[0x07 0x16 0x37]
   [0x05 0x07 0x37]])

(defn import-sprites
  "`only` is a vector of picture names (\"player-03\"), or nil for all that
  are in the game (see `in-game`)."
  [only]
  (let [art (sprites/import! pictures output
                             :only (or only (in-game))
                             ;; these are always loaded; everyone else brings what the
                             ;; second one doesn't have (see asset-tools.sprites)
                             :palettes shared-palettes
                             :shared #{:player :player-sword}
                             :own {:player 0 :player-sword 0}
                             ;; drawn over the rest of them, so their colors are loaded together
                             :parts {:denise-shorts :denise-body :ron-moustache :ron-body}
                             ;; tile 0 is the blank one (poco.core/tiles), so ours start at 1
                             :first-tile 1)]
    (println (count (:frames art)) "frames:" (mapv :name (:frames art)))
    (println (count (:tiles art)) "tiles;" (count (:palettes art)) "shared sprite palettes:"
             (mapv #(mapv (partial format "$%02X") %) (:palettes art)))
    (doseq [[who palettes] (:guests art)]
      (println "  " (name who) "brings:" (mapv #(mapv (partial format "$%02X") %) palettes)))
    (println "wrote" output)
    art))

(def assets "resources/assets")

(defn- read-edn [file] (edn/read-string (slurp (io/file assets file))))

(defn import-tiles
  "Read the cells of the sheets (the PNGs that tiles.edn's and creatures.edn's
  :sheets name) that their drawings come from, and write what's in them to
  sheets.edn. Options
  as for asset-tools.sheets/import-cells: `:nearest? true` takes the closest
  of a palette's colors for pixels that aren't exactly one."
  [options]
  (let [tiles (read-edn "tiles.edn")
        creatures (read-edn "creatures.edn")
        cells (sheets/import-cells (merge {:dir assets
                                           :sheets (merge (:sheets tiles) (:sheets creatures))
                                           :assets (concat (:metatiles tiles) (:drawings creatures))
                                           :palettes (read-edn "palettes.edn")
                                           :backdrop (:backdrop tiles)}
                                          options))
        out (str assets "/sheets.edn")]
    (sheets/write-cells! out cells
                         (str ";; GENERATED by `clojure -T:build tiles` (poco.import) from the tilesheets:\n"
                              ";; what's in the cells that tiles.edn uses. Change the pictures, not this.\n"))
    (println (reduce + (map count (vals cells))) "tiles from" (count cells) "sheet(s); wrote" out)
    cells))

(defn import-pictures
  "Cut the pictures that tiles.edn's :pictures lists (houses, drawn whole on a
  canvas) into blocks, and write them to pictures.edn. Each is also drawn in
  target/pictures, with its blocks numbered, and any that can't be used in red."
  []
  (let [tiles (read-edn "tiles.edn")
        marked "target/pictures"
        made (pictures/import-pictures {:dir assets
                                        :specs (:pictures tiles)
                                        :palettes (read-edn "palettes.edn")
                                        :backdrop (:backdrop tiles)
                                        :marked marked})
        out (str assets "/pictures.edn")]
    (pictures/write-pictures! out made
                              (str ";; GENERATED by `clojure -T:build pictures` (poco.import) from the pictures in\n"
                                   ";; tiles.edn's :pictures. Change the drawings, not this.\n"))
    (doseq [[id {[cols rows] :size n :tiles}] (sort-by key made)]
      (println (str (name id) ": " cols " by " rows " blocks, " n " different tiles; see " marked "/" (name id) ".png")))
    (println "wrote" out)
    made))

(defn- gpl
  "A palette file in the GIMP format, which Aseprite opens (Palette > Preset >
  Open Palette): `entries` are [name color-number], in the colors Aseprite
  uses for them (the ones `import-tiles` reads)."
  [title entries]
  (str "GIMP Palette\nName: " title "\nColumns: 4\n#\n"
       (apply str (for [[n c] entries
                        :let [[r g b] (palette/rgb-palette-aseprite (palette/color c))]]
                    (format "%3d %3d %3d  %s ($%02X)\n" r g b n (palette/color c))))))

(def check-script
  "The LibreSprite script that checks a drawing of a house."
  "libresprite/nes-check.js")

(defn- write-check-colors!
  "Put the game's palettes in `check-script`, between its marks: the ones every
  street has, and the houses' (the ones that tiles.edn's :pictures use, besides)."
  [palettes {:keys [backdrop palette-sets pictures]}]
  (let [hex (fn [c] (let [[r g b] (palette/rgb-palette-aseprite (palette/color c))] (format "%02x%02x%02x" r g b)))
        used (distinct (mapcat :palettes pictures))
        streets (for [{names :palettes} (vals palette-sets) :when (some (set names) used)] names)
        always (filter (fn [n] (every? #(some #{n} %) streets)) (first streets))
        table (fn [names]
                (str "{" (str/join "," (for [n names]
                                         (str "\n    \"" (name n) "\": [" (str/join ", " (map #(str "\"" (hex %) "\"") (palettes n))) "]")))
                     "\n  }"))
        made (str "const GAME = {\n  backdrop: \"" (hex backdrop) "\",\n  always: " (table always)
                  ",\n  house: " (table (remove (set always) used)) "\n};\n")
        script (slurp check-script)
        new (str/replace script #"(?s)const GAME = \{.*?\};\n(?=// END GENERATED)" (str/re-quote-replacement made))]
    (when-not (str/includes? script "// END GENERATED")
      (throw (ex-info (str check-script " has lost its GENERATED marks") {})))
    (spit check-script new)
    (println "wrote the colors in" check-script)))

(defn export-palettes
  "Write the game's palettes as files Aseprite can open, into
  resources/assets/palettes: one for each palette of palettes.edn (the
  backdrop first, since tiles are drawn on it, then its three colors) and
  poco-all.gpl, with every color the game uses. Pare Aseprite's 64 colors down
  to just these, and nothing you draw can be a color the importer refuses.
  The colors in `check-script` are written too."
  []
  (let [palettes (read-edn "palettes.edn")
        tiles (read-edn "tiles.edn")
        dir (io/file assets "palettes")
        backdrop (:backdrop tiles)
        write! (fn [name title entries]
                 (spit (io/file dir (str name ".gpl")) (gpl title entries)))]
    (.mkdirs dir)
    (doseq [[n colors] palettes]
      (write! (str "poco-" (name n)) (str "Poco " (name n))
              (cons ["backdrop" backdrop] (map-indexed (fn [i c] [(str (name n) " " (inc i)) c]) colors))))
    (let [all (distinct (cons backdrop (concat [:black :white] (mapcat val palettes))))]
      (write! "poco-all" "Poco: every color" (for [c all] [(if (keyword? c) (name c) "") c])))
    (println "wrote" (inc (count palettes)) "palette files in" (str dir))
    (write-check-colors! palettes tiles)))

;; ---------------------------------------------------------------------------
;; Music

(def music-dir "resources/assets/music")

(defn import-music
  "Turn the MIDI files in resources/assets/music into songs.edn (see
  poco.music and asset-tools.midi), saying what became of each. With the
  settings in music/music.edn, if it's there."
  ([] (import-music {:from music-dir :to (str assets "/songs.edn")}))
  ([{:keys [from to]}]
   (let [settings-file (io/file from "music.edn")
         settings (if (.exists settings-file) (edn/read-string (slurp settings-file)) {})
         places (map first @(requiring-resolve 'poco.music/places))
         files (->> (.listFiles (io/file from))
                    (filter #(re-find #"(?i)\.midi?$" (.getName %)))
                    (sort-by #(.getName %)))
         place-of #(keyword (str/lower-case (str/replace (.getName %) #"(?i)\.midi?$" "")))
         songs (into (sorted-map)
                     (for [file files
                           :let [place (place-of file)]]
                       (do
                         (println (str (.getName file) ":"))
                         (if-not (some #{place} places)
                           (println "  Left out: nothing plays it. The names are" (str (str/join ", " (map #(str (name %) ".mid") places)) "."))
                           (let [{:keys [notes report]} (try (midi/tune (midi/read-file file) (get settings place {}))
                                                             (catch Exception e
                                                               (throw (ex-info (str (.getName file) ": " (ex-message e)) {:file (str file)} e))))]
                             (doseq [line report] (println " " line))
                             [place notes])))))]
     (doseq [place (keys settings) :when (not (songs place))]
       (println (str "music.edn has settings for " place ", but there's no " (name place) ".mid.")))
     (when (empty? files) (println "There are no MIDI files in" (str from ".")))
     (spit to (str ";; The game's music. Made by `clojure -T:build music` from the MIDI files in\n"
                   ";; resources/assets/music: change those, not this.\n"
                   "{" (str/join "\n " (for [[place notes] songs]
                                        (str place "\n [" (str/join "\n  " (map #(str/join " " (map pr-str %)) (partition-all 8 notes))) "]")))
                   "}\n"))
     (println "Wrote" to)
     songs)))
