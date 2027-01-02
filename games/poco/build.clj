(ns build
  (:require [clojure.tools.build.api :as b]
            [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [poco.import :as import]
            [cartridj.debug-info :as debug-info]
            [cartridj.rom-edn :refer [container]])
  (:import [java.security MessageDigest]))

(def game 'io.github.dfornika/legend-of-poco)
(def version "alpha")
(def basis (delay (b/create-basis {:project "deps.edn"})))
(def roms-dir "target/roms")
(def rom-path (format (str roms-dir "/%s-%s.nes") (name game) version))
(def debug-path (format (str roms-dir "/%s-%s.debug.edn") (name game) version))
(def rom-edn-path (format (str roms-dir "/%s-%s.nes.edn") (name game) version))
(def cartridge-edn-path (format (str roms-dir "/%s-%s.cartridge.edn") (name game) version))

(defn- build-game
  "The game's cartridge. (The game is loaded now, not when this file is: the
  import tasks have to run when the game can't be loaded, because its art
  is what they make.)"
  []
  ((requiring-resolve 'poco.core/build)))

(defn- check-map
  "poco.check/report, loaded only now, for the same reason."
  []
  ((requiring-resolve 'poco.check/report)))

(defn clean [_]
  (b/delete {:path roms-dir}))

(defn rom-edn
  [_]
  (let [cartridge (build-game)
        rom-bytes (:rom cartridge)
        container (container rom-bytes)]
    (.mkdirs (io/file roms-dir))
    (with-open [w (io/writer cartridge-edn-path)]
      (pprint/pprint cartridge w))
    (with-open [w (io/writer rom-edn-path)]
      (pprint/pprint container w))))

(defn check
  "Look over the map for mistakes (poco.check)."
  [_]
  (check-map))

(defn- sha1
  "The SHA-1 of a .nes file's bytes without the 16-byte header, as hex: how nes-cljs tells ROMs apart."
  [^bytes ines-bytes]
  (let [digest (.digest (doto (MessageDigest/getInstance "SHA-1")
                          (.update ines-bytes 16 (- (alength ines-bytes) 16))))]
    (apply str (map #(format "%02x" %) digest))))

(defn rom
  "The .nes file, and beside it its names file: what an emulator's inspectors can show
  (labels, variables: see cartridj.debug-info), and which build they're for."
  [_]
  (check-map)
  (let [cartridge (build-game)
        ines-bytes (byte-array (map unchecked-byte (:rom cartridge)))]
    (.mkdirs (io/file roms-dir))
    (with-open [out (io/output-stream rom-path)]
      (.write out ines-bytes))
    (spit debug-path (debug-info/edn (assoc cartridge :sha1 (sha1 ines-bytes))))
    (println "Wrote" rom-path "and" debug-path)))

(defn import
  "Turn the pictures in resources/assets/sprites/player into player.edn (see
  poco.import). `:only [\"player-03\"]` imports just those."
  [{:keys [only]}]
  (import/import-sprites only))

(defn tiles
  "Turn the cells of the tilesheets (resources/assets/tiles/*.png) that
  tiles.edn uses into resources/assets/sheets.edn (see poco.import).
  `:nearest? true` takes the closest of a palette's colors for pixels
  that aren't exactly one."
  [opts]
  (import/import-tiles (select-keys opts [:nearest?])))

(defn pictures
  "Cut the pictures drawn whole (:pictures in tiles.edn) into blocks, in
  resources/assets/pictures.edn (see poco.import/import-pictures)."
  [_]
  (import/import-pictures))

(defn title
  "Turn the title picture (resources/assets/title/title.png) into tiles (see poco.import/import-title)."
  [_]
  (import/import-title))

(defn palettes
  "Write the game's palettes as Aseprite palette files (poco.import/export-palettes)."
  [_]
  (import/export-palettes))

(defn music
  "Turn the MIDI files in resources/assets/music into songs.edn (see
  poco.import/import-music, and the README there)."
  [_]
  (import/import-music))
