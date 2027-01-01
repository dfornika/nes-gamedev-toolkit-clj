(ns build
  (:require [clojure.tools.build.api :as b]
            [clojure.java.io :as io]
            [cartridj.debug-info :as debug-info]
            [shroomie.import :as import]))

(def game 'io.github.dfornika/shroomie)
(def version "alpha")
(def roms-dir "target/roms")
(def rom-path (format (str roms-dir "/%s-%s.nes") (name game) version))
(def debug-path (format (str roms-dir "/%s-%s.debug.edn") (name game) version))

(defn clean [_]
  (b/delete {:path roms-dir}))

(defn art
  "Turn the Aseprite files and the map in resources/assets (at the top of
  the repository) into src/cljc/shroomie/art.cljc. See shroomie.import."
  [_]
  (import/import!))

(defn rom
  "The .nes file, and beside it the names an emulator's inspectors can
  show (labels, variables: see cartridj.debug-info)."
  [_]
  ;; (loaded now, not when this file is: `art` has to run without it)
  (let [built ((requiring-resolve 'shroomie.core/build))]
    (.mkdirs (io/file roms-dir))
    (with-open [out (io/output-stream rom-path)]
      (.write out (byte-array (map unchecked-byte (:rom built)))))
    (spit debug-path (debug-info/edn built))
    (println "Wrote" rom-path)))
