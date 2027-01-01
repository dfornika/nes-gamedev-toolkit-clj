(ns build
  (:require [clojure.tools.build.api :as b]
            [clojure.java.io :as io]
            [cartridj.debug-info :as debug-info]
            [shroomie.import :as import]))

(def game 'io.github.dfornika/shroomie)
(def version "alpha")
(def roms-dir "target/roms")

(defn clean [_]
  (b/delete {:path roms-dir}))

(defn art
  "Turn the Aseprite files and the map in resources/assets (at the top of
  the repository) into src/cljc/shroomie/art.cljc. See shroomie.import."
  [_]
  (import/import!))

(defn- write-rom! [version options]
  ;; (loaded now, not when this file is: `art` has to run without it)
  (let [built ((requiring-resolve 'shroomie.core/build) options)
        path (str roms-dir "/" (name game) "-" version)]
    (.mkdirs (io/file roms-dir))
    (with-open [out (io/output-stream (str path ".nes"))]
      (.write out (byte-array (map unchecked-byte (:rom built)))))
    (spit (str path ".debug.edn") (debug-info/edn built))
    (println "Wrote" (str path ".nes"))
    (println " " (:free built) "of the program's 32768 bytes left")
    (doseq [{:keys [name size]} (:banks built)]
      (println " " (- 8192 size) "of 8192 left in the bank" name))))

(defn rom
  "The .nes file, and beside it the names an emulator's inspectors can
  show (labels, variables: see cartridj.debug-info)."
  [_]
  (write-rom! version {}))

(defn dev-rom
  "The same, with a level select after the title: see shroomie.levels."
  [_]
  (write-rom! "dev" {:dev true}))
