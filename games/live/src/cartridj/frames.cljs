(ns cartridj.frames
  "A headless frame runner: play a ROM on nes-cljs's console (nes.machine:
  its CPU and its PPU, no browser) for some frames, with buttons pressed
  as a script says, and keep the pictures. Then save them as PNG files,
  or compare them with PNG files saved earlier ('reference frames').

  It's how a change to a game, or a hot-swap (cartridj.hotswap), can be
  checked by what it puts on the screen, with nobody watching.

    (def m (machine (:rom (hopper.core/build))))
    (run! m [[30 #{}] [2 #{:start}] [60 #{:right}]])   ; 92 frames
    (write-png! \"hopper-92.png\" (picture m))
    (differences (picture m) (read-png \"hopper-92.png\"))   ; => 0

  A script is a list of steps, [frames buttons]: hold these buttons
  (controller 1: :a :b :select :start :up :down :left :right) for this
  many frames. #{} is no buttons.

  Node only (the PNG files use Node's fs and zlib). Nothing in nes-cljs
  or in the games changes: this only drives nes.machine from outside."
  (:refer-clojure :exclude [run!])
  (:require [nes.machine :as machine]))

;; Node's own modules, by js/require: the games' test build bundles npm
;; packages itself (:js-provider :shadow), which leaves Node's out
(def ^:private fs (js/require "fs"))
(def ^:private path (js/require "path"))
(def ^:private zlib (js/require "zlib"))

(def width 256)
(def height 240)

(def buttons [:a :b :select :start :up :down :left :right])

;; ---------------------------------------------------------------------------
;; Running

(defn machine
  "A console, switched on, with the cartridge in `rom` (the .nes file's
  bytes: a vector of numbers, or a Uint8Array)."
  [rom]
  (machine/create (js/Uint8Array.from rom)))

(defn hold!
  "Hold exactly `pressed` (a set of buttons) on controller 1, letting go
  of the rest."
  [m pressed]
  (doseq [b buttons] (machine/button! m 1 b (contains? pressed b))))

(defn frame!
  "Run `m` to the end of its next picture. Throws if a breakpoint stops it
  (none are set unless you set them)."
  [m]
  (when-let [hit (machine/frame! m)]
    (throw (ex-info "A breakpoint stopped the frame runner" {:hit hit}))))

(defn picture
  "A copy of `m`'s current picture: 256x240 colors, 0x00BBGGRR."
  [m]
  (machine/picture! m (js/Uint32Array. (* width height))))

(defn run!
  "Play `script` on `m` (see the namespace docstring). `on-frame`, if
  given, is called after every frame with the frame's number, counting
  from 1 for the first frame of this script. Returns the number of frames
  run."
  ([m script] (run! m script nil))
  ([m script on-frame]
   (reduce (fn [n [frames pressed]]
             (hold! m (set pressed))
             (dotimes [i frames]
               (frame! m)
               (when on-frame (on-frame (+ n i 1))))
             (+ n frames))
           0 script)))

(defn frames
  "Play `script` on `m`, and keep the pictures of the frames numbered in
  `wanted` (counted as `run!` counts them). Returns {frame-number picture}."
  [m script wanted]
  (let [wanted (set wanted), out (atom {})]
    (run! m script (fn [n] (when (wanted n) (swap! out assoc n (picture m)))))
    @out))

;; ---------------------------------------------------------------------------
;; PNG files: 8-bit RGB, written with no filtering; read with any of the
;; five filters, so a reference frame touched up in an image editor still
;; reads.

(def ^:private crc-table
  (let [t (js/Int32Array. 256)]
    (dotimes [n 256]
      (aset t n (loop [c n, k 0]
                  (if (= k 8) c
                      (recur (if (odd? c) (bit-xor 0xEDB88320 (unsigned-bit-shift-right c 1))
                                 (unsigned-bit-shift-right c 1))
                             (inc k))))))
    t))

(defn- crc32 [^js bytes]
  (let [c (reduce (fn [c b] (bit-xor (aget crc-table (bit-and (bit-xor c b) 0xFF))
                                     (unsigned-bit-shift-right c 8)))
                  -1 (array-seq bytes))]
    (unsigned-bit-shift-right (bit-xor c -1) 0)))

(defn- u32-bytes [n]
  [(bit-and (unsigned-bit-shift-right n 24) 0xFF) (bit-and (unsigned-bit-shift-right n 16) 0xFF)
   (bit-and (unsigned-bit-shift-right n 8) 0xFF) (bit-and n 0xFF)])

(defn- png-chunk [kind ^js data]
  (let [type+data (js/Uint8Array.from (concat (map #(.charCodeAt kind %) (range 4)) (array-seq data)))]
    (js/Buffer.concat #js [(js/Buffer.from (clj->js (u32-bytes (.-length data))))
                           (js/Buffer.from type+data)
                           (js/Buffer.from (clj->js (u32-bytes (crc32 type+data))))])))

(defn png-bytes
  "`pic` (256x240 colors, as `picture` returns) as the bytes of a PNG file."
  [^js pic]
  (let [raw (js/Uint8Array. (* height (inc (* 3 width))))]
    (dotimes [y height]
      (let [row (* y (inc (* 3 width)))]
        (aset raw row 0)                ; filter: none
        (dotimes [x width]
          (let [c (aget pic (+ x (* y width)))
                i (+ row 1 (* 3 x))]
            (aset raw i (bit-and c 0xFF))
            (aset raw (+ i 1) (bit-and (unsigned-bit-shift-right c 8) 0xFF))
            (aset raw (+ i 2) (bit-and (unsigned-bit-shift-right c 16) 0xFF))))))
    (js/Buffer.concat
     #js [(js/Buffer.from #js [137 80 78 71 13 10 26 10])
          (png-chunk "IHDR" (js/Uint8Array.from (clj->js (concat (u32-bytes width) (u32-bytes height)
                                                             [8 2 0 0 0]))))  ; 8 bits, RGB
          (png-chunk "IDAT" (.deflateSync zlib raw))
          (png-chunk "IEND" (js/Uint8Array. 0))])))

(defn write-png!
  "Save `pic` as a PNG file at `file`, making its folder if need be."
  [file pic]
  (.mkdirSync fs (.dirname path file) #js {:recursive true})
  (.writeFileSync fs file (png-bytes pic))
  file)

(defn- paeth [a b c]
  (let [p (- (+ a b) c), pa (abs (- p a)), pb (abs (- p b)), pc (abs (- p c))]
    (cond (and (<= pa pb) (<= pa pc)) a
          (<= pb pc) b
          :else c)))

(defn- unfilter
  "Undo PNG's per-row filters, in place in `data`; returns the pixel rows
  as one array (`bpp` bytes a pixel)."
  [^js data w h bpp]
  (let [stride (* w bpp), out (js/Uint8Array. (* stride h))]
    (dotimes [y h]
      (let [f (aget data (* y (inc stride))), src (inc (* y (inc stride))), dst (* y stride)]
        (dotimes [i stride]
          (let [x (aget data (+ src i))
                a (if (>= i bpp) (aget out (+ dst (- i bpp))) 0)
                b (if (pos? y) (aget out (+ (- dst stride) i)) 0)
                c (if (and (pos? y) (>= i bpp)) (aget out (+ (- dst stride) (- i bpp))) 0)]
            (aset out (+ dst i)
                  (bit-and 0xFF (+ x (case f 0 0, 1 a, 2 b, 3 (quot (+ a b) 2), 4 (paeth a b c)
                                       (throw (ex-info (str "Unknown PNG filter " f) {}))))))))))
    out))

(defn read-png
  "A PNG file (8-bit RGB or RGBA, as `write-png!` writes or most image
  editors save) as a picture: 256x240 colors, 0x00BBGGRR."
  [file]
  (let [^js buf (.readFileSync fs file)
        u32 (fn [i] (.readUInt32BE buf i))]
    (loop [i 8, info nil, idat []]
      (let [len (u32 i), kind (.toString buf "ascii" (+ i 4) (+ i 8))
            data (.subarray buf (+ i 8) (+ i 8 len))]
        (case kind
          "IHDR" (recur (+ i 12 len) {:w (.readUInt32BE data 0) :h (.readUInt32BE data 4)
                                      :depth (aget data 8) :color (aget data 9)
                                      :interlace (aget data 12)} idat)
          "IDAT" (recur (+ i 12 len) info (conj idat data))
          "IEND" (let [{:keys [w h depth color interlace]} info
                       bpp ({2 3, 6 4} color)]
                   (when-not (and (= [w h] [width height]) (= 8 depth) bpp (zero? interlace))
                     (throw (ex-info (str file ": not a 256x240 8-bit RGB(A) PNG without interlacing") info)))
                   (let [rows (unfilter (.inflateSync zlib (js/Buffer.concat (clj->js idat))) w h bpp)
                         pic (js/Uint32Array. (* w h))]
                     (dotimes [p (* w h)]
                       (let [o (* p bpp)]
                         (aset pic p (bit-or (aget rows o)
                                             (bit-shift-left (aget rows (+ o 1)) 8)
                                             (bit-shift-left (aget rows (+ o 2)) 16)))))
                     pic))
          (recur (+ i 12 len) info idat))))))

;; ---------------------------------------------------------------------------
;; Comparing

(defn differences
  "How many pixels differ between two pictures."
  [^js a ^js b]
  (let [n (.-length a)]
    (loop [i 0, d 0]
      (if (< i n)
        (recur (inc i) (if (== (aget a i) (aget b i)) d (inc d)))
        d))))

(defn check-frames!
  "Compare the pictures in `pics` ({frame-number picture}, as `frames`
  returns) with the reference frames in folder `dir`, named
  <prefix>-<frame>.png. With `update?` true, or for a frame with no
  reference file yet, write the picture as the reference instead.
  Returns {frame-number {:file :differences n}} (or {:file :written true})."
  [pics dir prefix update?]
  (into (sorted-map)
        (for [[n pic] pics
              :let [file (.join path dir (str prefix "-" n ".png"))]]
          [n (if (or update? (not (.existsSync fs file)))
               (do (write-png! file pic) {:file file :written true})
               {:file file :differences (differences pic (read-png file))})])))
