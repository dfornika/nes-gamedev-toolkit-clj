(ns asset-tools.ase
  "Reading Aseprite's own files (.ase, .aseprite; LibreSprite writes them
  too), so there's no PNG to export and forget. JVM only, like asset-tools.png,
  whose `read-image` this matches: what comes out is the same kind of map.

  A file is a header, then frames, each a list of *chunks*: one says what a
  layer is, one what the palette is, one (a *cel*) holds the pixels of one
  layer in one frame, squeezed with zlib. A picture is its visible layers'
  cels, one on top of the other. Hidden layers and reference layers (a photo
  to trace, say) are left out, as they are when Aseprite exports.

  The format: https://github.com/aseprite/aseprite/blob/main/docs/ase-file-specs.md"
  (:require [clojure.java.io :as io])
  (:import [java.nio ByteBuffer ByteOrder]
           [java.nio.file Files]
           [java.util.zip Inflater]))

(defn- u8 [^ByteBuffer b at] (bit-and (.get b (int at)) 0xFF))
(defn- u16 [^ByteBuffer b at] (bit-and (.getShort b (int at)) 0xFFFF))
(defn- s16 [^ByteBuffer b at] (.getShort b (int at)))
(defn- u32 [^ByteBuffer b at] (bit-and (.getInt b (int at)) 0xFFFFFFFF))

(defn- fail [file message]
  (throw (ex-info (str file ": " message) {:file (str file)})))

(defn- inflate
  "The `size` bytes that the zlib data from `at` up to `end` unpacks to."
  ^bytes [^ByteBuffer b at end size file]
  (let [out (byte-array size)
        inflater (doto (Inflater.) (.setInput (.array b) (int at) (int (- end at))))]
    (try
      (loop [n 0]
        (if (= n size)
          out
          (let [got (.inflate inflater out n (- size n))]
            (if (pos? got) (recur (+ n got)) (fail file "a layer's pixels are cut short")))))
      (finally (.end inflater)))))

(defn- chunks
  "The chunks of the frame at `at`, as [{:type :at :end}] (:at is where its data starts)."
  [b at]
  (let [old (u16 b (+ at 6))
        new (u32 b (+ at 12))]
    (loop [n (if (zero? new) old new), at (+ at 16), found []]
      (if (zero? n)
        found
        (let [size (u32 b at)]
          (recur (dec n) (+ at size)
                 (conj found {:type (u16 b (+ at 4)) :at (+ at 6) :end (+ at size)})))))))

(defn- read-palette
  "`palette` ({index [r g b a]}) with a palette chunk's colors added."
  [palette b at]
  (let [first-color (u32 b (+ at 4)), last-color (u32 b (+ at 8))]
    (loop [i first-color, at (+ at 20), palette palette]
      (if (> i last-color)
        palette
        (let [named? (odd? (u16 b at))]
          (recur (inc i)
                 (+ at 6 (if named? (+ 2 (u16 b (+ at 6))) 0))
                 (assoc palette i (mapv #(u8 b (+ at 2 %)) (range 4)))))))))

(defn- read-old-palette
  "The same, from the kind of palette chunk older files have."
  [b at]
  (loop [packets (u16 b at), at (+ at 2), i 0, palette {}]
    (if (zero? packets)
      palette
      (let [i (+ i (u8 b at))
            n (let [n (u8 b (inc at))] (if (zero? n) 256 n))]
        (recur (dec packets) (+ at 2 (* 3 n)) (+ i n)
               (into palette (for [k (range n)]
                               [(+ i k) (conj (mapv #(u8 b (+ at 2 (* 3 k) %)) (range 3)) 255)])))))))

(defn- read-layers
  "Which layers show, in order: [{:visible? :opacity}]. A layer in a hidden group is hidden."
  [b layer-chunks opacity?]
  (first
   (reduce (fn [[layers groups] {:keys [at]}]
             (let [flags (u16 b at)
                   level (u16 b (+ at 4))
                   above (take level groups)   ; the groups this layer is in: is each one showing?
                   visible? (and (odd? flags) (zero? (bit-and flags 64)) (every? true? above))]
               [(conj layers {:visible? visible? :opacity (if opacity? (u8 b (+ at 12)) 255)})
                (conj (vec above) (odd? flags))]))
           [[] []]
           layer-chunks)))

(defn read-image
  "The first frame of an Aseprite file (or frame `frame`, from 0) as {:width
  :height :pixels}, where :pixels is a vector of rows of [red green blue
  alpha], each 0 to 255."
  ([path] (read-image path 0))
  ([path frame]
   (let [b (.order (ByteBuffer/wrap (Files/readAllBytes (.toPath (io/file path)))) ByteOrder/LITTLE_ENDIAN)
         _ (when-not (and (>= (.capacity b) 128) (= 0xA5E0 (u16 b 4)))
             (fail path "this isn't an Aseprite file"))
         frame-count (u16 b 6)
         width (u16 b 8), height (u16 b 10), depth (u16 b 12)
         clear-index (u8 b 28)
         _ (when-not (< -1 frame frame-count)
             (fail path (str "there's no frame " frame ": it has " frame-count)))
         frames (loop [n frame-count, at 128, found []]
                  (if (zero? n) found (recur (dec n) (+ at (u32 b at)) (conj found (chunks b at)))))
         of-type (fn [type cs] (filter #(= type (:type %)) cs))
         ;; both are in the first frame, whichever frame is wanted
         layers (read-layers b (of-type 0x2004 (first frames)) (odd? (u32 b 14)))
         palette (if-let [new (seq (of-type 0x2019 (first frames)))]
                   (reduce (fn [p {:keys [at]}] (read-palette p b at)) {} new)
                   (reduce (fn [p {:keys [at]}] (into p (read-old-palette b at))) {} (of-type 0x0004 (first frames))))
         bytes-each (quot depth 8)
         color-at (fn [^bytes data i]
                    (let [byte-at #(bit-and (aget data (+ (* i bytes-each) %)) 0xFF)]
                      (case (int depth)
                        8 (let [c (byte-at 0)] (if (= c clear-index) [0 0 0 0] (get palette c [0 0 0 255])))
                        16 (let [v (byte-at 0)] [v v v (byte-at 1)])
                        32 (mapv byte-at (range 4)))))
         cel (fn cel [{:keys [at end]}]
               (let [type (u16 b (+ at 7))
                     layer (u16 b at)]
                 (case (int type)
                   ;; the same as this layer's cel in another frame
                   1 (let [other (u16 b (+ at 16))]
                       (cel (first (filter #(= layer (u16 b (:at %))) (of-type 0x2005 (nth frames other))))))
                   (0 2) (let [w (u16 b (+ at 16)), h (u16 b (+ at 18))
                               size (* w h bytes-each)]
                           {:layer layer :x (s16 b (+ at 2)) :y (s16 b (+ at 4)) :w w :h h :opacity (u8 b (+ at 6))
                            :data (if (= 2 type)
                                    (inflate b (+ at 20) end size path)
                                    (java.util.Arrays/copyOfRange (.array b) (int (+ at 20)) (int (+ at 20 size))))})
                   (fail path "a tilemap layer can't be read: turn it into a normal layer (Layer > Convert To)"))))
         over (fn [[_ _ _ under :as below] [r g b a] opacity]
                (let [a (quot (* a opacity) 255)]
                  ;; no blending: art for the NES is all or nothing. A half see-through
                  ;; pixel over nothing stays one, for whoever's asking to complain about
                  (cond (zero? a) below
                        (or (= 255 a) (zero? under)) [r g b a]
                        :else [r g b 254])))
         pixels (reduce
                 (fn [pixels chunk]
                   (let [{:keys [visible? opacity]} (nth layers (u16 b (:at chunk)))]
                     (if-not visible?
                       pixels
                       (let [{:keys [x y w h data] cel-opacity :opacity} (cel chunk)
                             opacity (quot (* opacity cel-opacity) 255)]
                         (reduce (fn [pixels i]
                                   (let [px (+ x (mod i w)), py (+ y (quot i w))]
                                     (if (and (< -1 px width) (< -1 py height))
                                       (update pixels (+ (* py width) px) over (color-at data i) opacity)
                                       pixels)))
                                 pixels (range (* w h)))))))
                 (vec (repeat (* width height) [0 0 0 0]))
                 (sort-by #(u16 b (:at %)) (of-type 0x2005 (nth frames frame))))]
     {:width width :height height
      :pixels (mapv vec (partition width pixels))})))

(defn- read-tags
  "The animation tags in a tags chunk, frames counted from 0: [{:name :from :to}]."
  [^ByteBuffer b at]
  (loop [n (u16 b at), at (+ at 10), tags []]
    (if (zero? n)
      tags
      (let [size (u16 b (+ at 17))]
        (recur (dec n) (+ at 19 size)
               (conj tags {:name (String. (.array b) (int (+ at 19)) (int size) "UTF-8")
                           :from (u16 b at) :to (u16 b (+ at 2))}))))))

(defn read-animation
  "What an Aseprite file says about its frames: {:times [how many milliseconds each one
  shows for] :tags [{:name :from :to}]}, :from and :to being its first and last frames,
  counted from 0 (as `read-image` counts them; Aseprite shows them from 1)."
  [path]
  (let [b (.order (ByteBuffer/wrap (Files/readAllBytes (.toPath (io/file path)))) ByteOrder/LITTLE_ENDIAN)]
    (when-not (and (>= (.capacity b) 128) (= 0xA5E0 (u16 b 4)))
      (fail path "this isn't an Aseprite file"))
    (let [starts (vec (take (u16 b 6) (iterate #(+ % (u32 b %)) 128)))]
      {:times (mapv #(u16 b (+ % 8)) starts)
       :tags (vec (for [{:keys [type at]} (chunks b (first starts)), :when (= 0x2018 type), tag (read-tags b at)] tag))})))
