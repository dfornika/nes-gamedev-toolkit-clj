(ns cartridj.demo
  "A page that shows hot-swapping (cartridj.hotswap) with nobody at a
  REPL: Star Hopper plays on nes-cljs's console, and a button swaps in a
  second build of it (a faster run, the hopper in new colors) while it
  runs. The game carries on from where it was: same score, same spot,
  same frame count. The panel under the picture shows those numbers
  just before and just after each swap.

  Both builds are made in the page when it opens, by the same code that
  builds the ROM (hopper.core/build, cartridj), so there's nothing to
  download but this script.

  Its own build (:demo in shadow-cljs.edn, the :demo alias in deps.edn),
  published to GitHub Pages by .github/workflows/site.yml. Nothing else
  uses it: no game, no part of cartridj and nothing in nes-cljs changes
  because of it.

    npm run demo     ; from games/: builds target/demo/public"
  (:require [cartridj.hotswap :as hotswap]
            [cartridj.palette :as palette]
            [hopper.core :as hopper]
            [nes.machine :as machine]
            [platform-kit.core :as kit]))

;; ---------------------------------------------------------------------------
;; The two builds

(def faster-game
  "Star Hopper with twice the run speed, and the hopper in the stars'
  colors, so the swap shows."
  (assoc hopper/game
         :run-speed 3
         :palettes (palette/palettes
                    {:backdrop   :black
                     :background [[:white :light-gray :gray]
                                  [:dark-gray :gray :light-gray]
                                  [:dark-cyan :cyan :pale-cyan]]
                     :sprites    [[:light-orange :pale-yellow :white]
                                  [:light-orange :pale-yellow :white]
                                  [:black :red :white]]})))

(def versions
  {:original {:label "original" :other :faster}
   :faster   {:label "faster, new colours" :other :original}})

;; ---------------------------------------------------------------------------
;; Reading the game's variables, by the names in the build

(defn- addr [build k] (get-in build [:memory :symbols k]))

(defn- peek-var [m build k] (aget (:ram m) (addr build k)))

(defn- player-x [m build]
  (let [a (addr build :player/x), ram (:ram m)]
    (+ (aget ram (+ a 1)) (* 256 (aget ram (+ a 2))))))

(defn- score [m build]
  (let [a (addr build :score), ram (:ram m)]
    (+ (* 100 (aget ram a)) (* 10 (aget ram (+ a 1))) (aget ram (+ a 2)))))

(defn- state-name
  "The runtime's current state (:title, :playing, :game-over), by the
  names in the build's enum."
  [m build]
  (let [rt (some #(when (= :rt (:name %)) %) (get-in build [:memory :variables]))
        ;; :rt is a struct: its type is [:struct [[field type] ...]]
        t (some (fn [[k t]] (when (= :state k) t)) (second (:type rt)))
        n (peek-var m build :rt/state)]
    (if (and (vector? t) (= :enum (first t))) (get (second t) n n) n)))

(defn- state-str [s] (if (keyword? s) (name s) (str s)))

(defn- snapshot [m build]
  {:score (score m build)
   :x (player-x m build)
   :frame (peek-var m build :rt/frame)
   :state (state-name m build)})

;; ---------------------------------------------------------------------------
;; State of the page

(defonce app (atom nil))
;; {:m machine, :builds {:original b :faster b}, :version kw, :frames n,
;;  :auto? bool, :touch #{buttons}, :keys #{buttons}, :swaps n,
;;  :last {:before snap :after snap :report r :from kw :to kw}}

(def ^:private width 256)
(def ^:private height 240)

(defn- $ [id] (.getElementById js/document id))

(defn- set-text! [id s] (when-let [el ($ id)] (set! (.-textContent el) s)))

;; ---------------------------------------------------------------------------
;; Auto-play: something happens without a gamepad

(def ^:private walker-type
  "The pool's type number for a spiky walker (platform-kit's pool has
  [:pickup :walker], numbered from 1)."
  2)

(defn- spike-ahead?
  "Is a spiky walker just ahead of the hopper, at about its height?"
  [m build x dir]
  (let [ram (:ram m)
        y (aget ram (inc (addr build :player/y)))
        [types xs ys] (map #(addr build %) [:thing/type :thing/x :thing/y])]
    (some (fn [i]
            (when (== walker-type (aget ram (+ types i)))
              (let [ahead (if (= dir :right)
                            (- (aget ram (+ xs i)) x)
                            (- x (aget ram (+ xs i))))]
                (and (< -8 ahead 44) (< (abs (- (aget ram (+ ys i)) y)) 20)))))
          (range 12))))

(defn ^:export debug-info
  "What auto-play sees (for checking it from a browser's console)."
  []
  (when-let [{:keys [m builds version dir]} @app]
    (let [b (builds version), ram (:ram m)
          [types xs ys] (map #(addr b %) [:thing/type :thing/x :thing/y])]
      (clj->js {:state (state-str (state-name m b)) :x (player-x m b)
                :y (aget ram (inc (addr b :player/y))) :dir dir
                :ahead (boolean (spike-ahead? m b (player-x m b) (or dir :right)))
                :things (vec (for [i (range 12) :when (pos? (aget ram (+ types i)))]
                               [(aget ram (+ types i)) (aget ram (+ xs i)) (aget ram (+ ys i))]))}))))

(defn- auto-buttons
  "The buttons the demo player holds this frame: run to one wall and
  back, turn away from spikes, and jump now and then to reach the girders."
  [{:keys [m builds version frames] :as st}]
  (let [b (builds version)
        state (state-name m b)
        x (player-x m b)
        dir (or (:dir st) :right)
        dir (cond (< x 40) :right (> x 200) :left :else dir)
        other ({:right :left :left :right} dir)
        ;; a spike ahead: turn round (a jump often hits the girder above),
        ;; unless there's one that way too
        danger? (spike-ahead? m b x dir)
        dir (if (and danger? (not (spike-ahead? m b x other))) other dir)]
    (swap! app assoc :dir dir)
    (case state
      :playing (cond-> #{dir}
                 ;; jump now and then, to get up onto the girders; with
                 ;; spikes both ways, jump and hope
                 (if danger? (< (mod frames 8) 5) (< (mod frames 80) 14))
                 (conj :a))
      ;; the title and game over: press Start now and then
      (if (< (mod frames 60) 4) #{:start} #{}))))

(def ^:private all-buttons [:a :b :select :start :up :down :left :right])

(defn- hold! [m pressed]
  (doseq [b all-buttons] (machine/button! m 1 b (contains? pressed b))))

;; ---------------------------------------------------------------------------
;; Drawing

(defonce ^:private screen (atom nil))

(defn- attach-canvas! []
  (let [canvas ($ "screen")
        ctx (.getContext canvas "2d")
        image (.createImageData ctx width height)]
    (reset! screen {:ctx ctx :image image
                    :pixels (js/Uint32Array. (.. image -data -buffer))
                    :frame (js/Uint32Array. (* width height))})))

(defn- draw! [m]
  (let [{:keys [ctx image ^js pixels ^js frame]} @screen]
    (machine/picture! m frame)
    ;; 0x00BBGGRR -> the canvas's R, G, B, A bytes (0xAABBGGRR)
    (dotimes [i (* width height)]
      (aset pixels i (bit-or 0xFF000000 (aget frame i))))
    (.putImageData ctx image 0 0)))

(defn- pad3 [n] (let [s (str n)] (str (subs "000" (count s)) s)))

(defn- show-status! []
  (let [{:keys [m builds version frames auto? swaps]} @app
        b (builds version)
        snap (snapshot m b)]
    (set-text! "version" (:label (versions version)))
    (set-text! "score" (pad3 (:score snap)))
    (set-text! "x" (str (:x snap)))
    (set-text! "game-frame" (str (:frame snap)))
    (set-text! "frames" (str frames))
    (set-text! "swaps" (str swaps))
    (set-text! "auto" (if auto? "Auto-play: on" "Auto-play: off"))
    (set-text! "swap" (if (= version :original)
                        "Swap in the faster build"
                        "Swap the original back"))
    (.setAttribute (.-body js/document) "data-version" (name version))
    (.setAttribute (.-body js/document) "data-swaps" (str swaps))
    (.setAttribute (.-body js/document) "data-state" (state-str (:state snap)))))

(defn- row [label before after]
  (str "<tr><th>" label "</th><td>" before "</td><td>" after "</td><td>"
       (if (= before after) "kept" "changed") "</td></tr>"))

(defn- show-proof! []
  (when-let [{:keys [before after report from to]} (:last @app)]
    (set! (.-innerHTML ($ "proof"))
          (str "<p>Swapped from the " (:label (versions from)) " build to the "
               (:label (versions to)) " build, without a reset. Just before and just after:</p>"
               "<table><tr><th></th><th>before</th><th>after</th><th></th></tr>"
               (row "Score" (pad3 (:score before)) (pad3 (:score after)))
               (row "Hopper's x" (:x before) (:x after))
               (row "Game's frame counter" (:frame before) (:frame after))
               (row "Game state" (state-str (:state before)) (state-str (:state after)))
               "</table>"
               "<p class=\"small\">" (count (:copied report)) " variables copied by name, "
               (count (:rebased report)) " pointers moved to the new ROM, "
               (count (:defaulted report)) " reset to 0. The new program, tiles and palettes "
               "went into the running console in place.</p>"))))

;; ---------------------------------------------------------------------------
;; Running

(defn- frame! []
  (let [{:keys [m auto? touch keys] :as st} @app
        pressed (if auto? (auto-buttons st) (into touch keys))]
    (hold! m pressed)
    (machine/frame! m)
    (swap! app update :frames inc)))

(defonce ^:private clock (atom {:last nil :owed 0}))

(defn- tick [now]
  (let [{:keys [last owed]} @clock
        dt (if last (min 100 (- now last)) 0)
        owed (+ owed (/ (* dt 60) 1000))
        n (min 4 (js/Math.floor owed))]
    (reset! clock {:last now :owed (- owed n)})
    (when (and @app (pos? n))
      (dotimes [_ n] (frame!))
      (draw! (:m @app))
      (show-status!)))
  (js/requestAnimationFrame tick))

(defn swap-version!
  "Swap the other build into the running console."
  []
  (when-let [{:keys [m builds version]} @app]
    (let [to (:other (versions version))
          old (builds version), new (builds to)
          ;; the swap first runs on to the top of the main loop; read
          ;; the numbers there, so "before" is where the swap happened
          _ (hotswap/to-frame-boundary! m (get-in old [:labels :main]))
          before (snapshot m old)
          report (hotswap/swap! m old new)
          after (snapshot m new)]
      (swap! app #(-> %
                      (assoc :version to
                             :last {:before before :after after :report report :from version :to to})
                      (update :swaps inc)))
      (show-proof!)
      (draw! m)
      (show-status!))))

;; ---------------------------------------------------------------------------
;; Controls

(defn- set-auto! [on?]
  (swap! app assoc :auto? on? :touch #{} :keys #{}))

(defn- hold-button! [b down?]
  (when (:auto? @app) (set-auto! false))
  (swap! app update :touch (if down? #(conj % b) #(disj % b))))

(defn- wire-pad! []
  (doseq [^js el (array-seq (.querySelectorAll js/document "[data-button]"))]
    (let [b (keyword (.getAttribute el "data-button"))
          down (fn [^js e] (.preventDefault e) (.add (.-classList el) "down") (hold-button! b true))
          up (fn [^js e] (.preventDefault e) (.remove (.-classList el) "down") (hold-button! b false))]
      (.addEventListener el "pointerdown" down)
      (.addEventListener el "pointerup" up)
      (.addEventListener el "pointercancel" up)
      (.addEventListener el "pointerleave" up)
      (.addEventListener el "contextmenu" #(.preventDefault %)))))

(def ^:private key-buttons
  {"ArrowLeft" :left "ArrowRight" :right "ArrowUp" :up "ArrowDown" :down
   "z" :a "x" :b " " :a "Enter" :start "Shift" :select})

(defn- wire-keys! []
  (.addEventListener js/window "keydown"
                     (fn [^js e]
                       (when-let [b (key-buttons (.-key e))]
                         (.preventDefault e)
                         (when (:auto? @app) (set-auto! false))
                         (swap! app update :keys conj b))))
  (.addEventListener js/window "keyup"
                     (fn [^js e]
                       (when-let [b (key-buttons (.-key e))]
                         (swap! app update :keys disj b)))))

(defn- wire! []
  (.addEventListener ($ "swap") "click" (fn [_] (swap-version!)))
  (.addEventListener ($ "auto") "click" (fn [_] (set-auto! (not (:auto? @app)))))
  (wire-pad!)
  (wire-keys!))

;; ---------------------------------------------------------------------------
;; Start

(defn- start! []
  (try
    (let [t0 (js/Date.now)
          builds {:original (hopper/build) :faster (kit/program faster-game)}
          m (machine/create (js/Uint8Array.from (:rom (:original builds))))]
      (reset! app {:m m :builds builds :version :original :frames 0
                   :auto? true :touch #{} :keys #{} :swaps 0})
      (set-text! "loading" (str "Both builds made in your browser in "
                                (- (js/Date.now) t0) " ms."))
      (.removeAttribute ($ "swap") "disabled")
      (.setAttribute (.-body js/document) "data-ready" "true")
      (wire!)
      (show-status!)
      (js/requestAnimationFrame tick))
    (catch :default e
      (set-text! "loading" (str "Something went wrong building the game: " (ex-message e)))
      (.setAttribute (.-body js/document) "data-error" (str (ex-message e)))
      (throw e))))

(defn init []
  (attach-canvas!)
  (set-text! "loading" "Building both versions of Star Hopper…")
  ;; let the page show that line before the builds take the main thread
  (js/setTimeout start! 30))
