(ns cartridj.hotswap-test
  "Hot-swapping: moving variables from one build's layout to another's,
  and Star Hopper rebuilt with a faster run and new colors swapped into a
  running game, which carries on where it was. The pictures are checked
  against reference frames in live/test/frames (see cartridj.frames-test
  for saving new ones)."
  (:require [cljs.test :refer [deftest is testing]]
            [cartridj.frames :as frames]
            [cartridj.frames-test :refer [reference-dir update?]]
            [cartridj.hotswap :as hotswap]
            [cartridj.memory :as memory]
            [cartridj.palette :as palette]
            [hopper.core :as hopper]
            [platform-kit.core :as kit]))

;; ---------------------------------------------------------------------------
;; carry-over, on made-up builds

(defn- build-of [labels vars]
  {:labels labels :memory (memory/allocate vars)})

(defn- addr [build k] (get-in build [:memory :symbols k]))

(deftest values-move-by-name
  (let [old (build-of {:main 0x8000 :screen/a 0x9000 :screen/b 0x9400}
                      [[:lives :u8]
                       [:player {:x :u8 :y :u8}]
                       [:mode [:enum {0 :title 1 :playing 2 :over}]]
                       [:map :u16]
                       [:speed :u8]
                       [:things [:soa 4 {:x :u8 :kind :u8}]]
                       [:digits [:array 3 :u8]]])
        ;; reordered, a field added, the enum reordered, a screen moved, a
        ;; variable's type changed, one more digit
        new (build-of {:main 0x8010 :screen/a 0x9100 :screen/b 0x9500}
                      [[:digits [:array 4 :u8]]
                       [:new-thing :u8]
                       [:player {:hp :u8 :x :u8 :y :u8}]
                       [:speed :u8.8]
                       [:mode [:enum {0 :over 1 :title 2 :playing}]]
                       [:things [:soa 4 {:kind :u8 :x :u8}]]
                       [:lives :u8]
                       [:map :u16]])
        ram (js/Uint8Array. 0x800)
        put! (fn [b k v] (aset ram (addr b k) v))]
    (put! old :lives 3)
    (put! old :player/x 100)
    (put! old :player/y 50)
    (put! old :mode 1)                                      ; :playing
    (put! old :speed 7)
    ;; :map points 0x20 bytes into :screen/b
    (aset ram (addr old :map) 0x20) (aset ram (inc (addr old :map)) 0x94)
    (dotimes [i 4]
      (aset ram (+ (addr old :things/x) i) (+ 10 i))
      (aset ram (+ (addr old :things/kind) i) (inc i)))
    (dotimes [i 3] (aset ram (+ (addr old :digits) i) (+ 1 i)))
    (let [{new-ram :ram report :report} (hotswap/carry-over old new ram)
          at (fn [k] (aget new-ram (addr new k)))]
      (is (= 3 (at :lives)))
      (is (= [100 50 0] [(at :player/x) (at :player/y) (at :player/hp)]))
      (is (= 2 (at :mode)) "still :playing, which is now number 2")
      (is (= [0x20 0x95] [(at :map) (aget new-ram (inc (addr new :map)))])
          "the same place in :screen/b, which has moved")
      (is (= [0 0] [(at :speed) (aget new-ram (inc (addr new :speed)))]) "a new type: the default")
      (is (= [10 11 12 13] (mapv #(aget new-ram (+ (addr new :things/x) %)) (range 4))))
      (is (= [1 2 3 4] (mapv #(aget new-ram (+ (addr new :things/kind) %)) (range 4))))
      (is (= [1 2 3 0] (mapv #(aget new-ram (+ (addr new :digits) %)) (range 4))))
      (is (= #{:new-thing :speed :player/hp} (set (:defaulted report))))
      (is (= [:mode] (:remapped report)))
      (is (= [:map] (:rebased report))))))

;; ---------------------------------------------------------------------------
;; A running game

(def faster-hopper
  "Star Hopper with a faster run, and the hopper in the stars' colors."
  (kit/program
   (assoc hopper/game
          :run-speed 3
          :palettes (palette/palettes
                     {:backdrop   :black
                      :background [[:white :light-gray :gray]
                                   [:dark-gray :gray :light-gray]
                                   [:dark-cyan :cyan :pale-cyan]]
                      :sprites    [[:light-orange :pale-yellow :white]
                                   [:light-orange :pale-yellow :white]
                                   [:black :red :white]]}))))

(defn- peek-var [m build k] (aget (:ram m) (get-in build [:memory :symbols k])))
(defn- whole-x [m build]
  (let [a (get-in build [:memory :symbols :player/x]), ram (:ram m)]
    (+ (aget ram (+ a 1)) (* 256 (aget ram (+ a 2))))))
(defn- state [m build] (peek-var m build :rt/state))

(def ^:private to-swap
  "Start a game and run right for a while: the hopper is part way along the floor."
  [[30 #{}] [2 #{:start}] [40 #{:right}]])

(deftest swap-keeps-the-game-going
  (let [old (hopper/build)
        control (frames/machine (:rom old))   ; the same game, never swapped
        m (frames/machine (:rom old))]
    ;; both to the frame boundary the swap waits for (the top of the main
    ;; loop), so the numbers below are read where the swap happens
    (doseq [x [control m]]
      (frames/run! x to-swap)
      (hotswap/to-frame-boundary! x (get-in old [:labels :main])))
    (let [before-pic (frames/picture m)
          before {:x (whole-x m old) :state (state m old) :frame (peek-var m old :rt/frame)
                  :pickups (peek-var m old :pickups-left)}
          report (hotswap/swap! m old faster-hopper)]
      (is (= 1 (:state before)) "playing")
      (is (= 0 (:steps report)) "already at the frame boundary")
      (testing "right after the swap, the game is where it was"
        (is (= before {:x (whole-x m faster-hopper) :state (state m faster-hopper)
                       :frame (peek-var m faster-hopper :rt/frame)
                       :pickups (peek-var m faster-hopper :pickups-left)}))
        (is (empty? (:defaulted report)) (str "nothing lost: " (:defaulted report))))
      (let [pics (frames/frames m [[20 #{:right}]] [20])
            control-pics (frames/frames control [[20 #{:right}]] [20])
            ran (- (whole-x m faster-hopper) (:x before))
            control-ran (- (whole-x control old) (:x before))]
        (testing "and carries on with the new code"
          (is (= 1 (state m faster-hopper)) "still playing")
          (is (= (peek-var control old :rt/frame) (peek-var m faster-hopper :rt/frame))
              "counting frames as the unswapped game does")
          (is (< (:frame before) (peek-var m faster-hopper :rt/frame)))
          (is (< (+ control-ran 10) ran) (str "faster: " ran " pixels against " control-ran)))
        (testing "in the new colors"
          (is (pos? (frames/differences (pics 20) (control-pics 20)))))
        ;; the picture as the swap happened, then 20 frames on: swapped, and not
        (let [results (mapcat vals [(frames/check-frames! {0 before-pic} reference-dir "hotswap-at" update?)
                             (frames/check-frames! {20 (pics 20)} reference-dir "hotswap-faster" update?)
                             (frames/check-frames! {20 (control-pics 20)} reference-dir "hotswap-control" update?)])]
          (is (= 3 (count results)))
          (doseq [{:keys [differences written file]} results]
            (when-not written
              (is (= 0 differences) (str file " differs in " differences " pixels")))))))))

(deftest restart-runs-the-entry-action-again
  (let [old (hopper/build), m (frames/machine (:rom old))]
    (frames/run! m to-swap)
    (let [x (whole-x m old)]
      (hotswap/swap! m old faster-hopper {:restart? true})
      (frames/run! m [[2 #{}]])
      (is (= 1 (state m faster-hopper)) "playing, afresh")
      (is (not= x (whole-x m faster-hopper)) "the level's entry put the hopper back at the start"))))

(deftest refuses-a-cartridge-of-another-size
  (let [old (hopper/build), m (frames/machine (:rom old))
        ;; the same game, claiming 16 KB more program (a 32 KB cartridge)
        bigger (update faster-hopper :rom
                       (fn [rom] (let [rom (vec rom), chr-at (+ 16 (* 0x4000 (nth rom 4)))]
                                   (-> (subvec rom 0 chr-at)
                                       (into (repeat 0x4000 0))
                                       (into (subvec rom chr-at))
                                       (update 4 inc)))))]
    (is (thrown-with-msg? js/Error #"different size" (hotswap/swap! m old bigger)))))
