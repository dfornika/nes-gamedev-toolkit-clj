(ns cartridj.platformer
  "The physics of a platform game: falling, landing, jumping, walls,
  one-way platforms and ladders; and enemies that walk to and fro, and being landed on.

  A *body* is something with a position and a speed, both 8.8 fixed point
  (see zeropage.gen), that the background's blocks stop. Each frame:

    1. add its sideways speed to its x. If its leading side is now inside
       a solid block, put it back where it was.
    2. add gravity to its downward speed (up to a limit: terminal velocity).
    3. add that to its y. If it was falling and its feet are now in
       something it can land on, stand it on top (feet at the top of the
       block), stop its fall and note that it's on the ground. If it was
       rising and its head hit something solid, put it back and stop its
       rise.

  Doing sideways and up-and-down separately is what lets a body slide
  along a wall as it falls, and it means each check knows which way the
  body was going, so knows which way to push it back.

  What a block is like depends on its kind (see cartridj.screen):

    :solid       stops it every way
    :one-way     only stops it falling, and only if its feet were above
                 the platform before it moved: so it can jump up through
                 one, and land on it
    :ladder      doesn't stop it at all, but it can climb (see `ladders`)
    :ladder-top  both: the top of a ladder is a one-way platform

  'Is it in a block' is asked with cartridj.runtime's `probe`, at
  two points along the side in question, because a body is nearly as wide
  as a block and could straddle two.

  The code is generated for one body at a time: (move-body {...}) returns
  the instructions for that body's variables. Its x can be 8.8 fixed point
  (a position on a screen) or, with :wide? true, 16.8 (:u16.8: a position
  on a level up to 65,535 pixels wide). Needs cartridj.runtime."
  (:require [zeropage.asm :as asm]
            [zeropage.gen :as gen]
            [cartridj.hardware :as hw]
            [cartridj.runtime :as rt]))

(defn- x-whole
  "The body's x in whole pixels: one byte, or a 16-bit pair if it's wide."
  [{:keys [x wide?]}]
  (if wide? (gen/whole16 x) (gen/whole x)))

(defn- save-x [{:keys [x wide?]}]
  [(gen/move16 :rt/old x)
   (when wide? (gen/move [:+ :rt/old 2] [:+ x 2]))])

(defn- restore-x [{:keys [x wide?]}]
  [(gen/move16 x :rt/old)
   (when wide? (gen/move [:+ x 2] [:+ :rt/old 2]))])

(defn- check
  "Probe each [dx dy] of `points` from x, y; as soon as one's kind passes
  `test`, run `then`; if none does, `else`. `test` is a function of a
  label, returning instructions that look at the kind in A and branch to
  the label if it counts."
  [x y points test then else]
  (let [hit (asm/genlabel "hit")
        done (asm/genlabel "checked")]
    [(for [[dx dy] points]
       [(rt/probe x dx y dy) (test hit)])
     else
     [:jmp done]
     [:label hit]
     then
     [:label done]]))

(defn- solid [hit]
  [[:cmp [:imm 1]] [:beq hit]])

(defn- lands
  "A test (for `check`) for feet: solid always counts; a one-way platform
  or a ladder's top counts if the feet were at or above the platform's
  top before this frame's move, and the body isn't climbing."
  [wy height climbing]
  (fn [hit]
    (let [maybe (asm/genlabel "one-way")
          no (asm/genlabel "no")]
      [[:cmp [:imm 1]] [:beq hit]
       [:cmp [:imm 2]] [:beq maybe]
       [:cmp [:imm 4]] [:bne no]
       [:label maybe]
       (when climbing [[:ldx climbing] [:bne no]])
       ;; the block's top: the feet's y with the low four bits cleared
       [:lda wy] [:clc] [:adc [:imm height]]
       [:and [:imm 0xF0]]
       [:sta :rt/temp2]
       ;; the feet before the move (:rt/old holds y as it was)
       [:lda (gen/whole :rt/old)] [:clc] [:adc [:imm height]]
       [:cmp :rt/temp2]
       [:beq hit]
       [:bcc hit]
       [:label no]])))

(defn move-body
  "The instructions to move a body one frame (see the namespace
  docstring). Its variables:

    :x :y            its top left corner, 8.8 fixed point (x 16.8 if :wide?)
    :vx :vy          its speed, signed 8.8 fixed point, in pixels a frame
    :on-ground       set to 1 when it's standing on something, else 0
    :climbing        (optional) 1 while it's on a ladder: no gravity, and
                     it passes through one-way platforms (see `ladders`)

  and its shape and the world:

    :left :right     how far in from its picture's left edge its sides
                     are (a picture is rarely as wide as its 16 pixels)
    :top :height     likewise its head, and how tall it is
    :gravity         pixels per frame, per frame, e.g. 0.25; or the name of
                     an 8.8 variable that has it (for gravity that changes: see
                     `smb-gravity`)
    :max-fall        its fastest fall, in pixels a frame (less than 16, or
                     it could pass through a block in one frame)

  Uses A, X and Y, :rt/old and :rt/temp2."
  [{:keys [x y vx vy on-ground climbing left right top height gravity max-fall wide?] :as body}]
  (let [wx (x-whole body)
        wy (gen/whole y)
        side (fn [dx] [[dx (inc top)] [dx (dec height)]])
        head [[(inc left) top] [(dec right) top]]
        feet [[(inc left) height] [(dec right) height]]
        ;; (a number, or a variable holding the gravity now: see `smb-gravity`)
        gravity-code [(gen/add16 vy (if (keyword? gravity) gravity [:imm (gen/fixed gravity)]))
                      [:lda (gen/hi vy)]
                      (gen/when-flag :positive            ; falling...
                                     [:cmp [:imm max-fall]]
                                     (gen/when-flag :carry             ; ...too fast
                                                    (gen/move16 vy [:imm (gen/fixed max-fall)])))]]
    [;; --- sideways
     (save-x body)
     (if wide? (gen/add-wide x vx) (gen/add16 x vx))
     [:lda (gen/hi vx)]
     [:ora (gen/lo vx)]
     (gen/when-flag :not-zero            ; it's moving sideways at all
                    [:lda (gen/hi vx)]
                    (gen/if-flag :negative
                                 (check wx wy (side left) solid (restore-x body) nil)
                                 (check wx wy (side right) solid (restore-x body) nil)))

     ;; --- gravity (not on a ladder)
     (if climbing
       [[:lda climbing] (gen/when-flag :zero gravity-code)]
       gravity-code)

     ;; --- up and down
     ;; (:on-ground is written once, when the answer is known, so that
     ;; anything looking at it part-way through a frame, like a debugger's
     ;; overlay, never sees a wrong value)
     (gen/move16 :rt/old y)
     (gen/add16 y vy)
     [:lda (gen/hi vy)]
     (gen/if-flag :negative
       ;; rising: has its head hit something solid?
                  [(gen/move on-ground [:imm 0])
                   (check wx wy head solid
                          [(gen/move16 y :rt/old)
                           (gen/move16 vy [:imm 0])]
                          nil)]
       ;; falling (or still): are its feet in something it lands on?
                  (check wx wy feet (lands wy height climbing)
              ;; Stand on top of the block. Blocks are 16 high, so the top
              ;; of the one its feet are in is its feet's y with the low
              ;; four bits cleared.
                         [[:lda wy] [:clc] [:adc [:imm height]]
                          [:and [:imm 0xF0]]
                          [:sec] [:sbc [:imm height]]
                          [:sta wy]
                          (gen/move (gen/lo y) [:imm 0])
                          (gen/move16 vy [:imm 0])
                          (gen/move on-ground [:imm 1])]
                         (gen/move on-ground [:imm 0])))]))

(defn jump
  "Start a jump, if the body is on the ground (or on a ladder): set its
  upward speed to `speed` pixels a frame, then run `body` (a sound, say).
  How high it goes is about speed squared over twice the gravity. Uses A."
  [{:keys [vy on-ground climbing]} speed & body]
  [[:lda on-ground]
   (when climbing [:ora climbing])
   (gen/when-flag :not-zero
                  (when climbing (gen/move climbing [:imm 0]))
                  (gen/move16 vy [:imm (gen/fixed (- speed))])
                  body)])

(defn cut-jump
  "For jumps whose height depends on how long the button is held: if the
  body is still rising faster than `speed` pixels a frame, slow it to
  that. Run this on frames when the jump button isn't held. Uses A."
  [{:keys [vy]} speed]
  [(gen/compare16-signed vy [:imm (gen/fixed (- speed))])
   (gen/when-flag :negative             ; vy < -speed: rising faster
                  (gen/move16 vy [:imm (gen/fixed (- speed))]))])

;; ---------------------------------------------------------------------------
;; Speeding up and slowing down

(defn speed-up
  "Add `amount` (pixels a frame, + or -) to the speed `v`, but not past
  `limit` (pixels a frame, the same sign). Uses A."
  [v amount limit]
  [(gen/add16 v [:imm (gen/fixed amount)])
   (gen/compare16-signed v [:imm (gen/fixed limit)])
   (if (pos? amount)
     (gen/when-flag :positive (gen/move16 v [:imm (gen/fixed limit)]))   ; v >= limit
     (gen/when-flag :negative (gen/move16 v [:imm (gen/fixed limit)])))]) ; v < limit

(defn slow-down
  "Take `amount` (pixels a frame) off the speed `v`, towards 0, and stop
  there: friction. Uses A."
  [v amount]
  [[:lda (gen/hi v)]
   (gen/if-flag :negative
                [(gen/add16 v [:imm (gen/fixed amount)])
                 [:lda (gen/hi v)]
                 (gen/when-flag :positive (gen/move16 v [:imm 0]))]
                [(gen/sub16 v [:imm (gen/fixed amount)])
                 [:lda (gen/hi v)]
                 (gen/when-flag :negative (gen/move16 v [:imm 0]))])])

;; ---------------------------------------------------------------------------
;; Landing on things

(defn bounce
  "Send the body up at `speed` pixels a frame, whether or not it's on the ground: it landed on an
  enemy, or a spring. If it has an :on-ground it isn't now, until it lands again. Uses A."
  [{:keys [vy on-ground]} speed]
  [(gen/move16 vy [:imm (gen/fixed (- speed))])
   (when on-ground (gen/move on-ground [:imm 0]))])

(defn when-landing-on
  "For a body touching something (see gen/when-close) whose y is the one-byte operand `thing-y`:
  run `then` if it's coming down on it, and `else` if it isn't, so bumped into it. It's coming down if it's in the
  air, not rising, and at least `above` pixels higher (so for things of different
  heights, allow for that). Uses A."
  [{:keys [y vy on-ground]} thing-y above then else]
  (let [no (asm/genlabel "not-on")
        done (asm/genlabel "landed-on")]
    [[:lda on-ground] [:bne no]
     [:lda (gen/hi vy)] [:bmi no]
     (gen/with-operand :lda thing-y) [:sec] [:sbc (gen/whole y)]
     [:bcc no]                             ; the body's the lower
     [:cmp [:imm above]] [:bcc no]
     then
     [:jmp done]
     [:label no]
     else
     [:label done]]))

;; ---------------------------------------------------------------------------
;; Walking to and fro

(defn walk
  "For an enemy that walks to and fro: a step of one pixel, and if it's now at a wall, or the end of
  what it's walking on, it turns round. (Every other frame is a good speed.) Its
  variables, as operands, so they can be fields of an object in a pool:

    :x      two bytes, in whole pixels: cartridj.objects/field16, say
    :y      one byte
    :dir    one byte: 0 when it's going right, and 1 left

  and its shape, in pixels from its x and y. These are for a picture of 16x16:

    :left :right   just past its sides (-1 and 16)
    :wall          how far down to look for a wall (8)
    :floor         how far down the floor is (16). nil, if it doesn't mind walking off the end
    :toes          [left right], where to look for the floor: it turns when there's none under
                   those going that way (just past its sides, so all of it stays on)
    :end           a variable of two bytes: the furthest right it can go. It then turns at 0 too. (A level
                   with walls at its ends doesn't need it)

  Uses A and Y, not X."
  [{:keys [x y dir left right wall floor toes end] :or {left -1 right 16 wall 8 floor 16}}]
  (let [[left-toe right-toe] (or toes [left right])
        look (fn [side toe new-dir]
               (let [turn (gen/move dir [:imm new-dir])]
                 [(rt/probe x side y wall)
                  (rt/on-kinds [:solid]
                    turn
                    (when floor
                      [(rt/probe x toe y floor)
                       (rt/on-kinds rt/landable nil turn)]))]))]
    [(gen/with-operand :lda dir)
     (gen/if-flag :zero
       [(gen/inc16 x)
        (if end
          [(gen/compare16 x end)
           (gen/if-flag :carry (gen/move dir [:imm 1]) (look right right-toe 1))]
          (look right right-toe 1))]
       [(gen/dec16 x)
        (if end
          [(gen/with-operand :lda (gen/lo x)) (gen/with-operand :ora (gen/hi x))
           (gen/if-flag :zero (gen/move dir [:imm 0]) (look left left-toe 0))]
          (look left left-toe 0))])]))

;; ---------------------------------------------------------------------------
;; Ladders

(defn- start-climbing
  "Get on the ladder: line up with it, and keep to whole pixels (climbing
  is a pixel at a time, so it reaches the ladder's top exactly)."
  [{:keys [x y vx vy climbing] :as body}]
  (let [wx (gen/wide (x-whole body))]
    [(gen/move climbing [:imm 1])
     ;; x = (x + 8) with the low four bits cleared: the ladder's column
     (gen/with-operand :lda (gen/lo wx)) [:clc] [:adc [:imm 8]] [:and [:imm 0xF0]]
     (gen/with-operand :sta (gen/lo wx))
     (when (:wide? body)
       [(gen/with-operand :lda (gen/hi wx)) [:adc [:imm 0]]  ; (AND leaves the carry alone)
        (gen/with-operand :sta (gen/hi wx))])
     (gen/move (gen/lo x) [:imm 0])
     (gen/move (gen/lo y) [:imm 0])
     (gen/move16 vx [:imm 0])
     (gen/move16 vy [:imm 0])]))

(defn ladders
  "Climbing, with Up and Down. Run it after the code that sets the body's
  sideways speed from the D-pad, and before `move-body`. The body needs a
  :climbing variable.

  - Up, with the middle of the body on a ladder: get on it.
  - Down, standing on a ladder's top: get on it and start down.
  - On it: Up and Down climb `speed` pixels a frame (a whole number);
    nothing sideways. Jump (`jump`) to get off, or walk off at the bottom.
  - Climb past the top, or off the bottom of a ladder that ends in mid
    air, and it's off it.

  Uses A, X and Y."
  [{:keys [x y vx vy on-ground climbing height] :as body} speed]
  (let [wx (x-whole body)
        wy (gen/whole y)
        climbable [:ladder :ladder-top]]
    [[:lda climbing]
     (gen/if-flag :zero
       ;; --- not on a ladder: get on one?
                  [(rt/when-held :up
                                 (rt/probe wx 8 wy 8)                        ; the middle of the body
                                 (rt/on-kinds climbable (start-climbing body)))
                   (rt/when-held :down
                                 [:lda on-ground]
                                 (gen/when-flag :not-zero
                                                (rt/probe wx 8 wy height)                 ; what it's standing on
                                                (rt/on-kinds [:ladder-top]
                                                             [(start-climbing body)
                                                              [:inc wy] [:inc wy]])))]                ; into the ladder's top
       ;; --- on a ladder
                  [(gen/move16 vx [:imm 0])
                   (gen/move16 vy [:imm 0])
                   (rt/when-held :up (gen/move16 vy [:imm (gen/fixed (- speed))]))
                   (rt/when-held :down (gen/move16 vy [:imm (gen/fixed speed)]))
        ;; still on it? Its bottom row of pixels must be
                   (rt/probe wx 8 wy (dec height))
                   (rt/on-kinds climbable
                                nil
                                (gen/move climbing [:imm 0]))
        ;; at the bottom, standing on the floor: Left or Right walks off
                   [:lda on-ground]
                   (gen/when-flag :not-zero
                                  [:lda :pad/held]
                                  [:and [:imm 0x03]]                          ; left or right
                                  (gen/when-flag :not-zero
                                                 (gen/move climbing [:imm 0])))])]))

;; ---------------------------------------------------------------------------
;; Moving like Mario
;;
;; Super Mario Bros.'s running and jumping feel the way they do because of a
;; handful of numbers, which are well known (they were worked out from the
;; game's program, and `smb1` has them). In pixels a frame (60 frames a second),
;; or a frame per frame for the accelerations and gravities:
;;
;;   Walking tops out at 1.5, and running (B held) at 2.5. Speeding up is slow, a
;;   little over half a second to walk speed, and quicker when running (the 0.0557).
;;   Let go of the D-pad on the ground and friction slows you; push the other
;;   way and you skid, twice as hard. In the air there's no friction, and you can
;;   steer, but you can't go faster than the speed you jumped at: a jump from a
;;   walk can't be steered up to a run.
;;
;;   A jump starts at 4 pixels a frame up, or 5 if you were going fast; how fast
;;   you were going also changes the gravity. And there are two gravities:
;;   a light one while you're going up with A still held, and a heavy one the
;;   moment you let go or start to fall. So a tap of A is a hop, holding it is
;;   a leap (about 4 blocks standing, 5 at a run), and you come down faster than you go up.
;;   (Fall speed tops out at 4.)
;;
;; The numbers are all in `smb1`, a map: change any of them (`(merge smb1 {:run-speed 3})`)
;; to tune the feel. The game declares a few 8.8 variables for the body (see
;; `smb-move`'s docstring) and calls `smb-move` (before `move-body`, whose :gravity
;; is then the variable `smb-gravity` keeps up to date).
;;
;; The accelerations are 8.8 fixed point like everything else here, so they're rounded
;; to the nearest 1/256: the walking acceleration, 0.0371 in the game, is 0.0352.

(def smb1
  "Super Mario Bros.' numbers, for `smb-move`. Speeds in pixels a frame,
  accelerations and gravities in pixels a frame per frame.

    :walk-speed :run-speed     the fastest on foot, and with B held
    :walk-accel :run-accel     speeding up, on foot and with B held
    :friction                  slowing down with nothing held (on the ground)
    :skid                      slowing down by pushing the other way (on the ground)
    :jumps                     what a jump is like, by how fast you were going (the first
                               whose :below is more than your speed, or the last):
                                 :speed          how fast it starts upward
                                 :gravity        pulling down, going up with A held
                                 :fall-gravity   pulling down otherwise
                                 :fast?          steering in the air can reach :run-speed
    :max-fall                  the fastest fall (pass it to move-body)"
  {:walk-speed 1.5
   :run-speed 2.5
   :walk-accel 0.0371
   :run-accel 0.0557
   :friction 0.0508
   :skid 0.1016
   :jumps [{:below 0.5625 :speed 4 :gravity 0.125     :fall-gravity 0.4375}
           {:below 1.0    :speed 4 :gravity 0.125     :fall-gravity 0.4375}
           {:below 1.5625 :speed 4 :gravity 0.1171875 :fall-gravity 0.375}
           {:below 1.75   :speed 5 :gravity 0.15625   :fall-gravity 0.5625 :fast? true}
           {:speed 5 :gravity 0.15625   :fall-gravity 0.5625 :fast? true}]
   :max-fall 4})

(defn- push
  "One direction held (`sign` 1 for right, -1 for left): change the speed
  `vx`. Against the way it's going: skid (hard, on the ground) or turn (in the
  air). Otherwise speed up to the cap `speed`; if it's past it already (B was
  let go of) friction brings it down to the cap, on the ground."
  [{:keys [vx on-ground]} sign speed accel {:keys [friction skid]}]
  (let [right? (pos? sign)
        towards (if right? gen/add16 gen/sub16)      ; (the way held)
        away (if right? gen/sub16 gen/add16)
        cap [:imm (gen/fixed (* sign speed))]
        ;; after comparing with the cap: not there yet
        below (if right? :negative :positive)
        past (if right? :negative :positive)         ; (and for the clamp: friction took it past)
        normal [(gen/compare16-signed vx cap)
                (gen/if-flag below
                             (speed-up vx (* sign accel) (* sign speed))
                             [[:lda on-ground]
                              (gen/when-flag :not-zero
                                             (away vx [:imm (gen/fixed friction)])
                                             (gen/compare16-signed vx cap)
                                             (gen/when-flag past (gen/move16 vx cap)))])]
        opposed [[:lda on-ground]
                 (gen/if-flag :zero
                              (towards vx [:imm (gen/fixed accel)])
                              (towards vx [:imm (gen/fixed skid)]))]]
    (if right?
      [[:lda (gen/hi vx)]
       (gen/if-flag :negative opposed normal)]       ; (going left)
      (let [ok (asm/genlabel "going") done (asm/genlabel "pushed")]
        [[:lda (gen/hi vx)]
         [:bmi ok]                       ; already going left
         [:ora (gen/lo vx)]
         [:beq ok]                       ; or not moving
         opposed
         [:jmp done]
         [:label ok]
         normal
         [:label done]]))))

(defn smb-run
  "Left and Right (and B, to run) change the body's sideways speed :vx the
  way Super Mario Bros. does: see `smb1`, which `physics` is. Uses A and
  :rt/temp. Setting which way it faces is for the game to do. The body's
  :air-fast is set when a jump begins (see `smb-jump`)."
  [{:keys [vx on-ground air-fast] :as body} physics]
  (let [{:keys [walk-speed run-speed walk-accel run-accel friction]} physics
        directions (fn [speed accel]
                     [(rt/when-held :right (push body 1 speed accel physics))
                      (rt/when-held :left (push body -1 speed accel physics))])]
    [;; running (B held) on the ground, or a jump that began fast, in the air
     [:lda on-ground]
     (gen/if-flag :zero
                  [:lda air-fast]
                  [[:lda :pad/held] [:and [:imm (hw/buttons :b)]]])
     (gen/if-flag :zero
                  (directions walk-speed walk-accel)
                  (directions run-speed run-accel))
     ;; nothing held: friction, but only on the ground
     [:lda :pad/held]
     [:and [:imm (bit-or (hw/buttons :left) (hw/buttons :right))]]
     (gen/when-flag :zero
                    [[:lda on-ground]
                     (gen/when-flag :not-zero (slow-down vx friction))])]))

(defn smb-jump
  "A starts a jump if the body is on the ground, the way Super Mario Bros.
  does: how fast it goes up, and how hard gravity pulls (the two gravities
  `smb-gravity` chooses between), depend on how fast the body's going
  sideways (see `smb1`'s :jumps). Runs `then` (a sound...) when a jump
  starts. The body's :vy, :on-ground, :jump-gravity and :fall-gravity (8.8
  variables) and :air-fast (a byte). Uses A and :rt/old."
  [{:keys [vx vy on-ground jump-gravity fall-gravity air-fast]} {:keys [jumps]} & then]
  (let [done (asm/genlabel "jumped")
        speed-now :rt/old]
    (rt/when-pressed
     :a
     [:lda on-ground]
     (gen/when-flag
      :not-zero
      ;; the sideways speed, whichever way
      (gen/move16 speed-now vx)
      [:lda (gen/hi vx)]
      (gen/when-flag :negative
                     [[:sec] [:lda [:imm 0]] [:sbc speed-now] [:sta speed-now]
                      [:lda [:imm 0]] [:sbc [:+ speed-now 1]] [:sta [:+ speed-now 1]]])
      ;; the first kind of jump that's for a speed this slow
      (for [{:keys [below speed gravity] fall :fall-gravity fast? :fast?} jumps
            :let [set [(gen/move16 vy [:imm (gen/fixed (- speed))])
                       (gen/move16 jump-gravity [:imm (gen/fixed gravity)])
                       (gen/move16 fall-gravity [:imm (gen/fixed fall)])
                       (gen/move air-fast [:imm (if fast? 1 0)])
                       [:jmp done]]]]
        (if below
          [(gen/compare16 speed-now [:imm (gen/fixed below)])
           (gen/when-flag :cc set)]
          set))
      [:label done]
      then))))

(defn smb-gravity
  "Choose the gravity for this frame (into the body's :gravity variable,
  which `move-body` is told to use): the light one while going up with A
  held, the heavy one otherwise. On the ground, and not just having jumped,
  the heavy one is the standing jump's, so that walking off an edge falls the
  same way every time. Run it after `smb-jump` and before `move-body`. Uses A."
  [{:keys [vy on-ground gravity jump-gravity fall-gravity]} {:keys [jumps]}]
  [[:lda on-ground]
   (gen/when-flag :not-zero
                  [:lda (gen/hi vy)]
                  (gen/when-flag :positive
                                 (gen/move16 fall-gravity [:imm (gen/fixed (:fall-gravity (first jumps)))])))
   [:lda (gen/hi vy)]
   (gen/if-flag :negative
                [[:lda :pad/held] [:and [:imm (hw/buttons :a)]]
                 (gen/if-flag :zero
                              (gen/move16 gravity fall-gravity)
                              (gen/move16 gravity jump-gravity))]
                (gen/move16 gravity fall-gravity))])

(defn smb-move
  "Everything for moving like Mario, in the order it has to be done:
  `smb-run`, `smb-jump` (running `then` when a jump starts), `smb-gravity`.
  After it, call `move-body` on the same `body`, whose :gravity is the
  body's :gravity variable (and :max-fall: smb1's, say).

  `body` is as for `move-body`, and names three more 8.8 variables:
  :gravity (the one `move-body` uses), :jump-gravity and :fall-gravity,
  and a byte, :air-fast. Start the level with `smb-start`."
  [body physics & then]
  [(smb-run body physics)
   (apply smb-jump body physics then)
   (smb-gravity body physics)])

(defn smb-start
  "Code for when the level starts: the body's :jump-gravity, :fall-gravity
  and :air-fast as a standing jump has them."
  [{:keys [gravity jump-gravity fall-gravity air-fast]} {:keys [jumps]}]
  (let [standing (first jumps)]
    [(gen/move16 jump-gravity [:imm (gen/fixed (:gravity standing))])
     (gen/move16 fall-gravity [:imm (gen/fixed (:fall-gravity standing))])
     (gen/move16 gravity [:imm (gen/fixed (:fall-gravity standing))])
     (gen/move air-fast [:imm 0])]))
