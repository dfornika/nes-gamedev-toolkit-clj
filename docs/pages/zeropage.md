# Writing 6502 code

The NES's processor is a kind of 6502. The zeropage library turns Clojure data
into its machine code.

## Instructions are vectors

```clojure
(require '[zeropage.asm :as asm])

(asm/assemble
 [[:lda [:imm 5]]        ; put 5 in register A
  [:clc]                 ; clear the carry flag, ready to add
  [:adc :bonus]          ; add the variable called bonus
  [:sta :score]]         ; store A in score
 {:symbols {:score 0x10, :bonus 0x11}})
;; => {:bytes [169 5 24 101 17 133 16], ...}
```

The shape of the operand says where the value comes from:

| Clojure | Assembly | Meaning |
| --- | --- | --- |
| `[:lda [:imm 5]]` | `LDA #5` | The number 5 itself |
| `[:lda 0x10]` | `LDA $10` | The byte at address $10 |
| `[:lda :score]` | `LDA score` | The byte at a named address |
| `[:lda :table :x]` | `LDA table,X` | Entry X of a table |
| `[:lda [:ind :ptr] :y]` | `LDA (ptr),Y` | Entry Y of the table that `ptr` points to |
| `[:bne :again]` | `BNE again` | Go to a label, if not zero |

`[:label :again]` names a place in the code, and `[:db 1 2 3]` puts bytes in
the ROM.

## Functions are macros

Lists of instructions can be nested, so any function that returns instructions
works like an assembler macro. `for` and `when` work too.

```clojure
(defn add-to [variable n]
  [[:lda variable] [:clc] [:adc [:imm n]] [:sta variable]])

(asm/assemble [(add-to :score 5) (add-to :lives 1)]
              {:symbols {:score 0x10, :lives 0x11}})
```

[`zeropage.gen`](reference/zeropage.gen.html) has the ones you'd otherwise write
over and over:

```clojure
(gen/move :score [:imm 0])                  ; score = 0
(gen/add16 :player/x :player/vx)            ; 16-bit add
(gen/times 8 [:asl :n])                     ; a loop
(gen/when-flag :zero (gen/add :score [:imm 1])) ; if
```

They use the processor's registers, as code you wrote by hand would. `add16`
uses A, for example, and `times` counts in X. If a loop's body would overwrite
its counter, the build stops and tells you.

## Subroutines

A generator writes its code out each time you use it. To have it in the ROM
once, and call it, make a subroutine:

```clojure
(def move-player
  (sub/sub :move-player
           "Move by the player's speed."
           [(gen/add16 :player/x :player/vx)
            (gen/add16 :player/y :player/vy)]))

(sub/call move-player)
```

There's no list of subroutines to keep. The ones a program calls are put in the
ROM, and the others are left out.

The full list is in the [reference](reference/index.html).
