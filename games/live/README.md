# live: frame runner and hot-swapping

Dev tools for the games, kept apart from them: no game, no part of
cartridj and nothing in nes-cljs uses or changes because of these. They
drive nes-cljs's console (`nes.machine`) from outside.

- **`cartridj.frames`**, a headless frame runner (Node): play a ROM for
  some frames with buttons pressed as a script says, keep the pictures,
  save them as PNG files and compare them with reference frames.
- **`cartridj.hotswap`**: swap a rebuilt game into the running one,
  keeping its state (step 3 of `libs/cartridj/ROADMAP.md`). Variables are
  matched by name between the two builds' layouts, pointers into the ROM
  follow their labels, and the CPU carries on at the new build's main
  loop. At the REPL, `(hot-swap! (hopper.core/build))` (see
  `cartridj.workbench`).

Their tests run with the games' (`npm run test:node`, from `games/`).
The reference frames are in `test/frames`; after a change that's meant to
change the pictures, save new ones with

    UPDATE_FRAMES=1 npm run test:node

and look at them before committing.

Limits, for now: the two builds must be the same size of cartridge with
the same mapper, and built with `cartridj.runtime` (the swap waits for
its `:main` loop). A variable whose type changes starts again at 0.
