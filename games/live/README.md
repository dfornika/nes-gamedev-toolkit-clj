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

- **`cartridj.watch`**: rebuild a game and swap it in each time its
  source changes. In the browser that's **`cartridj.live`** (in `dev/`),
  in its own build, so nothing changes for `npm run dev`:

      npm run live                      # http://localhost:9500, then:
      npx shadow-cljs cljs-repl live    # a REPL in the page

      (cartridj.live/watch! #(hopper.core/build))   ; play it and watch
      ;; edit and save games/hopper/src/cljc/hopper/core.cljc: the running
      ;; game changes, keeping its state (messages in the browser console)
      (cartridj.live/log)                            ; what each save did
      (cartridj.live/unwatch!)

  The :live build has every game in it, so shadow-cljs reloads a game's
  namespace when its file is saved; `cartridj.live`'s after-load hook then
  builds the game again and, if the ROM changed, swaps it in. A build
  that throws, or that can't be swapped in (a bigger cartridge), leaves
  the game playing as it was; `{:restart-if-refused? true}` starts the
  new build afresh instead. Nothing happens until `watch!`.

- **`cartridj.demo`** (in `demo/`): a page that shows the hot-swap with
  no REPL, for a phone as much as a computer. Star Hopper plays by itself
  (or with the on-screen pad), and a button swaps in a faster build with
  new colours while it runs; a panel shows the score, the hopper's spot
  and the frame counter just before and just after. Both builds are made
  in the page when it opens. Its own build and alias, so nothing else
  changes:

      npm run demo                       # builds target/demo/public
      python3 -m http.server -d target/demo/public   # or any static server

  `.github/workflows/site.yml` builds it, checks it in headless Chromium
  at a phone's size (`demo/smoke.mjs`, screenshots kept with the run) and,
  on main, publishes it to GitHub Pages, in the `demo` folder of the
  documentation site (`docs/`).

Their tests run with the games' (`npm run test:node`, from `games/`; or only these,
`./run-tests.sh cartridj`).
The reference frames are in `test/frames`; after a change that's meant to
change the pictures, save new ones with

    UPDATE_FRAMES=1 npm run test:node

and look at them before committing.

Limits, for now: the two builds must be the same size of cartridge with
the same mapper, and built with `cartridj.runtime` (the swap waits for
its `:main` loop). A variable whose type changes starts again at 0.
