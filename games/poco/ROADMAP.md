# The Legend of PoCo: roadmap

Where we're taking the game, roughly in order. The long view: a stripped-down
Stardew Valley / Zelda in Port Coquitlam, with friends and family as
characters, teenagers as the enemies, and screens that switch to a platformer
(and perhaps other genres). Small steps, each one playable.

Done: walking (with a walk cycle and facing), four screens, a house you can go
inside, the items screen, an item to pick up (the stick), text boxes and a
sign, and swinging the stick (B). The toolkit side of the plan is in `libs/cartridj/ROADMAP.md`.

## Now: the neighborhood

Make the screens look like home. This is the author's part of the work, and the
more of it that's drawn in a pixel editor rather than as ASCII, the better:
see "Assets as data" and "The asset pipeline" in the toolkit's roadmap.

- Tiles: the real streets, houses, trees, fences (more than four palettes of
  color per screen is the limit: look at `art/palettes`).
- Screens: `world.cljc` is the map. Bigger is just more screens.
- Per-screen *background* palettes are not possible yet (sprites have them: see the README): all screens share four background
  palettes. Worth adding if the neighborhood needs it (a night screen, an indoor
  screen that isn't brown).

## Next: things to do

Each of these uses what's there:

1. **NPCs to talk to.** *Started*: a screen's `:npcs` stand there, can't be
   walked through, and talk when faced and A is pressed (Ron,
   Jeff's dad, in Jeff's house). Still to do: more people's art, which
   needs the colors of the people in a screen to fit in its sprite palettes:
   the player takes one of the four, the hearts and coins another, and a screen loads two more for its
   guest (**done**: see "Colors of the sprites" in the README); a longer talk than two lines (**done**: see "Talking" in the README); and
   Ron (Jeff's dad) giving the wooden sword.
2. **Using an item.** B swings the stick (two pictures per direction:
   `poses.edn`), and it hits: a box just past the player's feet
   (`swing-reach`, 10 pixels: a wimpy weapon; the debugger's "Swing" overlay
   draws it), against enemies' feet. An enemy has `:hp` hits, flickers when
   hit and is gone at zero. The wooden sword (from Ron) reaches 24, with a slash that sweeps past, and takes two hits off; still to do: the reach and damage belong to the
   equipped item (a marker on the items screen), so the items screen gets
   an "equipped" marker; the firecracker goes bang. The pizza restores a heart (**done**: A on the items screen).
3. **Hearts.** A health variable, shown at the top of the screen, and a way to
   take damage. This needs a status bar: sprites for the hearts to start with.
4. **Teenagers.** *Started*: he wanders (walks, pauses, thinks again at
   random), chases or flees when the player is close, and is stunned when hit. He hurts the player, and a screen can have a gang of them. There are twelve around the neighborhood, four of them in the lot (`:field-mid`), and none on the screen the game starts in. Still to do: knock-back, and not walking through each other.
5. **Pickups beyond the stick.** The mechanism is there (`:pickup` in a
   screen). Items need colors that suit where they lie (see `art/stick-on-floor`,
   which only works because the stick's colors are the floor's), or to be
   drawn as sprites.

**Done:** the pictures are drawn from a table of pieces in the ROM (one
small routine, `draw-picture`), instead of code for each picture. That
freed about 7.5 KB of the 32 KB of program: roughly 10 KB is free.

## Then: a platformer screen

**Done, first version:** the cave (`poco/cave.cljc`): a door in `:field-left`, a
scrolling side-on level with its own rock and ledges, running, jumping, pits
that cost a heart, and a door out; then beetles (walk, turn, squash or hurt) and
coins (counted, and they stay picked up). The cave's running and jumping have Super Mario Bros.' numbers (B runs, A jumps; see the README). Still to do: a jumping picture of its
own, something to spend coins on, more kinds of creature (flying? the action
figures?), and ladders. It has its own set of tiles now, with room for a lot more (see "Areas" in the README).

1. A door that leads to a side-on screen (a cave, the river's bridge), using
   `cartridj.platformer` and the block kinds `:solid`, `:one-way` and
   `:ladder`. At first in the same ROM, sharing tiles with the overworld:
   learn what a mode switch needs.
2. The player's side-on art exists already (right-facing, mirrored for left);
   jumping needs a pose or two.
3. Then the real thing: its own tiles, and scrolling, once the toolkit has a
   mapper (see its roadmap).

## Later

- Music in more than one part: the pulse channels and drums, with the sound effects cutting in (`asset-tools.midi` reads one track, and the runtime plays it on the triangle).
- Saving the game (the items and where you are).
- More screens: **done**, there's room for 254 (what a screen has is in a record in a bank, `poco/room.cljc`,
  not in code of its own). Next to run out is RAM, at 8 bytes for every enemy in the world (keep only the
  ones near the player?).
- Other genres, and references to other games.

## Ideas parked

- A map screen, showing the screens the player has been in.
- Day and night, by palette.
- Friends and family as playable characters. *Started*: Dan, Brent, Jeff and Tyler, the same drawing in four
  sets of colors (see "Choosing a player" in the README). Still to do: anything that's different about them
  (their own pictures, what they're good at, what people say to them: Dan's mom and dad are MOM and DAD to everyone).
