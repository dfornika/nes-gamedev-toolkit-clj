# Poco's music

MIDI files (`.mid`) go here, named for where they play:

| File | Plays |
|---|---|
| `title.mid` | on the title screen |
| `town.mid` | in the streets, the houses and the shop |
| `cave.mid` | in the cave |

Then, from `games/poco`:

```bash
clojure -T:build music
```

It says what it made of each file, and what it had to change. Build the game
(`clojure -T:build rom`) and listen. A place with no file is quiet.

## What the NES can do with it

- **One note at a time.** Of a chord, the highest note is kept.
- **One track, for now.** The game plays it on the triangle channel: a soft, round
  sound, with no loud or quiet. Of several tracks it's the first that isn't
  drums, unless you say otherwise (below).
- **It goes round and round,** in whole bars: from the bar with the first note to the
  bar with the last. Set the tempo in your music software to what you play
  at, or the bars will be in the wrong places.
- The sustain pedal and pitch bends are ignored.

## Settings

Optional: a file `music.edn` here, with a map for each tune that needs one.

```clojure
{:town {:quantize 16        ; put the notes on the beat: the nearest sixteenth (8: eighths, 12: triplets)
        :transpose 12       ; up an octave (in semitones; -12 is down one)
        :part "Lead"}}      ; which track: its name, or its number from 1
```
