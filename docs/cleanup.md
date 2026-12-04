# Cleanup notes

Changes that make existing settings do what their names say.

## Strum shapes

- Several shapes played the same order as another one. With 4 to 6
  notes, every shape that isn't random now sounds different from every
  other shape (a test checks this). With 3 notes there are only six
  orders, so some shapes still overlap.
- What changed:
  - **edge-kiss** ends with a tap on both edges (it was the same as
    outside-in).
  - **ping-pair** plays pairs from the top down (it was the same as up).
  - **arp chunk 2-3** and **harp gliss split** add pauses between chunks
    and between the halves (they were the same as up).
  - **guitar rake** (up and down) slows down towards the end and drops
    velocity by 6 per note.
  - **harp gliss split (interleaved)** starts with the upper hand.
  - **bass→random** and **top→random** return to the bass or top note
    between random notes.
  - **weave** is now the serpentine from the README (1,2,1,3,2,4,...).
  - **inside-out (alt)** flips its starting side on every strum.
  - **random no-repeat first** now really avoids the previous first note.
- Saved PSETs keep their strum type: the list order hasn't changed.
- Free lanes now remember strum state between notes, like the Chord lane.
- With strum steps at 0, chords stay stacked whatever the shape.

## Arp orders

Random orders (random, bass→random and so on) are now shuffled once per
cycle, so every chord note plays once before the order reshuffles.
Before, they reshuffled on every step and could repeat or skip notes.

## mx.samples

- Instruments are named by their folder, which is the name mx.samples
  uses. Before, a pack whose `manifest.lua` had a different name stayed
  silent. Menus still show the manifest name when there is one.
- Only folders are listed. **Refresh instrument list** also loads folders
  added since launch.
- Volume (%) now scales mx.samples' own **amp** param instead of replacing
  it, and no longer lowers the velocity sent on the Chord lane (lowering
  it picked a softer sample layer as well as making it quieter). Whether
  velocity also changes loudness follows mx.samples' **velocity
  sensitivity** param, as in other scripts.
- The unused per-folder loading code is gone; mx.samples loads every
  folder at startup.

## Division labels

Quantize and arp divisions are now labelled as note values in 4/4:
"1/16" is a sixteenth note and "1/1 (bar)" a whole bar. The old labels
were fractions of a beat ("1/4" meant a sixteenth). Lengths and list order
are unchanged, so saved PSETs keep the same timing.

| Old label | New label |
| --- | --- |
| 4/1 | 1/1 (bar) |
| 2/1 | 1/2 |
| 1/1 | 1/4 |
| 1/2 | 1/8 |
| 1/3, 1/2T | 1/8T |
| 1/4 | 1/16 |
| 1/2. | 1/8. |

## Removed

`lib/timing.lua` (never loaded), repeated division-table guards, a stray
global (`private`), the unused `arp_order_idx`, a Free-lane save and
restore of the Chord lane's voicing, and the console print on every chord.

## Tests

```
lua5.4 tests/strum_test.lua
lua5.4 tests/sim/scenarios_test.lua
```
