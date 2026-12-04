# Harmony

How chords are built and named, and how the arp reads its patterns.

## Chord names

- Names come from the chord's intervals in root position, read before
  inversion, sus or voicing move notes around. Before, the name came from
  the first three notes after inversion, so an inverted C major showed as
  an unknown chord.
- 7th chords are named from the 7th's interval: maj7, 7, m7, m(maj7),
  m7b5, dim7, +maj7, +7. In C major: Cmaj7 Dm7 Em7 Fmaj7 G7 Am7 Bm7b5.
- 9th chords show an altered 9th: Em7(b9) and Bm7b5(b9) in C major.
- Sus chords keep their 7th: G7sus4, Cmaj7sus2. Sus4 on the 4th degree
  shows as sus(#4), and sus2 on the 3rd degree as sus(b2), because that is
  what the scale gives there.
- Inversions show the bass after a slash, as before: C/E (inv1).
- When the stacked notes are not a standard chord (common in pentatonic
  scales), the name lists the notes, such as A-D-G.

## Scales with fewer than 7 notes

Pentatonic and other short scales now work everywhere: chord building,
inversions, smooth voicing, Free lanes in scale mode, and the arp. Before,
the code assumed 7 notes per octave, so an inversion could land on the
wrong note and degrees drifted out of the scale. White keys still give
degrees 1-7; in a 5-note scale, degrees 6 and 7 wrap round to 1 and 2.

## Transpose (was "spread")

The **spread (semitones)** param is now labelled **transpose
(semitones)**, because that is what it does: it moves the whole chord by
semitones. The chord name now names the chord you hear (a C chord with
transpose +2 shows D). The param id is unchanged, so saved PSETs still load.
For spreading notes apart, use the open and wide voicings.

## Added bass

**Add bass** now adds the chord's root in the octave below the lowest
note. Before, it doubled the lowest note an octave down, which for an
inverted chord was the 3rd or 5th, not the root.

## Arp patterns

- **Pattern degrees from** (Arpeggio > Pattern Library) sets what degree 1
  means in the genre patterns (1-3-5-7 and so on):
  - *chord root* (default): degree 1 is the root of the held chord, so
    1-3-5-7 on the D key plays D F A C.
  - *key*: degree 1 is the key's tonic, as before. 1-3-5-7 always plays
    C E G B in C major.
- Pattern ratchets now play. The x2 and x3 patterns repeat each step 2 or
  3 times, multiplied by **global ratchet x** (capped at 16 hits a step).
  Before, the pattern's ratchet was ignored.

## Tests

```
lua5.4 tests/chordlib_test.lua
lua5.4 tests/sim/scenarios_test.lua
```
