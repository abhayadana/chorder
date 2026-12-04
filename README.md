# Chorder
A four-voice chord-based instrument for Monome Norns.

See [Note lifecycle and panic](docs/note-lifecycle.md) for how notes are released,
what panic does, and how to run the tests.
See [Timing](docs/timing.md) for strum step length in ms, swing, quantize and the beat-locked arp.
See [Harmony](docs/harmony.md) for chord names, pentatonic scales, transpose, added bass and arp pattern degrees.
See [Cleanup notes](docs/cleanup.md) for strum shapes, mx.samples volume and naming, and division labels.

- Lanes / voices
   - Three performance lanes: **Chord** (main), **Free Play A**, and **Free Play B**
   - MIDI in currently supports only one input device but each lane can be targeted by a different channel
   - On **Chord** lane, white keys play diatonic chords (I-VII) in globally assigned key/scale. Black keys are used for momentary modifiers (assignable in parameters): 7th, 9th, sus2, sus4, or solo
   - **Free Play** lanes can play chords or solo
      - **Free Play** key input mode can be either: white keys (diatonic degrees), all keys - quantized to scale, or all keys chromatic (solo only) 
   - The **Arp** lane receives chord information from the **Chord** lane.
   - Each output lane can target [mx.samples](https://github.com/schollz/mx.samples), MIDI out, or both
   - [nb voices](https://llllllll.co/t/n-b-et-al-v0-1/60374/156?u=modularbeat) work via [nbout](https://github.com/sixolet/nbout)
- Chord engine
   - Triads, 7th, 9th, sus2, sus4, inversions
   - Voicings:
      - None
      - Drop-2: second note from top down an octave
      - Drop-3: third note from top down an octave
      - Drop-2&4: 2nd and 4th from top down an octave
      - Drop-1: Top note down one octave
      - Open position: Keep at least a 5th between any adjacent notes
      - Wide spread: Move 3rd and 5th up an octave
      - Quartal: Rebuild chord in stacked 4ths from root
      - Quintal: Rebuild chord in stacked 5ths from root
      - Nearest voice leading: Each note moves by ≤ interval threshold (e.g., ≤5 semitones) to next chord
      - Smooth inversion: Auto-select inversion minimizing total motion from previous
- Timing & feel
   - Global-clock aware quantize
   - Swing (grid/% modes)
   - Humanize (time/velocity)
   - Strum shapes:
      - Up: Straight low-to-high sweep
      - Down: Straight high-to-low sweep
      - Up/down: Up then down bounce back without repeating
      - Down/up: Down then up bounce back without repeating
      - Random: Random permutation
      - Center-out: Start at median note (if even, start at lower-middle) then alternate outward
      - Outside-in: alternate the edges inward
      - Bass-bounce: Keep returning to lowest note
      - Treble-bounce: Mirror of bass-bounce from the highest note
      - Random (no repeat first): Random order, but never starting on the note the previous strum started on
      - Random (stable ends): Anchor first and last hits, randomize only the middle notes
      - Edge-kiss: Outside-in, then a last tap on both edges: 1,N,2,N-1,…,1,N
      - Ping-pair: Adjacent pairs from the top down, each pair rolled upward: (N-1,N), (N-3,N-2), …
      - Arp-chunk 2-3: Ascend in 2-note then 3-note chunks with a pause between chunks: 1,2 | 3,4,5 | 6,7 …
      - Guitar-rake: Low→high rake whose gaps grow towards the top, with velocity falling 6 per note
      - Harp-gliss split: Lower half upwards, a pause, then the upper half upwards
      - Arp-chunk 2-3 (down): Descending version of 2-3 chunks
      - Guitar-rake (down): High→low rake with the same slow-down and velocity falloff (downstroke)
      - Harp-gliss interleaved: Two hands trading, upper hand first, both rising: 3,1,4,2 for four notes
      - Bass-random: Return to the lowest note between each random upper note: 1,x,1,y,1,z
      - Top-random: Return to the highest note between each random lower note
      - Outer random → mid: Both edges in random order, then the middle notes, working inward from a random side each time
      - Weave lo→hi: A rising serpentine: 1,2,1,3,2,4,3,5 ... (small backsteps while generally climbing)
      - Weave hi→lo: Mirror: N,N-1,N,N-2,N-1,N-3 ... (small backsteps while generally falling)
      - Inside-out (alt): Start near center and alternate sides outward; the starting side flips on every strum (center-out always starts to the right)
      - Inside-out (random): Inside-out expansion but choose left/right randomly at each outward step
      - Odds then evens: Hit odd indices low→high, then even indices low→high: 1,3,5,..., 2,4,6,...
      - Evens then odds: The inverse ordering of Odds then evens
      - Low-half up / high-half down: Split at median: play lower half ascending, then upper half descending
- Arppegiator (pattern library)
   - Patterns include basic (same as strum shapes above from Up to Treble-bounce) and "genre-specific" (according to ChatGPT)
   - Triggering modes: key-held and free-run
   - Timing divisions include triplets and dotted
   - Per-step probability
   - Ratchets and ratchet probability

## Required
- Monome Norns or equivalent
- [mx.samples](https://github.com/schollz/mx.samples) engine & instrument packs installed at
/home/we/dust/audio/mx.samples/<PackName>
- MIDI keyboard/controller (or Grid) for input & output. Chorder was developed and tested using a Novation Launchkey Mini MK3

## Contributing
Pull requests & issues welcome!

## Acknowledgements
- [monome](https://monome.org/) and the [lines community](https://llllllll.co/)
- [infinite digits](https://github.com/schollz) for the amazing mx.samples! (I also borrowed ideas for mx.samples integration from [o-o-o](https://github.com/schollz/o-o-o) and [awake-mx.samples](https://github.com/tomwaters/awake-mx.samples).)
- [modular beat](https://llllllll.co/u/modularbeat) for [dreamsequence](https://github.com/dstroud/dreamsequence). I borrowed lots of ideas from here too!
- ChatGPT/Copilot for assistance with refactoring, patternlib, etc.
