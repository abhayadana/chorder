# Note lifecycle and panic

This release fixes hanging notes, the repeat-strum hang and an incomplete
panic. It adds no new controls. Musical settings behave as before, except
for the hold-to-strum change below.

## What changed

- **Event queue.** Events scheduled from inside another event now wait for
  the next tick. Before, repeat strum with strum 0 and gap 0 could hang the
  script on a single key press.
- **Note ownership.** `lib/voice_lifecycle.lua` records every note with the
  port, channel or sample instrument it was sent to. Its note-off always goes
  to that same place, even if you change the channel, port or instrument
  while it is held.
- **Shared pitches.** When two lanes (or two held chords) play the same
  pitch on the same destination, each one strikes it, and the note-off is
  sent only when the last of them lets go. Arp notes over a held chord on
  the same instrument still sound.
- **Release.** Letting go of a key cancels any strum, flam or repeat notes
  still waiting to play. The old "hold-to-strum" settings are hidden; their
  ids are kept so saved presets still load.
- **Gates.** A MIDI gate timer can no longer cut off a newer hit of the
  same note.
- **Arp.** It follows every held chord key, not just the last one. Its
  last note stops when you release the keys. Turning it off cancels ratchet
  and humanize notes that were already scheduled. Trigger mode "latch" now
  works.
- **Panic (K3).** Clears queued notes and all lanes, stops all 40
  mx.samples voices directly, and sends All Notes Off (CC 123) on every MIDI
  port and channel in use. Settings changes that panicked before still do,
  and input or instrument changes now flush notes first.
- **Startup.** Saved settings load at launch (`params:default()` then
  `params:bang()`), and the Chord MIDI output uses the saved port instead
  of always port 1.
- **Exit.** Leaving the script cancels the clock loops and stops the arp.

## Tests

From the repository root, with Lua 5.3 or newer:

```
lua tests/voice_lifecycle_test.lua
lua tests/sim/scenarios_test.lua
lua tests/chordlib_test.lua
lua tests/strum_test.lua
```

`tests/sim` loads the real `chorder.lua` into a small stand-in for the
Norns runtime (virtual clock, MIDI ports and mx.samples), plays notes and
checks what is still sounding. The unpatched script fails 9 of its 10
scenarios.

## Check on the Norns before playing live

1. Chord and Free A/B: slow strum, quick release, re-strike and flam.
2. Repeat strum for several cycles, release, and listen for silence. Also
   try strum 0 with gap 0.
3. Hold two chords that share notes and release one. The other should keep
   all its notes.
4. Arp over a held chord on the same instrument: every step should sound.
   Release and check that the last note stops. Try high ratchet and
   humanize, and turn the arp off mid-step.
5. Change the output channel, port, mode or instrument while notes are held.
   Watch for note-offs on the original destination.
6. Press K3 while Chord, Free and Arp all play to MIDI and mx.samples.
7. Save a PSET with a non-default arp genre and pattern, reload the script,
   and check that both come back.
8. Leave or reload the script while playing, and check external synths for
   hanging notes.
