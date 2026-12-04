# Timing

All strum, flam, repeat and arp timing now follows the Norns clock (and so
MIDI clock or Link when Norns is synced to them).

## Strums, flams and repeats

- Each key press starts its own timeline. With **quantize chords** off,
  step 0 plays at once and later steps are timed from the press. Before,
  later steps followed a global tick, so the first gap was a random part of
  a step.
- With quantize on, step 0 waits for the next grid line of the quantize
  division, and later steps follow the grid.
- **Swing** delays every odd grid line by the swing amount (50% = half a
  step). Before, swing used `clock.sync` with odd lengths, which landed
  steps unevenly.
- **Strum step length** (Timing & Feel > Strum) sets what one step means:
  - *quantize division*: one step = the quantize division (as before).
  - *milliseconds*: one step = **strum step (ms)**, 1-250 ms. Use this for
    natural strums of 10-40 ms. It applies to strum, flam spacing, repeat
    gap and humanize timing. Quantize still decides where step 0 lands.
- Panic and leaving the script cancel every note still waiting to play.

## Arp

- Steps wait for the next grid line of the arp division with
  `clock.sync`, so the arp stays locked to the beat and follows tempo
  changes. Before, it timed itself in seconds and drifted.
- Arp swing delays odd grid steps, as above.
- **First step** (Arpeggio > Toggle & Trigger):
  - *next grid step* (default): the first note waits for the grid.
  - *immediately*: the first note plays on the key press, then the arp
    joins the grid. A grid step less than half a step away is skipped so
    two notes don't land together.

## Screen

The screen now redraws 15 times a second on its own clock instead of on
every quantize tick.

## Tests

`lua5.4 tests/sim/scenarios_test.lua` includes 7 timing scenarios
(120 BPM, quantize division 1/4 beat = 0.125 s).
