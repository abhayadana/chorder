-- Chord building and naming tests. Run from the repository root:
--   lua5.4 tests/chordlib_test.lua

if _VERSION < "Lua 5.3" then
  print(_VERSION.." found, but chorder needs Lua 5.3+ (the Norns version).")
  print("Run with lua5.3 or lua5.4, e.g.: lua5.4 tests/chordlib_test.lua")
  os.exit(2)
end

-- Scale tables as musicutil defines them.
local SCALES = {
  ["Major"] = {0, 2, 4, 5, 7, 9, 11},
  ["Natural Minor"] = {0, 2, 3, 5, 7, 8, 10},
  ["Harmonic Minor"] = {0, 2, 3, 5, 7, 8, 11},
  ["Major Pentatonic"] = {0, 2, 4, 7, 9},
  ["Minor Pentatonic"] = {0, 3, 5, 7, 10},
}
package.loaded["musicutil"] = {
  generate_scale_of_length = function(root, name, len)
    local iv, out, i = assert(SCALES[name], name), {}, 0
    while #out < len do out[#out + 1] = root + (i // #iv) * 12 + iv[(i % #iv) + 1]; i = i + 1 end
    return out
  end,
}
local C = dofile("lib/chordlib.lua")

local failures, passed = 0, 0
local function check(name, got, want)
  if got == want then passed = passed + 1
  else failures = failures + 1; print("FAIL  "..name..": expected ["..tostring(want).."], got ["..tostring(got).."]") end
end

-- Builds a chord and its name. Scale root is C (or A for minor scales).
local function chord(scale, root, deg, o)
  o = o or {}
  local sc = C.build_scale(root, scale)
  local notes, qual, nr, info = C.build_chord{
    scale = sc, base_midi = 60, degree = deg,
    chord_type = o.ct or 1, inversion = o.inv or 0, spread = o.spread or 0,
    sus_mode = o.sus or 1, voicing_mode = o.v or 1, add_bass = o.bass,
    last_voiced_notes = o.prev, last_bass_note = o.last_bass,
  }
  local sym = C.symbol_for(notes, qual, nr, {
    chord_type = o.ct or 1, sus_mode = o.sus or 1, inversion = o.inv or 0,
    voicing_mode = o.v or 1, add_bass = o.bass, info = info,
  })
  return notes, sym
end
local function name(scale, root, deg, o) return select(2, chord(scale, root, deg, o)) end
local function list(t) local c = {}; for i, v in ipairs(t) do c[i] = tostring(v) end; return table.concat(c, " ") end

-- Diatonic names in C major, for every degree and chord size.
local want = {
  { "C", "Dm", "Em", "F", "G", "Am", "Bdim" },
  { "Cmaj7", "Dm7", "Em7", "Fmaj7", "G7", "Am7", "Bm7b5" },
  { "Cmaj9", "Dm9", "Em7(b9)", "Fmaj9", "G9", "Am9", "Bm7b5(b9)" },
}
for ct = 1, 3 do
  for deg = 1, 7 do
    check("C major degree "..deg.." type "..ct, name("Major", 48, deg, {ct = ct}), want[ct][deg])
  end
end

-- Inversions keep the chord's name; the bass shows after a slash.
check("first inversion", name("Major", 48, 1, {inv = 1}), "C/E (inv1)")
check("second inversion 7th", name("Major", 48, 5, {ct = 2, inv = 2}), "G7/D (inv2)")
check("third inversion 7th", name("Major", 48, 2, {ct = 2, inv = 3}), "Dm7/C (inv3)")
check("drop 2 keeps the name", name("Major", 48, 6, {ct = 2, v = 2}):match("^Am7"), "Am7")
check("smooth voicing keeps the name", name("Major", 48, 4, {ct = 2, v = 11, last_bass = 52}):match("^Fmaj7"), "Fmaj7")

-- Harmonic minor (A): chords the old triad-shape check named wrongly.
check("harmonic minor i7", name("Harmonic Minor", 45, 1, {ct = 2}), "Am(maj7)")
check("harmonic minor III", name("Harmonic Minor", 45, 3), "C+")
check("harmonic minor III7", name("Harmonic Minor", 45, 3, {ct = 2}), "C+maj7")
check("harmonic minor V7", name("Harmonic Minor", 45, 5, {ct = 2}), "E7")
check("harmonic minor vii7", name("Harmonic Minor", 45, 7, {ct = 2}), "G#dim7")
check("natural minor V7", name("Natural Minor", 45, 5, {ct = 2}), "Em7")

-- Sus chords name the 7th and flag altered 2nds and 4ths.
check("sus4", name("Major", 48, 5, {sus = 3}), "Gsus4")
check("sus2", name("Major", 48, 1, {sus = 2}), "Csus2")
check("7sus4", name("Major", 48, 5, {ct = 2, sus = 3}), "G7sus4")
check("maj7sus2", name("Major", 48, 1, {ct = 2, sus = 2}), "Cmaj7sus2")
check("9sus4", name("Major", 48, 5, {ct = 3, sus = 3}), "G9sus4")
check("sus on the 4th degree is a sharp 4", name("Major", 48, 4, {sus = 3}), "Fsus(#4)")
check("sus2 on the 3rd degree is a flat 2", name("Major", 48, 3, {sus = 2}), "Esus(b2)")

-- Transpose moves the notes and the name together.
local notes, sym = chord("Major", 48, 1, {spread = 2})
check("transpose notes", list(notes), "62 66 69")
check("transpose name", sym, "D")
notes = chord("Major", 48, 1, {spread = 2, v = 8})
check("transpose applies to quartal voicing", notes[1] % 12, 2)
notes = chord("Major", 48, 1, {spread = 2, v = 11, last_bass = 60})
check("transpose applies to smooth voicing", notes[1] % 12 == 2 or notes[1] % 12 == 6 or notes[1] % 12 == 9, true)

-- Added bass is the root, below the lowest note, even when inverted.
notes, sym = chord("Major", 48, 1, {inv = 1, bass = true})
check("bass under inversion is the root", list(notes), "60 64 67 72")
check("bass name", sym, "C (inv1, bass)")
notes = chord("Major", 48, 5, {bass = true})
check("bass in root position", list(notes), "43 55 59 62")

-- Pentatonic scales: five notes per octave, no crash, octaves stay in key.
local penta = C.build_scale(45, "Minor Pentatonic")
check("pentatonic scale size", C.scale_size(penta), 5)
check("major scale size", C.scale_size(C.build_scale(48, "Major")), 7)
check("degree of index wraps at 5", C.degree_of_index(penta, 6), 1)
for deg = 1, 7 do
  local ok, n2 = pcall(chord, "Minor Pentatonic", 45, deg, {ct = 3, inv = 2})
  check("pentatonic degree "..deg.." builds", ok, true)
  if ok then
    local in_scale = true
    for _, n in ipairs(n2) do
      local pc = (n - 45) % 12
      if not (pc == 0 or pc == 3 or pc == 5 or pc == 7 or pc == 10) then in_scale = false end
    end
    check("pentatonic degree "..deg.." stays in the scale", in_scale, true)
  end
end
notes, sym = chord("Minor Pentatonic", 45, 1)
check("pentatonic stack is named by its notes", sym, "A-D-G")
notes = chord("Minor Pentatonic", 45, 1, {inv = 1})
check("pentatonic inversion moves the root up an octave", list(notes), "62 67 69")
notes = chord("Major Pentatonic", 48, 1)
check("major pentatonic stack", list(notes), "60 64 69")

print(passed.." passed, "..failures.." failed")
if failures > 0 then os.exit(1) end
