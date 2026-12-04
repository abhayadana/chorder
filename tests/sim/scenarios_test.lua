-- Headless scenario tests for note lifecycle. Run from the repo root:
--   lua tests/sim/scenarios_test.lua
-- Each scenario loads a fresh chorder into the stub runtime, plays notes on a
-- virtual keyboard and checks what is still sounding.

if _VERSION < "Lua 5.3" then
  print(_VERSION.." found, but chorder needs Lua 5.3+ (the Norns version).")
  print("Run with lua5.3 or lua5.4, e.g.: lua5.4 tests/sim/scenarios_test.lua")
  os.exit(2)
end

local real_print = print
local failures, passed = 0, 0

local function fresh()
  dofile("tests/sim/norns_stub.lua")
  math.randomseed(1)
  dofile("chorder.lua")
  init()
  params:set("chorder_midi_in_dev", 2)  -- input = port 1 ("kbd")
end

local function scenario(name, fn)
  -- Abort runaway loops (the old event queue could hang on repeat strum).
  debug.sethook(function() error("hang: instruction limit reached", 2) end, "", 5e7)
  local ok, err = pcall(function() fresh(); fn() end)
  debug.sethook()
  if ok then passed = passed + 1; real_print("ok    "..name)
  else failures = failures + 1; real_print("FAIL  "..name.."\n      "..tostring(err)) end
end

local function expect_silent(when)
  local s = STUCK()
  assert(s == "", when..": still sounding ["..s.."]")
end

scenario("repeat strum with strum 0 and gap 0 does not hang", function()
  params:set("chorder_out_mode", 3); params:set("chorder_strum_repeat", 2)
  NOTE(60, 100); ADVANCE(0.3); NOTE(60, 0); ADVANCE(1)
  expect_silent("after release")
end)

scenario("repeat strum stops on release", function()
  params:set("chorder_out_mode", 3); params:set("chorder_strum_repeat", 2); params:set("chorder_strum", 2)
  NOTE(60, 100); ADVANCE(0.3); NOTE(60, 0); ADVANCE(2)
  expect_silent("2 s after release")
end)

scenario("quick tap during a slow strum leaves nothing hanging", function()
  params:set("chorder_out_mode", 3); params:set("chorder_strum", 4)
  NOTE(60, 100); ADVANCE(0.05); NOTE(60, 0); ADVANCE(3)
  expect_silent("after the strum would have finished")
end)

scenario("quantized chord released before the tick", function()
  params:set("chorder_out_mode", 3); params:set("chorder_quantize", 2)
  NOTE(60, 100); ADVANCE(0.01); NOTE(60, 0); ADVANCE(1)
  expect_silent("after the tick")
end)

scenario("overlapping chords keep shared notes", function()
  params:set("chorder_out_mode", 3)
  NOTE(65, 100); ADVANCE(0.1); NOTE(69, 100); ADVANCE(0.1); NOTE(65, 0); ADVANCE(0.1)
  local s = STUCK()
  assert(s == "1:1:69 1:1:72 1:1:76", "Am should be intact, got ["..s.."]")
  NOTE(69, 0); ADVANCE(0.1)
  expect_silent("after both released")
end)

scenario("arp over a held chord on the same instrument sounds every step", function()
  params:set("arp_material", 1); params:set("arp_enable", 2)
  NOTE(60, 100); ADVANCE(0.01); LOG = {}
  ADVANCE(1.0)  -- 1/4-beat steps at 120 BPM = 8 steps
  local ons = COUNT_ONS()
  assert(ons >= 8, "expected at least 8 arp note-ons, got "..ons)
  NOTE(60, 0); ADVANCE(0.5)
  expect_silent("after release")
end)

scenario("arp's last note stops when the key is released", function()
  params:set("arp_material", 1); params:set("arp_enable", 2)
  NOTE(60, 100); ADVANCE(0.6); NOTE(60, 0); ADVANCE(0.5)
  expect_silent("after release")
end)

scenario("K3 panic silences Free lane MIDI and mx.samples", function()
  params:set("free_enable", 2); params:set("free_out_mode", 3); params:set("free_mode", 1)
  NOTE(64, 100, 2); NOTE(60, 100); ADVANCE(0.1)
  key(3, 1); ADVANCE(0.1)
  expect_silent("after panic")
end)

scenario("changing the MIDI channel while a chord is held", function()
  params:set("chorder_out_mode", 3)
  NOTE(60, 100); ADVANCE(0.1)
  params:set("chorder_midi_out_ch", 2); ADVANCE(0.1)
  NOTE(60, 0); ADVANCE(0.1)
  expect_silent("after channel change and release")
end)

scenario("MIDI gate retrigger does not cut the newer note", function()
  params:set("chorder_out_mode", 3); params:set("chorder_midi_gate", 5) -- 100% of a tick
  NOTE(60, 100); ADVANCE(0.1); NOTE(60, 0)
  NOTE(60, 100); ADVANCE(0.06)  -- the first gate would end here
  local s = STUCK()
  assert(s:find("1:1:60", 1, true), "re-struck chord was cut early: ["..s.."]")
  NOTE(60, 0); ADVANCE(1)
  expect_silent("after release")
end)

-- ---- timing (120 BPM: one beat = 0.5 s, quantize division 1/16 = 0.125 s)

local function near(a, b) return math.abs(a - b) < 0.0005 end
local function expect_times(got, want, what)
  local g = {}
  for i = 1, #want do g[i] = got[i] and string.format("%.4f", got[i]) or "nil" end
  for i = 1, #want do
    assert(got[i] and near(got[i], want[i]),
      what..": expected "..table.concat(want, " ").." got "..table.concat(g, " "))
  end
end

scenario("strum steps are timed from the key press, not a global tick", function()
  params:set("chorder_out_mode", 3); params:set("chorder_strum", 1)
  ADVANCE(0.03); NOTE(60, 100); ADVANCE(0.5)
  expect_times(ON_AT(), {0.03, 0.155, 0.28}, "unquantized strum")
end)

scenario("quantized chord starts on the next grid line", function()
  params:set("chorder_out_mode", 3); params:set("chorder_quantize", 2); params:set("chorder_strum", 1)
  ADVANCE(0.03); NOTE(60, 100); ADVANCE(0.5)
  expect_times(ON_AT(), {0.125, 0.25, 0.375}, "quantized strum")
end)

scenario("swing delays odd grid lines by the swing amount", function()
  params:set("chorder_out_mode", 3); params:set("chorder_quantize", 2); params:set("chorder_strum", 1)
  params:set("chorder_swing_mode", 2); params:set("chorder_swing_pct", 50)
  ADVANCE(0.01); NOTE(60, 100); ADVANCE(0.6)
  -- grid lines 1, 2, 3: line 1 and 3 are odd and move 0.0625 s later
  expect_times(ON_AT(), {0.1875, 0.25, 0.4375}, "swung strum")
end)

scenario("strum speed in milliseconds", function()
  params:set("chorder_out_mode", 3); params:set("chorder_strum", 1)
  params:set("chorder_step_unit", 2); params:set("chorder_step_ms", 20)
  ADVANCE(0.03); NOTE(60, 100); ADVANCE(0.5)
  expect_times(ON_AT(), {0.03, 0.05, 0.07}, "20 ms strum")
end)

scenario("arp steps land on the beat grid", function()
  params:set("arp_out_mode", 3); params:set("arp_enable", 2)
  ADVANCE(0.03); NOTE(60, 100); local from = #ON_TIMES + 1
  ADVANCE(0.6)
  expect_times(ON_AT(from), {0.125, 0.25, 0.375, 0.5}, "arp grid")
end)

scenario("arp swing delays odd steps", function()
  params:set("arp_out_mode", 3); params:set("arp_enable", 2)
  params:set("arp_swing_mode", 2); params:set("arp_swing_pct", 50)
  ADVANCE(0.01); NOTE(60, 100); local from = #ON_TIMES + 1
  ADVANCE(0.6)
  expect_times(ON_AT(from), {0.1875, 0.25, 0.4375, 0.5}, "arp swing")
end)

scenario("arp can start immediately on the key press", function()
  params:set("arp_out_mode", 3); params:set("arp_enable", 2); params:set("arp_start", 2)
  ADVANCE(0.1); NOTE(60, 100); local from = #ON_TIMES + 1
  ADVANCE(0.4)
  -- plays at 0.1, skips the 0.125 grid line (too close), then stays on grid
  expect_times(ON_AT(from), {0.1, 0.25, 0.375, 0.5}, "immediate arp")
end)


-- ---- harmony (arp patterns over the held chord)

-- Selects an arp pattern by genre and name, with MIDI out on channel 5.
local function arp_pattern(genre, name)
  params:set("arp_out_mode", 3); params:set("arp_midi_out_ch", 5)
  local function idx(id, want)
    for i, o in ipairs(params:lookup_param(id).options) do if o == want then return i end end
    error("no option "..want.." in "..id)
  end
  params:set("arp_pat_genre", idx("arp_pat_genre", genre))
  params:set("arp_pat_name", idx("arp_pat_name", name))
  params:set("arp_enable", 2)
end
-- Note names of channel-5 note-ons since index `from`, in order.
local NAMES = {"C","C#","D","D#","E","F","F#","G","G#","A","A#","B"}
local function arp_notes(from)
  local out = {}
  for i = from, #ON_TIMES do
    local ch, n = ON_TIMES[i].key:match("^%d+:(%d+):(%d+)$")
    if ch == "5" then out[#out + 1] = NAMES[(tonumber(n) % 12) + 1] end
  end
  return table.concat(out, " ")
end

scenario("arp pattern degrees follow the held chord", function()
  arp_pattern("Jazz", "jazz · 1-3-5-7")
  ADVANCE(0.01); NOTE(62, 100); local from = #ON_TIMES + 1  -- D key = Dm
  ADVANCE(0.5)
  local got = arp_notes(from)
  assert(got == "D F A C", "expected Dm7 tones, got ["..got.."]")
end)

scenario("arp pattern degrees can stay on the key", function()
  arp_pattern("Jazz", "jazz · 1-3-5-7"); params:set("arp_degrees", 2)
  ADVANCE(0.01); NOTE(62, 100); local from = #ON_TIMES + 1
  ADVANCE(0.5)
  local got = arp_notes(from)
  assert(got == "C E G B", "expected key degrees, got ["..got.."]")
end)

scenario("pattern ratchets multiply the global ratchet", function()
  arp_pattern("Jazz", "jazz · 1-3-5-7 · x2")
  ADVANCE(0.01); NOTE(60, 100); local from = #ON_TIMES + 1
  ADVANCE(0.6)  -- four steps (0.125 .. 0.5 s), each hit twice
  local n1 = select(2, arp_notes(from):gsub("%S+", ""))
  assert(n1 == 8, "x2 pattern: expected 8 hits in 4 steps, got "..n1)
  params:set("arp_step_ratchet", 2); from = #ON_TIMES + 1
  ADVANCE(0.5)  -- the next four steps, each hit four times
  local n2 = select(2, arp_notes(from):gsub("%S+", ""))
  assert(n2 == 16, "x2 pattern with global x2: expected 16 hits, got "..n2)
end)


-- ---- cleanup (strums, mx.samples)

scenario("mx.samples volume sets amp and leaves velocity alone", function()
  NOTE(60, 100); ADVANCE(0.1); NOTE(60, 0); ADVANCE(0.1)
  local full = MX_LAST
  params:set("chorder_mx_vol_pct", 50)
  NOTE(60, 100); ADVANCE(0.1)
  assert(MX_LAST and MX_LAST.name == "piano", "instrument should be named by folder")
  assert(MX_LAST.velocity == full.velocity,
    "velocity changed with volume: "..tostring(full.velocity).." -> "..tostring(MX_LAST.velocity))
  assert(math.abs(full.amp - 1) < 1e-9 and math.abs(MX_LAST.amp - 0.5) < 1e-9,
    "amp should go 1 -> 0.5, got "..tostring(full.amp).." -> "..tostring(MX_LAST.amp))
  local opts = params:lookup_param("chorder_mx_voice").options
  assert(#opts == 1 and opts[1] == "piano", "only folders are instruments: "..table.concat(opts, ","))
end)

scenario("arp random order plays every note once per cycle", function()
  params:set("arp_out_mode", 3); params:set("arp_midi_out_ch", 5); params:set("arp_material", 1)
  params:set("arp_order", 5)  -- random
  params:set("arp_enable", 2)
  ADVANCE(0.01); NOTE(60, 100); local from = #ON_TIMES + 1
  ADVANCE(1.5)  -- 12 steps = 4 cycles of a 3-note chord
  local got = {}
  for i = from, #ON_TIMES do
    local ch, n = ON_TIMES[i].key:match("^%d+:(%d+):(%d+)$")
    if ch == "5" then got[#got + 1] = tonumber(n) % 12 end
  end
  assert(#got >= 12, "expected 12 arp notes, got "..#got)
  for c = 0, 3 do
    local seen = {}
    for k = 1, 3 do seen[got[c * 3 + k]] = true end
    assert(seen[0] and seen[4] and seen[7], "cycle "..(c + 1).." repeated a note")
  end
end)

scenario("guitar rake strum slows down", function()
  params:set("chorder_out_mode", 3); params:set("chorder_strum", 2)
  params:set("chorder_strum_type", 15)
  ADVANCE(0.01); local from = #ON_TIMES + 1; NOTE(60, 100)
  ADVANCE(1.5)
  local t = {}
  for i = from, #ON_TIMES do t[#t + 1] = ON_TIMES[i].t end
  assert(#t == 3, "expected 3 notes, got "..#t)
  assert(t[3] - t[2] > t[2] - t[1] + 1e-6, "gaps should grow: "..table.concat(t, ","))
end)

real_print(string.format("%d passed, %d failed", passed, failures))
if failures > 0 then os.exit(1) end
