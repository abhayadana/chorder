-- Headless scenario tests for note lifecycle. Run from the repo root:
--   lua tests/sim/scenarios_test.lua
-- Each scenario loads a fresh chorder into the stub runtime, plays notes on a
-- virtual keyboard and checks what is still sounding.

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

real_print(string.format("%d passed, %d failed", passed, failures))
if failures > 0 then os.exit(1) end
