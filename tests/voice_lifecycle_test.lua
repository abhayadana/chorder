-- Run from the repository root: lua tests/voice_lifecycle_test.lua
-- A mock clock lets us exercise stale gates deterministically.
local jobs = {}
clock = {
  run = function(fn) jobs[#jobs+1] = fn end,
  sleep = function(_) end,
}
local V = dofile("lib/voice_lifecycle.lua")
local events = {}
local function attack(lane, owner, route, duration)
  V.on(lane, owner, route,
    function() events[#events+1] = "on:"..route end,
    function() events[#events+1] = "off:"..route end,
    duration)
end
local function expect(expected)
  assert(table.concat(events, " ") == expected,
    "expected "..expected..", got "..table.concat(events, " "))
end
local function reset()
  V.clear()
  events, jobs = {}, {}
end

-- A second owner re-strikes a shared pitch, but the note-off waits for
-- the last owner (e.g. Arp playing a tone the held chord already holds).
attack("chord", 1, "port1:1:60")
attack("arp", "arp", "port1:1:60")
expect("on:port1:1:60 on:port1:1:60")
V.release("arp")
expect("on:port1:1:60 on:port1:1:60")
V.release(1)
expect("on:port1:1:60 on:port1:1:60 off:port1:1:60")
reset()

-- Same-owner retrigger invalidates the previous gate.
attack("arp", "arp", "p", 1)
attack("arp", "arp", "p", 1)
expect("on:p off:p on:p")
jobs[1]()
expect("on:p off:p on:p")
jobs[2]()
expect("on:p off:p on:p off:p")
reset()

-- Releasing a lane must keep notes another lane still holds.
attack("chord", 3, "shared")
attack("freeb", 4, "shared")
attack("freeb", 4, "exclusive")
V.release_lane("freeb")
expect("on:shared on:shared on:exclusive off:exclusive")
V.release(3)
expect("on:shared on:shared on:exclusive off:exclusive off:shared")
reset()

-- Clearing every lane must invalidate all old gate callbacks.
attack("chord", 5, "midi:1:1:60", 1)
attack("free", 6, "midi:2:3:60", 1)
attack("freeb", 7, "mx:pack:60", 1)
attack("arp", "arp", "midi:1:2:62", 1)
V.clear()
assert(#events == 8)
attack("arp", "arp", "midi:1:2:62", 1)
for i=1,4 do jobs[i]() end
assert(#events == 9, "stale gates must not stop new attacks")
jobs[5]()
assert(#events == 10)
reset()

-- Distinct MIDI channels are distinct destinations.
attack("chord", 8, "midi:1:1:60")
attack("chord", 8, "midi:1:2:60")
V.release(8)
assert(#events == 4)
reset()

print("voice_lifecycle: all 5 regression scenarios passed")
