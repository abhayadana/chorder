-- Strum shape tests. Run from the repository root:
--   lua5.4 tests/strum_test.lua

if _VERSION < "Lua 5.3" then
  print(_VERSION.." found, but chorder needs Lua 5.3+ (the Norns version).")
  print("Run with lua5.3 or lua5.4, e.g.: lua5.4 tests/strum_test.lua")
  os.exit(2)
end

local Strum = dofile("lib/strum.lua")
local failures, passed = 0, 0
local function check(name, ok, detail)
  if ok then passed = passed + 1
  else failures = failures + 1; print("FAIL  "..name..(detail and (": "..detail) or "")) end
end
local function list(t) local c = {}; for i, v in ipairs(t) do c[i] = tostring(v) end; return table.concat(c, ",") end
local function straight(m) local t = {}; for k = 1, m do t[k] = k - 1 end; return t end

-- Shapes with a random order are left out of the fixed-order checks.
local RANDOM = { [5]=true, [10]=true, [11]=true, [20]=true, [21]=true, [22]=true, [26]=true }

-- What a listener hears from one strum: the order plus its timing and velocity.
local function signature(stype, n)
  local ord = Strum.make(n, stype, nil)
  local offs = Strum.shape_offsets(stype, straight(#ord))
  local vel = {}
  for k = 1, #ord do vel[k] = Strum.vel_delta(stype, k) end
  return list(ord).." @"..list(offs).." v"..list(vel)
end

-- Every fixed shape sounds different from every other one, for 4-6 notes.
-- (Three notes have only six orders, so some shapes must overlap there.)
for _, n in ipairs({4, 5, 6}) do
  local seen = {}
  for stype = 1, #Strum.TYPES do
    if not RANDOM[stype] then
      local sig = signature(stype, n)
      check(n.." notes: "..Strum.TYPES[stype].." is distinct", seen[sig] == nil,
        "same as "..tostring(seen[sig] and Strum.TYPES[seen[sig]]).." ("..sig..")")
      seen[sig] = seen[sig] or stype
    end
  end
end

-- Every order plays every note at least once, for 1-8 notes.
for stype = 1, #Strum.TYPES do
  for n = 1, 8 do
    local ord = Strum.make(n, stype, nil)
    local hit = {}
    for _, i in ipairs(ord) do hit[i] = true; if i < 1 or i > n then hit.bad = true end end
    local all = not hit.bad
    for i = 1, n do if not hit[i] then all = false end end
    check(Strum.TYPES[stype].." with "..n.." notes covers every note", all, list(ord))
  end
end

-- Specific shapes from the README.
check("weave lo-hi", list(Strum.make(5, 23)) == "1,2,1,3,2,4,3,5", list(Strum.make(5, 23)))
check("weave hi-lo", list(Strum.make(5, 24)) == "5,4,5,3,4,2,3,1", list(Strum.make(5, 24)))
check("guitar rake slows down", list(Strum.shape_offsets(15, straight(4))) == "0,1,2,4",
  list(Strum.shape_offsets(15, straight(4))))
check("guitar rake velocity falls off", Strum.vel_delta(15, 4) == -18)
check("arp chunk pauses after 2 then 3 notes",
  list(Strum.shape_offsets(14, straight(7))) == "0,1,3,4,5,7,8", list(Strum.shape_offsets(14, straight(7))))
check("harp split pauses between halves", list(Strum.shape_offsets(16, straight(4))) == "0,1,4,5")
check("stacked chords stay stacked", list(Strum.shape_offsets(15, {0, 0, 0})) == "0,0,0")

-- State: random no-repeat first never starts where the last strum started.
math.randomseed(7)
local st, last = nil, nil
local ok = true
for _ = 1, 200 do
  local ord
  ord, st = Strum.make(4, 10, st)
  if ord[1] == last then ok = false end
  last = ord[1]
end
check("random no-repeat first never repeats the first note", ok)

-- Inside-out (alt) flips its starting side on every strum.
local s2 = nil
local a, b
a, s2 = Strum.make(5, 25, s2)
b, s2 = Strum.make(5, 25, s2)
check("inside-out alt flips sides", list(a) ~= list(b), list(a).." / "..list(b))

print(passed.." passed, "..failures.." failed")
if failures > 0 then os.exit(1) end
