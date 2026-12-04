-- Minimal headless stand-in for the norns runtime, for chorder scenario tests.
-- Provides a virtual clock, fake MIDI ports, a fake mx.samples and a small
-- params implementation. Load it, then dofile("chorder.lua") and call init().

NOW, TEMPO, LOG = 0, 120, {}
ON_TIMES = {}   -- {t=seconds, key=...} for every note-on, in order
SOUNDING = {}   -- "port:ch:note" -> true while a MIDI note is on
MX_ON = {}      -- "mx:name:note" -> true while an mx.samples voice is on
MX_LAST = nil   -- name, velocity and amp of the last mx.samples note-on

local SCALES = { Major = {0,2,4,5,7,9,11} }
package.loaded["musicutil"] = {
  SCALES = {{name="Major"}},
  generate_scale_of_length = function(root, name, len)
    local iv, out, i = SCALES[name] or SCALES.Major, {}, 0
    while #out < len do out[#out+1] = root + (i // #iv) * 12 + iv[(i % #iv) + 1]; i = i + 1 end
    return out
  end,
}
util = {
  clamp = function(v, a, b) return math.max(a, math.min(b, v)) end,
  round = function(x) return math.floor(x + 0.5) end,
  time = function() return NOW end,
  scandir = function() return {"piano/", "notes.txt"} end,
  acronym = function(s) return s end,
}
_path = { audio = "/nonexistent/" }
screen = setmetatable({}, {__index = function() return function() end end})
engine = { mxsamplesoff = function() MX_ON = {} end }

-- Cooperative clock on virtual time. ADVANCE(seconds) runs everything due.
local jobs, next_id = {}, 0
local function beat() return 60 / TEMPO end
clock = {}
function clock.run(fn) next_id = next_id + 1; jobs[next_id] = {co=coroutine.create(fn), wake=NOW, id=next_id}; return next_id end
function clock.cancel(id) if id then jobs[id] = nil end end
function clock.sleep(s) coroutine.yield(NOW + s) end
function clock.sync(b)
  local nb = (math.floor((NOW / beat()) / b + 1e-9) + 1) * b
  coroutine.yield(nb * beat())
end
function clock.get_tempo() return TEMPO end
function clock.get_beats() return NOW / beat() end
function clock.get_beat_sec() return beat() end
function ADVANCE(t)
  local target = NOW + t
  while true do
    local best
    for _, j in pairs(jobs) do if not best or j.wake < best.wake then best = j end end
    if not best or best.wake > target then break end
    NOW = math.max(NOW, best.wake)
    -- A clock job that never yields is a hang; abort it instead of spinning.
    debug.sethook(best.co, function() error("hang: clock job never yielded", 2) end, "", 2e7)
    local ok, w = coroutine.resume(best.co)
    if not ok then error(w) end
    if coroutine.status(best.co) == "dead" then jobs[best.id] = nil else best.wake = w end
  end
  NOW = target
end

-- MIDI: port 1 is the keyboard, port 2 a synth.
local function device(port)
  local function key(n, ch) return port..":"..ch..":"..n end
  return {
    note_on = function(_, n, v, ch) SOUNDING[key(n, ch)] = true; LOG[#LOG+1] = "on "..key(n, ch); ON_TIMES[#ON_TIMES+1] = {t=NOW, key=key(n, ch)} end,
    note_off = function(_, n, _, ch) SOUNDING[key(n, ch)] = nil; LOG[#LOG+1] = "off "..key(n, ch) end,
    cc = function(_, cc, _, ch)
      if cc == 123 then for k in pairs(SOUNDING) do if k:match("^"..port..":"..ch..":") then SOUNDING[k] = nil end end end
    end,
  }
end
midi = { vports = {{name="kbd"}, {name="synth"}}, to_msg = function(d) return d end }
INPUT = nil
local ports = {}  -- one device object per port, as on norns
function midi.connect(p)
  ports[p] = ports[p] or device(p)
  if p == 1 then INPUT = ports[p] end
  return ports[p]
end

-- params
local P, order = {}, {}
local function mk(id, kind, def, opts, lo, hi)
  P[id] = {id=id, kind=kind, value=def, options=opts, count=opts and #opts, min=lo, max=hi}
  order[#order+1] = id
end
params = {}
function params:add_option(id, _, opts, def) mk(id, "option", def or 1, opts) end
function params:add_number(id, _, lo, hi, def) mk(id, "number", def, nil, lo, hi) end
function params:add_trigger(id) mk(id, "trigger", 0) end
function params:add_binary(id, _, _, def) mk(id, "number", def or 0, nil, 0, 1) end
function params:add_control(id) mk(id, "number", 0) end
function params:add(t) mk(t.id, "number", 0) end
function params:add_separator() end
function params:add_group() end
function params:set_action(id, fn) if P[id] then P[id].action = fn end end
function params:lookup_param(id) return P[id] end
function params:get(id) return P[id] and P[id].value end
function params:set(id, v)
  local p = P[id]; if not p then return end
  if p.kind == "option" then v = util.clamp(v, 1, p.count or #p.options)
  elseif p.min then v = util.clamp(v, p.min, p.max) end
  p.value = v
  if p.action then p.action(v) end
end
function params:delta(id, d) self:set(id, (P[id].value or 0) + d) end
function params:hide() end
function params:show() end
function params:default() end
function params:bang()
  for _, id in ipairs(order) do
    local p = P[id]
    if p.action and p.kind ~= "trigger" then p.action(p.value) end
  end
end

-- mx.samples stand-in
local mxs = { new = function() return {
  on = function(_, d) MX_LAST = {name=d.name, velocity=d.velocity, amp=d.amp}; MX_ON["mx:"..d.name..":"..d.midi] = true; LOG[#LOG+1] = "on mx:"..d.name..":"..d.midi; ON_TIMES[#ON_TIMES+1] = {t=NOW, key="mx:"..d.name..":"..d.midi} end,
  off = function(_, d) MX_ON["mx:"..d.name..":"..d.midi] = nil; LOG[#LOG+1] = "off mx:"..d.name..":"..d.midi end,
} end }
function include(path)
  if path == "mx.samples/lib/mx.samples" then return mxs end
  return dofile(path..".lua")
end
print = function() end  -- keep the script's console chatter out of test output

-- Helpers for scenarios
function NOTE(note, vel, ch)
  INPUT.event({type = vel > 0 and "note_on" or "note_off", note=note, vel=vel, ch=ch or 1})
end
function STUCK()
  local t = {}
  for k in pairs(SOUNDING) do t[#t+1] = k end
  for k in pairs(MX_ON) do t[#t+1] = k end
  table.sort(t)
  return table.concat(t, " ")
end
-- Distinct note-on times (seconds, rounded to 0.1 ms) since index `from`.
function ON_AT(from)
  local seen, out = {}, {}
  for i = (from or 1), #ON_TIMES do
    local t = math.floor(ON_TIMES[i].t * 10000 + 0.5) / 10000
    if not seen[t] then seen[t] = true; out[#out+1] = t end
  end
  table.sort(out)
  return out
end
function COUNT_ONS()
  local n = 0
  for _, l in ipairs(LOG) do if l:sub(1, 3) == "on " then n = n + 1 end end
  return n
end
