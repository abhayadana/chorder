-- lib/scheduler.lua
-- Beat-based one-shot scheduling for strums, flams and repeat strums.
--
-- A timeline is created when a key is pressed. It says where step 0 lands
-- and how long one step is, so every note of a strum is timed from the key
-- press (or from the next grid line when quantize is on), never from a
-- free-running global tick.
--
--   local t = Sched.timeline{quantize=true, div=1/4, swing=0.2}
--   Sched.run(t, 0, fn)          -- step 0: now, or the next grid line
--   Sched.run(t, 3, fn)          -- three steps later
--   local t2 = Sched.after(t, 5) -- a new timeline starting at step 5
--
-- Steps are either grid steps of `div` beats (with swing delaying odd grid
-- lines), or fixed lengths in beats (`ms_beats`, for strum speed in ms).

local Sched = {}
local EPS = 1e-6
local pending = {}  -- clock ids of jobs still waiting

-- Beat position of grid line k, with swing delaying every odd line.
local function swung(k, div, swing)
  return k * div + ((k % 2 == 1) and swing * div or 0)
end

function Sched.timeline(o)
  local now = clock.get_beats()
  local t = {div = o.div, swing = o.swing or 0, ms_beats = o.ms_beats}
  if o.quantize then
    t.base, t.k0 = 0, math.ceil(now / o.div - EPS)
  else
    t.base, t.k0 = now, 0
  end
  if t.ms_beats then t.start = t.base + swung(t.k0, t.div, t.swing) end
  return t
end

-- Absolute beat of step s on timeline t.
function Sched.beat_of(t, s)
  if t.ms_beats then return t.start + s * t.ms_beats end
  return t.base + swung(t.k0 + s, t.div, t.swing)
end

-- A timeline that starts s steps into t (used by repeat strum).
function Sched.after(t, s)
  if t.ms_beats then
    return {div = t.div, swing = t.swing, ms_beats = t.ms_beats, start = Sched.beat_of(t, s)}
  end
  return {div = t.div, swing = t.swing, base = t.base, k0 = t.k0 + s}
end

-- Run fn at an absolute beat. Runs at once, with no coroutine, when due.
function Sched.at(beat, fn)
  local wait = beat - clock.get_beats()
  if wait <= EPS then fn(); return end
  local id
  id = clock.run(function()
    clock.sleep(wait * clock.get_beat_sec())
    if id then pending[id] = nil end
    fn()
  end)
  pending[id] = true
end

function Sched.run(t, s, fn) Sched.at(Sched.beat_of(t, s), fn) end

-- Drop every job still waiting (panic, script exit).
function Sched.cancel_all()
  for id in pairs(pending) do clock.cancel(id) end
  pending = {}
end

return Sched
