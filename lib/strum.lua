-- lib/strum.lua
-- Flat strum type list (no families), compatible with chorder.lua
-- Exposes:
--   Strum.TYPES                 -> ordered names
--   Strum.index_by_name(name)   -> index
--   Strum.make(n, idxOrName, state) -> orderTbl, state
--   Strum.shape_offsets(idxOrName, offs) -> offs with the shape's timing
--   Strum.vel_delta(idxOrName, k)        -> velocity change for note k

local Strum = {}

-- ===== utilities =====
local function clamp(v, lo, hi) if v < lo then return lo elseif v > hi then return hi else return v end end
local function reverse_inplace(t) local i, j = 1, #t; while i < j do t[i], t[j] = t[j], t[i]; i = i + 1; j = j - 1 end end
local function shuffle_inplace(t) for i = #t, 2, -1 do local j = math.random(i); t[i], t[j] = t[j], t[i] end end
local function range_up(n) local t = {}; for i=1,n do t[i]=i end; return t end
local function range_down(n) local t = {}; local k=1; for i=n,1,-1 do t[k]=i; k=k+1 end; return t end

-- ===== base patterns (keep original behavior) =====
local function seq_up(n) return range_up(n) end
local function seq_down(n) return range_down(n) end

local function seq_up_down(n)
  if n <= 1 then return {1} end
  local t = {}; for i=1,n do t[#t+1] = i end
  for i=n-1,2,-1 do t[#t+1] = i end
  return t
end

local function seq_down_up(n)
  if n <= 1 then return {1} end
  local t = {}; for i=n,1,-1 do t[#t+1] = i end
  for i=2,n-1 do t[#t+1] = i end
  return t
end

local function seq_random(n) local t = range_up(n); shuffle_inplace(t); return t end

local function seq_center_out(n)
  if n == 1 then return {1} end
  local c = math.floor((n+1)/2)
  local out, L, R = {c}, c-1, c+1
  while (#out < n) do
    if R <= n then out[#out+1] = R; R = R + 1 end
    if #out >= n then break end
    if L >= 1 then out[#out+1] = L; L = L - 1 end
  end
  return out
end

local function seq_outside_in(n)
  if n <= 2 then return range_up(n) end
  local out, L, R = {}, 1, n
  while L <= R do
    out[#out+1] = L
    if L < R then out[#out+1] = R end
    L = L + 1; R = R - 1
  end
  return out
end

local function seq_bass_bounce(n)
  if n <= 1 then return {1} end
  local t = {1}
  for i=2,n do t[#t+1] = i end
  t[#t+1] = 1
  return t
end

local function seq_treble_bounce(n)
  if n <= 1 then return {1} end
  local t = {n}
  for i=n-1,1,-1 do t[#t+1] = i end
  t[#t+1] = n
  return t
end

-- Random order, but never start on the note the previous strum started on.
local function seq_random_no_repeat_first(n, state)
  if n <= 1 then return {1} end
  local t = range_up(n)
  shuffle_inplace(t)
  if t[1] == state.last_first then
    local j = math.random(2, n)
    t[1], t[j] = t[j], t[1]
  end
  return t
end

local function seq_random_stable_ends(n)
  if n <= 2 then return range_up(n) end
  local mid = {}
  for i=2,n-1 do mid[#mid+1] = i end
  shuffle_inplace(mid)
  local t = {1}
  for _,i in ipairs(mid) do t[#t+1] = i end
  t[#t+1] = n
  return t
end

-- Outside-in, then a last tap on both edges: 1,n,2,n-1,...,1,n.
local function seq_edge_kiss(n)
  if n <= 2 then return range_up(n) end
  local t = seq_outside_in(n)
  t[#t+1] = 1
  t[#t+1] = n
  return t
end

-- Adjacent pairs from the top down, each pair rolled upward:
-- (n-1,n), (n-3,n-2), ... e.g. 3,4,1,2 for four notes.
local function seq_ping_pair(n)
  if n <= 1 then return {1} end
  local t, hi = {}, n
  while hi >= 2 do
    t[#t+1] = hi - 1
    t[#t+1] = hi
    hi = hi - 2
  end
  if hi == 1 then t[#t+1] = 1 end
  return t
end

-- Low to high; the timing adds a pause after each 2- and 3-note chunk
-- (see CHUNK_PAUSES below).
local function seq_arp_chunk_23(n) return range_up(n) end
local function seq_arp_chunk_23_down(n) return range_down(n) end

-- Rakes are plain up/down orders; their feel is the slow-down and the
-- velocity falloff in Strum.feel.
local function seq_guitar_rake(n) return range_up(n) end
local function seq_guitar_rake_down(n) return range_down(n) end

-- Low half up, a two-step pause, high half up (the pause is in Strum.feel).
local function seq_harp_gliss_split(n) return range_up(n) end

-- Two hands trading, high hand first, both rising: 3,1,4,2 for four notes.
local function seq_harp_gliss_split_interleaved(n)
  if n <= 2 then return range_up(n) end
  local half = math.floor(n/2)
  local t, i, j = {}, 1, half+1
  while i <= half or j <= n do
    if j <= n   then t[#t+1] = j; j = j + 1 end
    if i <= half then t[#t+1] = i; i = i + 1 end
  end
  return t
end

-- Keep coming back to the lowest note between random upper notes.
local function seq_bass_random(n)
  if n <= 1 then return {1} end
  local rest = {}
  for i=2,n do rest[#rest+1] = i end
  shuffle_inplace(rest)
  local t = {}
  for _, i in ipairs(rest) do t[#t+1] = 1; t[#t+1] = i end
  return t
end

-- Keep coming back to the highest note between random lower notes.
local function seq_top_random(n)
  if n <= 1 then return {1} end
  local rest = {}
  for i=1,n-1 do rest[#rest+1] = i end
  shuffle_inplace(rest)
  local t = {}
  for _, i in ipairs(rest) do t[#t+1] = n; t[#t+1] = i end
  return t
end

-- Both edges in random order, then the middle notes from the outside in.
local function seq_outer_random_mid(n)
  if n == 1 then return {1} end
  if n == 2 then return {1,2} end
  local out = (math.random() < 0.5) and {1, n} or {n, 1}
  local L, R = 2, n - 1
  while L <= R do
    if math.random() < 0.5 then out[#out+1] = L; L = L + 1
    else out[#out+1] = R; R = R - 1 end
  end
  return out
end

-- Rising serpentine with small backsteps: 1,2,1,3,2,4,3,5...
local function seq_weave_lo_hi(n)
  if n <= 1 then return {1} end
  local out = {1}
  for k = 2, n do
    out[#out+1] = k
    if k < n then out[#out+1] = k - 1 end
  end
  return out
end

-- Mirror of the above: n,n-1,n,n-2,n-1,...
local function seq_weave_hi_lo(n)
  local out = seq_weave_lo_hi(n)
  for i = 1, #out do out[i] = n + 1 - out[i] end
  return out
end

-- Inside-out, alternating sides, starting to the left (center-out starts
-- to the right). The starting side flips on every strum.
local function seq_inside_out_alt(n, state)
  if n == 1 then return {1} end
  local c = math.floor((n+1)/2)
  local L, R = c-1, c+1
  local out, take_left = {c}, not state.alt_flip
  while #out < n do
    if take_left and L >= 1 then out[#out+1] = L; L = L - 1
    elseif (not take_left) and R <= n then out[#out+1] = R; R = R + 1
    elseif L >= 1 then out[#out+1] = L; L = L - 1
    elseif R <= n then out[#out+1] = R; R = R + 1 end
    take_left = not take_left
  end
  return out
end

local function seq_inside_out_rand(n)
  local c = math.floor((n+1)/2)
  local L, R = c-1, c+1
  local out = {c}
  while #out < n do
    if L < 1 then out[#out+1] = R; R = R + 1
    elseif R > n then out[#out+1] = L; L = L - 1
    else
      if math.random() < 0.5 then out[#out+1] = L; L = L - 1
      else out[#out+1] = R; R = R + 1 end
    end
  end
  return out
end

local function seq_odds_then_evens_up(n)
  local out = {}
  for i=1,n,2 do out[#out+1] = i end
  for i=2,n,2 do out[#out+1] = i end
  return out
end

local function seq_evens_then_odds_up(n)
  local out = {}
  for i=2,n,2 do out[#out+1] = i end
  for i=1,n,2 do out[#out+1] = i end
  return out
end

local function seq_lowhalf_up_highhalf_down(n)
  local mid = math.floor(n/2)
  local out = {}
  for i=1, mid do out[#out+1] = i end
  for i=n, mid+1, -1 do out[#out+1] = i end
  return out
end

-- ===== Public type list (flat, ordered) =====
Strum.TYPES = {
  -- Classic
  "up", "down", "up/down", "down/up", "random",
  -- Contour
  "center-out", "outside-in", "bass-bounce", "treble-bounce",
  -- Variants / extras
  "random (no repeat first)",         -- 10
  "random (stable ends)",             -- 11
  "edge-kiss",                        -- 12
  "ping-pair",                        -- 13
  "arp-chunk 2-3",                    -- 14
  "guitar-rake",                      -- 15
  "harp-gliss split",                 -- 16
  "arp-chunk 2-3 (down)",             -- 17
  "guitar-rake (down)",               -- 18
  "harp-gliss interleaved",           -- 19
  "bass-random",                      -- 20
  "top-random",                       -- 21
  "outer random → mid",               -- 22
  "weave lo→hi",                      -- 23
  "weave hi→lo",                      -- 24
  "inside-out (alt)",                 -- 25
  "inside-out (random)",              -- 26
  "odds then evens",                  -- 27
  "evens then odds",                  -- 28
  "low-half up / high-half down",     -- 29
}

-- Map names -> indices (case-insensitive)
local NAME_TO_INDEX = (function()
  local m = {}
  for i, name in ipairs(Strum.TYPES) do m[string.lower(name)] = i end
  return m
end)()

-- For chorder.lua compatibility
function Strum.index_by_name(name)
  if type(name) ~= "string" then return 1 end
  return NAME_TO_INDEX[string.lower(name)] or 1
end

-- Order builders, in Strum.TYPES order. Each takes (n, state).
local SEQ = {
  seq_up, seq_down, seq_up_down, seq_down_up, seq_random,
  seq_center_out, seq_outside_in, seq_bass_bounce, seq_treble_bounce,
  seq_random_no_repeat_first, seq_random_stable_ends, seq_edge_kiss,
  seq_ping_pair, seq_arp_chunk_23, seq_guitar_rake, seq_harp_gliss_split,
  seq_arp_chunk_23_down, seq_guitar_rake_down, seq_harp_gliss_split_interleaved,
  seq_bass_random, seq_top_random, seq_outer_random_mid, seq_weave_lo_hi,
  seq_weave_hi_lo, seq_inside_out_alt, seq_inside_out_rand,
  seq_odds_then_evens_up, seq_evens_then_odds_up, seq_lowhalf_up_highhalf_down,
}

local function resolve(idx_or_name)
  local stype = idx_or_name
  if type(idx_or_name) == "string" then
    stype = Strum.index_by_name(idx_or_name)
  elseif type(idx_or_name) ~= "number" then
    stype = 1
  end
  return clamp(math.floor(stype), 1, #Strum.TYPES)
end

-- Factory: accepts number OR name. Returns the order and the updated state
-- (first and last note played, and a flag that flips on every strum).
function Strum.make(n, idx_or_name, state)
  n = clamp(n or 0, 0, 64)
  state = state or { alt_flip=false, last_first=nil, last_last=nil }
  if n <= 0 then return {}, state end
  local order = SEQ[resolve(idx_or_name)](n, state)
  state.last_first, state.last_last = order[1], order[#order]
  state.alt_flip = not state.alt_flip
  return order, state
end

-- Shapes that also change timing or velocity, not only order.
--   pause_after: position -> number of extra gaps (true = 1) after it
--   decel: gaps grow by up to this fraction towards the end of the strum
--   vel_step: velocity change per note
local RAKE = { decel = 0.6, vel_step = -6 }
local function chunk_pauses(m)
  local p, k, two = {}, 0, true
  while true do
    k = k + (two and 2 or 3); two = not two
    if k >= m then break end
    p[k] = true
  end
  return p
end
function Strum.feel(idx_or_name, m)
  local stype = resolve(idx_or_name)
  if stype == 15 or stype == 18 then return RAKE end
  if stype == 14 or stype == 17 then return { pause_after = chunk_pauses(m) } end
  if stype == 16 and m >= 2 then return { pause_after = { [math.floor(m/2)] = 2 } } end
  return nil
end

-- Apply a shape's feel to integer step offsets (1-indexed, offs[1] == 0).
-- Stacked chords (all offsets 0) stay stacked.
function Strum.shape_offsets(idx_or_name, offs)
  local m = #offs
  local f = Strum.feel(idx_or_name, m)
  if not f or m < 2 or (offs[m] or 0) == 0 then return offs end
  local out = {offs[1]}
  for k = 2, m do
    local gap = offs[k] - offs[k-1]
    if f.decel then
      gap = math.floor(gap * (1 + f.decel * (k - 2) / math.max(1, m - 2)) + 0.5)
    end
    -- A pause is one extra gap (at least one step).
    local p = f.pause_after and f.pause_after[k-1]
    if p then gap = gap + (p == true and 1 or p) * math.max(1, gap) end
    out[k] = out[k-1] + gap
  end
  return out
end

-- Velocity change for the k-th note of a strum with this shape.
function Strum.vel_delta(idx_or_name, k)
  local f = Strum.feel(idx_or_name, k)
  if f and f.vel_step then return (k - 1) * f.vel_step end
  return 0
end

return Strum
