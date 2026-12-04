-- Shared note ownership for all MIDI and mx.samples lanes.
-- An owner is a trigger ID (or the Arp's reserved string).
local V = {}
local owners, routes = {}, {}

local function release_record(owner, route, record)
  local notes = owners[owner]
  if not notes or notes[route] ~= record then return end
  notes[route] = nil
  if next(notes) == nil then owners[owner] = nil end
  local dest = routes[route]
  if not dest then return end
  dest.count = dest.count - 1
  if dest.count == 0 then
    routes[route] = nil
    local ok, err = pcall(dest.off)
    if not ok then print("CHORDER note-off: "..tostring(err)) end
  end
end

function V.on(lane, owner, route, attack, off, duration)
  if owner == nil then return end
  local previous = owners[owner] and owners[owner][route]
  -- The same owner striking the same route again replaces its earlier hit.
  if previous then release_record(owner, route, previous) end
  -- Always strike: a lane playing a pitch another lane already holds must
  -- still sound. Only the note-off waits until the last owner lets go.
  local ok, err = pcall(attack)
  if not ok then print("CHORDER note-on: "..tostring(err)); return end
  local dest = routes[route]
  if not dest then
    dest = {count=0, off=off}
    routes[route] = dest
  end
  dest.count = dest.count + 1
  local record = {lane=lane}
  owners[owner] = owners[owner] or {}
  owners[owner][route] = record
  if duration and duration > 0 then
    clock.run(function()
      clock.sleep(duration)
      release_record(owner, route, record)
    end)
  end
end

function V.release(owner)
  local notes = owners[owner]
  if not notes then return end
  for route,record in pairs(notes) do release_record(owner, route, record) end
end

function V.release_lane(lane)
  for owner,notes in pairs(owners) do
    for route,record in pairs(notes) do
      if record.lane == lane then release_record(owner, route, record) end
    end
  end
end

function V.clear()
  for owner in pairs(owners) do V.release(owner) end
end

return V
