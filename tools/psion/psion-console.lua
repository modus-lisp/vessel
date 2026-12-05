-- psion-console.lua -- a serial console for modus on MAME's psion5mxp, whose UART is not
-- emulated: TAPS on UART1 (Windermere #x80000600).  Writes to the data register are the
-- console's output (-> $PSION_OUT); reads of the data / flag (#x18) registers are fed from
-- $PSION_FORMS, one line each time the REPL prints its "> " prompt.  After the last form's
-- answer and the next prompt, MAME exits.
-- After the forms (env, all optional):
--   PSION_TYPE    a file whose lines are TYPED on the 5mx's own keyboard (ioport fields, each key held
--                 PSION_KEY_HOLD s, default 0.15, then PSION_KEY_GAP s up, 0.10), one line a prompt,
--                 PSION_TYPE_PAUSE s (1.5) after each prompt; PSION_TYPER (default psion-typer-5mx.json here: char -> col, bit,
--                 layer 0 plain / 1 Shift / 2 Fn, JSON as gen'd from MAME's matrix)
--   PSION_FRAMES  a screenshot every so many emulated seconds (0.1 = a 10 fps video) until exit
--   PSION_LINGER  emulated seconds to stay up after that (screenshots every 5 unless PSION_FRAMES)
if psion_console_loaded then return end
psion_console_loaded = true
local out = io.open(os.getenv("PSION_OUT") or "/dev/stdout", "w")
local lines = {}
local ff = os.getenv("PSION_FORMS")
if ff then for l in io.lines(ff) do if #l > 0 then lines[#lines + 1] = l end end end
local inq, idx, tail, fed = {}, 1, "", 0
psion_line = ""
stamps = os.getenv("PSION_STAMPS") and io.open(os.getenv("PSION_STAMPS"), "w")
local space = manager.machine.devices[":maincpu"].spaces["program"]
local prompt_seen = false

-- the keyboard typer
local typer = {}
local typer_file = os.getenv("PSION_TYPER") or ((os.getenv("PSION_TOOLS") or ".") .. "/psion-typer-5mx.json")
if os.getenv("PSION_TYPE") then
  local js = io.open(typer_file):read("a")
  for k, c, b, l in js:gmatch('"(%d+)": %[(%d+), (%d+), (%d+)%]') do
    typer[tonumber(k)] = {tonumber(c), tonumber(b), tonumber(l)}
  end
end
local function field(col, bit)
  return manager.machine.ioport.ports[":COL" .. col]:field(1 << bit)
end
local function key(col, bit, down)
  local f = field(col, bit)
  if down then f:set_value(1) else f:clear_value() end
end
local typed = {}
if os.getenv("PSION_TYPE") then for l in io.lines(os.getenv("PSION_TYPE")) do typed[#typed + 1] = l end end

local function after_forms()
  out:write("\n[psion-console: forms done]\n"); out:flush()
  local now = function() return manager.machine.time:as_double() end
  local frames = tonumber(os.getenv("PSION_FRAMES") or "0")
  local linger = tonumber(os.getenv("PSION_LINGER") or "0")
  local hold = tonumber(os.getenv("PSION_KEY_HOLD") or "0.15")
  local gap = tonumber(os.getenv("PSION_KEY_GAP") or "0.10")
  local pause = tonumber(os.getenv("PSION_TYPE_PAUSE") or "1.5")
  local next_shot, t_end = now(), nil
  local li, events, ei, wait_until = 0, {}, 1, now() + pause
  local waiting_prompt = false
  local function plan_line(l)
    events, ei = {}, 1
    prompt_seen = false
    local t = now()
    local function press(c, b, layer)
      local mod = (layer == 1 and {7, 6}) or (layer == 2 and {5, 6}) or nil
      if mod then events[#events + 1] = {t, mod[1], mod[2], true}; t = t + 0.03 end
      events[#events + 1] = {t, c, b, true}
      events[#events + 1] = {t + hold, c, b, false}
      if mod then events[#events + 1] = {t + hold + 0.02, mod[1], mod[2], false} end
      t = t + hold + gap + (mod and 0.03 or 0)
    end
    for i = 1, #l do
      local k = typer[l:byte(i)]
      if k then press(k[1], k[2], k[3]) else out:write("\n[psion-console: no key for " .. l:sub(i, i) .. "]\n") end
    end
    press(3, 0, 0)                          -- Enter
  end
  psion_after = emu.register_periodic(function()
    local t = now()
    if frames > 0 and t >= next_shot then manager.machine.video:snapshot(); next_shot = next_shot + frames
    elseif frames <= 0 and linger > 0 and t >= next_shot then manager.machine.video:snapshot(); next_shot = t + 5 end
    if t_end then
      if t >= t_end then manager.machine:exit() end
      return
    end
    if ei <= #events then
      while ei <= #events and t >= events[ei][1] do
        local e = events[ei]; key(e[2], e[3], e[4]); ei = ei + 1
      end
      if ei > #events then waiting_prompt = true end
    elseif waiting_prompt then
      if prompt_seen then waiting_prompt = false; wait_until = t + pause end
    elseif t >= wait_until then
      li = li + 1
      if li > #typed then t_end = t + linger
      else plan_line(typed[li]) end
    end
  end)
end

local forms_done = false
local function feed()
  if forms_done then prompt_seen = true return end
  if idx > #lines then forms_done = true; after_forms() return end
  local l = lines[idx]; idx = idx + 1
  for i = 1, #l do inq[#inq + 1] = l:byte(i) end
  inq[#inq + 1] = 10
end
psion_tx = space:install_write_tap(0x80000600, 0x80000603, "psion-tx", function(offset, data, mask)
  local c = data & 0xff
  out:write(string.char(c)); out:flush()
  if c == 10 and psion_line:sub(1, 6) == "clock:" then
    manager.machine.video:snapshot()
    if os.getenv("PSION_LCDDUMP") then
      local d = io.open(os.getenv("PSION_LCDDUMP"), "a")
      local t = {}
      for a = 0, 47 do t[#t + 1] = string.format("%02x", space:read_u8(0xC1F00000 + a)) end
      d:write(psion_line .. "\n fb@C1F00000: " .. table.concat(t, " ") .. "\n")
      local r = {}
      for _, o in ipairs({0x200, 0x210, 0x220, 0x224}) do r[#r + 1] = string.format("%03x=%08x", o, space:read_u32(0x80000000 + o)) end
      d:write(" lcd: " .. table.concat(r, " ") .. "\n")
      local m = {}
      for _, a in ipairs({0xC1F00020, 0xC1F04000, 0xC1F09000}) do m[#m + 1] = string.format("%08x:%08x", a, space:read_u32(a)) end
      d:write(" px: " .. table.concat(m, " ") .. "\n"); d:close()
    end
  end
  if c == 10 and stamps then
    stamps:write(string.format("%.1f %s\n", manager.machine.time:as_double(), psion_line)); stamps:flush(); psion_line = ""
  elseif c ~= 10 then psion_line = psion_line .. string.char(c) end
  tail = (tail .. string.char(c)):sub(-2)
  if tail == "> " and #inq == 0 then feed() end
  return data
end)
psion_rx = space:install_read_tap(0x80000600, 0x80000603, "psion-rx", function(offset, data, mask)
  local c = 0
  if #inq > 0 then c = table.remove(inq, 1) end
  return (data & ~0xff) | c
end)
psion_fr = space:install_read_tap(0x80000618, 0x8000061b, "psion-fr", function(offset, data, mask)
  local fr = (#inq > 0) and 0 or 0x10          -- PL011 RXFE, as the translator's getc tests it
  return (data & ~0xff) | fr
end)

if os.getenv("PSION_TAPLCD") then
  local tl = io.open(os.getenv("PSION_TAPLCD"), "w")
  psion_lcdtap = space:install_write_tap(0x80000200, 0x8000022f, "psion-lcd", function(offset, data, mask)
    tl:write(string.format("W %08x data=%08x mask=%08x\n", offset, data, mask)); tl:flush()
    return data
  end)
end
