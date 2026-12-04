-- psion-console.lua -- a serial console for modus on MAME's psion5mxp, whose UART is not
-- emulated: TAPS on UART1 (Windermere #x80000600).  Writes to the data register are the
-- console's output (-> $PSION_OUT); reads of the data / flag (#x18) registers are fed from
-- $PSION_FORMS, one line each time the REPL prints its "> " prompt.  After the last form's
-- answer and the next prompt, MAME exits.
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
local function feed()
  if idx > #lines then
    out:write("\n[psion-console: forms done]\n"); out:flush()
    local linger = tonumber(os.getenv("PSION_LINGER") or "0")
    if linger <= 0 then manager.machine:exit() return end
    -- stay up LINGER emulated seconds (the REPL idles: a desk keeps drawing), a screenshot every 5
    local t_end = manager.machine.time:as_double() + linger
    local next_shot = manager.machine.time:as_double()
    psion_linger = emu.register_periodic(function()
      local t = manager.machine.time:as_double()
      if t >= next_shot then manager.machine.video:snapshot(); next_shot = t + 5 end
      if t >= t_end then manager.machine:exit() end
    end)
    idx = idx + 1
    return
  end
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
