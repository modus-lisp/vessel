-- trace one emulated second (from T0 to T0+1) of maincpu into $PSION_TRACE, then exit
local T0 = tonumber(os.getenv("PSION_T0") or "20")
local state = 0
emu.register_periodic(function()
  local t = manager.machine.time:as_double()
  if state == 0 and t >= T0 then
    manager.machine.debugger:command("trace " .. os.getenv("PSION_TRACE") .. ",maincpu,noloop")
    state = 1
  elseif state == 1 and t >= T0 + tonumber(os.getenv("PSION_DT") or "1") then
    manager.machine.debugger:command("trace off,maincpu")
    state = 2
    manager.machine:exit()
  end
end)
