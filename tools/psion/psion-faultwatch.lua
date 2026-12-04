-- report the first time the PC leaves the image (below VA #x10000) after boot is under way,
-- with the banked abort / undefined / supervisor registers, then exit
local cpu = manager.machine.devices[":maincpu"]
local log = io.open(os.getenv("PSION_FAULTLOG"), "w")
local prev = nil
emu.register_periodic(function()
  local st = cpu.state
  local t = manager.machine.time:as_double()
  local pc = st["R15"].value
  if t > 5 and pc < 0x10000 then
    log:write(string.format("t=%.4f PC=%08x CPSR=%08x\n", t, pc, st["CPSR"].value))
    for _, r in ipairs({"AR14","AR16","UR14","UR16","SR13","SR14","SR16","IR14","R0","R1","R2","R3","R12","R14"}) do
      log:write(string.format("  %s=%08x\n", r, st[r].value))
    end
    if prev then log:write("  previous sample: " .. prev .. "\n") end
    log:flush(); manager.machine:exit()
  end
  prev = string.format("t=%.4f PC=%08x CPSR=%08x", t, pc, st["CPSR"].value)
end)
