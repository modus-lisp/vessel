-- psion-pcwatch.lua: the console taps, plus the CPU's PC and CPSR every half emulated second
dofile(os.getenv("PSION_TOOLS") .. "/psion-console.lua")
local cpu = manager.machine.devices[":maincpu"]
local log = io.open(os.getenv("PSION_PCLOG"), "w")
local n = 0
emu.register_periodic(function()
  n = n + 1
  if n % tonumber(os.getenv("PSION_EVERY") or "30") == 0 then
    local st = cpu.state
    log:write(string.format("t=%.2f PC=%08x CPSR=%08x R0=%08x R1=%08x R2=%08x LR=%08x SP=%08x\n",
      manager.machine.time:as_double(), st["R15"].value, st["CPSR"].value, st["R0"].value,
      st["R1"].value, st["R2"].value, st["R14"].value, st["R13"].value))
    log:flush()
  end
end)
