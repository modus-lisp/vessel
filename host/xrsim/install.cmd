@echo off
rem install.cmd -- make xrsim this machine's OpenXR runtime, as a headset's software installs its own (SteamVR, Meta
rem Quest Link): HKLM\SOFTWARE\Khronos\OpenXR\1\ActiveRuntime names xrsim.json beside this file.  An elevated
rem process (the loader ignores XR_RUNTIME_JSON there) and every other app then find it.  The runtime it replaces is
rem kept in xrsim-previous.txt for uninstall.cmd.  `install.cmd layers' also registers the Khronos API layers in
rem .\api_layers (the core validation layer: XR_ENABLE_API_LAYERS=XR_APILAYER_LUNARG_core_validation turns it on).
setlocal
set KEY=HKLM\SOFTWARE\Khronos\OpenXR\1
if not exist "%~dp0xrsim-previous.txt" (
  for /f "tokens=2,*" %%a in ('reg query %KEY% /v ActiveRuntime 2^>nul ^| findstr ActiveRuntime') do echo %%b> "%~dp0xrsim-previous.txt"
  if not exist "%~dp0xrsim-previous.txt" type nul > "%~dp0xrsim-previous.txt"
)
reg add %KEY% /v ActiveRuntime /t REG_SZ /d "%~dp0xrsim.json" /f >nul || exit /b 1
if /i "%1"=="layers" for %%j in ("%~dp0api_layers\*.json") do reg add %KEY%\ApiLayers\Explicit /v "%%~fj" /t REG_DWORD /d 0 /f >nul
echo xrsim: the active OpenXR runtime is %~dp0xrsim.json
