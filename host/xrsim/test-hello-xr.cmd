@echo off
rem test-hello-xr.cmd -- check xrsim against Khronos's hello_xr, under the core validation layer.
rem Run in a directory holding the Khronos loader zip's x64\bin (hello_xr.exe, openxr_loader.dll, api_layers\)
rem with xrsim.dll and xrsim.json.  The runtime is chosen for this process only (XR_RUNTIME_JSON) -- except in an
rem elevated process, where the loader reads only the registry: `install.cmd layers' first, there.
rem Writes hello-sim.log (xrsim's), hello-validation.txt (the layer's), hello-NNN.ppm (frames 10, 60 and 140).
setlocal
set XR_RUNTIME_JSON=%~dp0xrsim.json
set XR_API_LAYER_PATH=%~dp0api_layers
set XR_ENABLE_API_LAYERS=XR_APILAYER_LUNARG_core_validation
set XR_CORE_VALIDATION_EXPORT_TYPE=text
set XR_CORE_VALIDATION_FILE_NAME=%~dp0hello-validation.txt
(
  echo 0 /user/head 0 1.6 0 0
  echo 30 /user/head 0 1.6 0 25
  echo 150 exit
) > "%~dp0hello.script"
set XRSIM_SCRIPT=%~dp0hello.script
set XRSIM_LOG=%~dp0hello-sim.log
set XRSIM_DUMP=%~dp0hello
set XRSIM_DUMP_FRAMES=10,60,140
rem hello_xr quits on a key (stdin): stdin a pipe kept open and empty, until xrsim's `exit' ends the session
powershell -noprofile -c "Start-Sleep 240" | hello_xr.exe -g D3D11 -v > "%~dp0hello-out.txt" 2>&1
echo hello_xr exit %errorlevel%
