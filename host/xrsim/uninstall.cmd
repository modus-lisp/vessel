@echo off
rem uninstall.cmd -- put back the OpenXR runtime install.cmd replaced (none: the value removed), and its API layers.
setlocal
set KEY=HKLM\SOFTWARE\Khronos\OpenXR\1
set PREV=
if exist "%~dp0xrsim-previous.txt" set /p PREV=<"%~dp0xrsim-previous.txt"
if defined PREV (reg add %KEY% /v ActiveRuntime /t REG_SZ /d "%PREV%" /f >nul) else (reg delete %KEY% /v ActiveRuntime /f >nul 2>nul)
for %%j in ("%~dp0api_layers\*.json") do reg delete %KEY%\ApiLayers\Explicit /v "%%~fj" /f >nul 2>nul
del "%~dp0xrsim-previous.txt" 2>nul
echo xrsim: uninstalled
