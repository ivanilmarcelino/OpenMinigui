@echo off
setlocal

rem ---------------------------------------------------------------------------
rem  HMGEE-Sample-Library – 03_BasicControls
rem  Removes build artifacts produced by Build.bat
rem ---------------------------------------------------------------------------

echo Cleaning BasicControls artifacts...

if exist BasicControls.exe  del /q BasicControls.exe
if exist BasicControls.obj  del /q BasicControls.obj
if exist BasicControls.map  del /q BasicControls.map
if exist BasicControls.tds  del /q BasicControls.tds
if exist BasicControls.ppo  del /q BasicControls.ppo
if exist BasicControls.c    del /q BasicControls.c

echo Clean finished.
endlocal
