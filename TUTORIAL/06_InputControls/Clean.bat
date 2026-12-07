@echo off
setlocal

rem ---------------------------------------------------------------------------
rem  HMGEE-Sample-Library – 06_InputControls
rem  Removes build artifacts produced by Build.bat
rem ---------------------------------------------------------------------------

echo Cleaning InputControls artifacts...

if exist InputControls.exe  del /q InputControls.exe
if exist InputControls.obj  del /q InputControls.obj
if exist InputControls.map  del /q InputControls.map
if exist InputControls.tds  del /q InputControls.tds
if exist InputControls.ppo  del /q InputControls.ppo
if exist InputControls.c    del /q InputControls.c

echo Clean finished.
endlocal
