@echo off
setlocal

rem ---------------------------------------------------------------------------
rem  HMGEE-Sample-Library – 09_Grid
rem  Removes build artifacts produced by Build.bat
rem ---------------------------------------------------------------------------

echo Cleaning Grid artifacts...

if exist Grid.exe  del /q Grid.exe
if exist Grid.obj  del /q Grid.obj
if exist Grid.map  del /q Grid.map
if exist Grid.tds  del /q Grid.tds
if exist Grid.ppo  del /q Grid.ppo
if exist Grid.c    del /q Grid.c

echo Clean finished.
endlocal
