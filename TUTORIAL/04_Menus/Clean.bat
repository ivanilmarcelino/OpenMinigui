@echo off
setlocal

rem ---------------------------------------------------------------------------
rem  HMGEE-Sample-Library – 04_Menus
rem  Removes build artifacts produced by Build.bat
rem ---------------------------------------------------------------------------

echo Cleaning Menus artifacts...

if exist Menus.exe  del /q Menus.exe
if exist Menus.obj  del /q Menus.obj
if exist Menus.map  del /q Menus.map
if exist Menus.tds  del /q Menus.tds
if exist Menus.ppo  del /q Menus.ppo
if exist Menus.c    del /q Menus.c

echo Clean finished.
endlocal
