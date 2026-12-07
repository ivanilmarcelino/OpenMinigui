@echo off
setlocal

rem ---------------------------------------------------------------------------
rem  HMGEE-Sample-Library – 01_HelloWorld
rem  Removes build artifacts produced by Build.bat
rem ---------------------------------------------------------------------------

echo Cleaning HelloWorld artifacts...

if exist HelloWorld.exe  del /q HelloWorld.exe
if exist HelloWorld.obj  del /q HelloWorld.obj
if exist HelloWorld.map  del /q HelloWorld.map
if exist HelloWorld.tds  del /q HelloWorld.tds
if exist HelloWorld.ppo  del /q HelloWorld.ppo
if exist HelloWorld.c    del /q HelloWorld.c

echo Clean finished.
endlocal
