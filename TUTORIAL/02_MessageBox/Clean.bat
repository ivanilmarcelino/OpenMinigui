@echo off
setlocal

rem ---------------------------------------------------------------------------
rem  HMGEE-Sample-Library – 02_MessageBox
rem  Removes build artifacts produced by Build.bat
rem ---------------------------------------------------------------------------

echo Cleaning MessageBox artifacts...

if exist MessageBox.exe  del /q MessageBox.exe
if exist MessageBox.obj  del /q MessageBox.obj
if exist MessageBox.map  del /q MessageBox.map
if exist MessageBox.tds  del /q MessageBox.tds
if exist MessageBox.ppo  del /q MessageBox.ppo
if exist MessageBox.c    del /q MessageBox.c

echo Clean finished.
endlocal
