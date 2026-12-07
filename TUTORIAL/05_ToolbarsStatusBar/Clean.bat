@echo off
setlocal

rem ---------------------------------------------------------------------------
rem  HMGEE-Sample-Library – 05_ToolbarsStatusBar
rem  Removes build artifacts produced by Build.bat
rem ---------------------------------------------------------------------------

echo Cleaning ToolbarsStatusBar artifacts...

if exist ToolbarsStatusBar.exe  del /q ToolbarsStatusBar.exe
if exist ToolbarsStatusBar.obj  del /q ToolbarsStatusBar.obj
if exist ToolbarsStatusBar.map  del /q ToolbarsStatusBar.map
if exist ToolbarsStatusBar.tds  del /q ToolbarsStatusBar.tds
if exist ToolbarsStatusBar.ppo  del /q ToolbarsStatusBar.ppo
if exist ToolbarsStatusBar.c    del /q ToolbarsStatusBar.c

echo Clean finished.
endlocal
