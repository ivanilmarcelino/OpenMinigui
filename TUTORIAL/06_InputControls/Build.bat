@echo off
setlocal

rem ---------------------------------------------------------------------------
rem  HMGEE-Sample-Library – 06_InputControls
rem  Simple educational build script for Harbour MiniGUI Extended Edition
rem  + Borland C++ 5.8
rem ---------------------------------------------------------------------------

if not defined MG_ROOT set MG_ROOT=c:\minigui

if not defined MG_ROOT (
   echo.
   echo ERROR: MG_ROOT is not defined.
   echo Please run this script from an environment where Harbour MiniGUI
   echo Extended Edition has been properly installed and configured.
   echo.
   exit /b 1
)

echo.
echo Building InputControls...
echo.

call "%MG_ROOT%\batch\Compile.bat" InputControls

if errorlevel 1 (
   echo.
   echo Build FAILED.
   exit /b 1
)

echo.
echo Build succeeded.  Run InputControls.exe to start the example.
echo.
endlocal
