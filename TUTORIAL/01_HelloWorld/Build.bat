@echo off
setlocal

rem ---------------------------------------------------------------------------
rem  HMGEE-Sample-Library – 01_HelloWorld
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
echo Building HelloWorld...
echo.

call "%MG_ROOT%\batch\Compile.bat" HelloWorld

if errorlevel 1 (
   echo.
   echo Build FAILED.
   exit /b 1
)

echo.
echo Build succeeded.  Run HelloWorld.exe to start the example.
echo.
endlocal
