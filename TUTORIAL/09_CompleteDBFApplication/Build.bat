@echo off
setlocal
if not defined MG_ROOT set MG_ROOT=c:\minigui
if not defined MG_ROOT ( echo ERROR: MG_ROOT is not defined. & exit /b 1 )
call "%MG_ROOT%\batch\Compile.bat" CompleteDBFApplication
if errorlevel 1 ( echo Build FAILED. & exit /b 1 )
echo Build succeeded. Run CompleteDBFApplication.exe
endlocal
