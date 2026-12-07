@echo off
setlocal
if not defined MG_ROOT set MG_ROOT=c:\minigui
if not defined MG_ROOT (
   echo ERROR: MG_ROOT is not defined.
   exit /b 1
)
echo Building DBF...
call "%MG_ROOT%\batch\Compile.bat" DBF
if errorlevel 1 ( echo Build FAILED. & exit /b 1 )
echo Build succeeded.  Run DBF.exe
endlocal
