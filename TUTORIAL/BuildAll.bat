@echo off
setlocal EnableDelayedExpansion

set TOTAL=0
set OK=0
set FAIL=0

echo.
echo =====================================================
echo   HMG Extended Tutorial Samples - Build All
echo =====================================================
echo.

call :Build "01_HelloWorld"
call :Build "02_MessageBox"
call :Build "03_BasicControls"
call :Build "04_Menus"
call :Build "05_ToolbarsStatusBar"
call :Build "06_InputControls"
call :Build "07_Grid"
call :Build "08_DBF"
call :Build "09_CompleteDBFApplication"

echo.
echo =====================================================
echo                BUILD SUMMARY
echo =====================================================
echo Total : %TOTAL%
echo Passed: %OK%
echo Failed: %FAIL%
echo.

if %FAIL% gtr 0 (
   exit /b 1
)
exit /b 0

:Build
set /a TOTAL+=1
set DIR=%~1
echo.
echo --- Building %DIR% ---
pushd "%DIR%"
call Build.bat
if errorlevel 1 (
   echo *** FAILED: %DIR%
   set /a FAIL+=1
) else (
   echo *** OK: %DIR%
   set /a OK+=1
)
popd
goto :eof
