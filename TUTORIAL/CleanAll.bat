@echo off
setlocal EnableDelayedExpansion

set TOTAL=0
set OK=0
set FAIL=0

echo.
echo =====================================================
echo   HMG Extended Tutorial Samples - Clean All
echo =====================================================
echo.

call :Clean "01_HelloWorld"
call :Clean "02_MessageBox"
call :Clean "03_BasicControls"
call :Clean "04_Menus"
call :Clean "05_ToolbarsStatusBar"
call :Clean "06_InputControls"
call :Clean "07_Grid"
call :Clean "08_DBF"
call :Clean "09_CompleteDBFApplication"

echo.
echo =====================================================
echo                CLEAN SUMMARY
echo =====================================================
echo Total : %TOTAL%
echo Passed: %OK%
echo Failed: %FAIL%
echo.

if %FAIL% gtr 0 (
   exit /b 1
)
exit /b 0

:Clean
set /a TOTAL+=1
set DIR=%~1
echo.
echo --- Cleaning %DIR% ---
pushd "%DIR%"
call Clean.bat
if errorlevel 1 (
   echo *** FAILED: %DIR%
   set /a FAIL+=1
) else (
   echo *** OK: %DIR%
   set /a OK+=1
)
popd
goto :eof
