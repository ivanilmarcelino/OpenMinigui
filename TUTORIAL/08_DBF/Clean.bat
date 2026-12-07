@echo off
setlocal
echo Cleaning DBF artifacts...
if exist DBF.exe del /q DBF.exe
if exist DBF.obj del /q DBF.obj
if exist DBF.map del /q DBF.map
if exist DBF.tds del /q DBF.tds
if exist DBF.ppo del /q DBF.ppo
if exist DBF.c   del /q DBF.c
echo Clean finished.
endlocal
