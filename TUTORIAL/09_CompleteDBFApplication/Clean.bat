@echo off
for %%f in (CompleteDBFApplication.exe CompleteDBFApplication.obj CompleteDBFApplication.map CompleteDBFApplication.tds CompleteDBFApplication.ppo CompleteDBFApplication.c) do if exist %%f del /q %%f
echo Clean finished.
