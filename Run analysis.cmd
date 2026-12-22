@echo off
setlocal
cd /d "%~dp0"
set "NFL_RSCRIPT=Rscript.exe"
where Rscript.exe >nul 2>&1
if errorlevel 1 set "NFL_RSCRIPT=C:\Program Files (x86)\R\R-4.6.0\bin\Rscript.exe"
set "NFL_DATA=data"
if not "%~1"=="" set "NFL_DATA=%~1"
set "LC_ALL=C"
"%NFL_RSCRIPT%" --vanilla run_analysis.R "%NFL_DATA%"
set "NFL_EXIT=%ERRORLEVEL%"
if not "%NFL_EXIT%"=="0" echo Analysis failed. See the message above and README.md.
if "%NFL_EXIT%"=="0" echo Open the results folder for tables and figures.
pause
exit /b %NFL_EXIT%


