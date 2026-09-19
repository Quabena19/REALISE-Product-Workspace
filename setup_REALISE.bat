@echo off
setlocal
cd /d "%~dp0"
set "REALISE_RSCRIPT="
if exist "%ProgramFiles%\R\R-4.6.1\bin\Rscript.exe" set "REALISE_RSCRIPT=%ProgramFiles%\R\R-4.6.1\bin\Rscript.exe"
if not defined REALISE_RSCRIPT if exist "%LOCALAPPDATA%\Programs\R\R-4.6.1\bin\Rscript.exe" set "REALISE_RSCRIPT=%LOCALAPPDATA%\Programs\R\R-4.6.1\bin\Rscript.exe"
if not defined REALISE_RSCRIPT for %%I in (Rscript.exe) do set "REALISE_RSCRIPT=%%~$PATH:I"
if not defined REALISE_RSCRIPT (
  echo Install R 4.6.1: https://cran.r-project.org/bin/windows/base/old/4.6.1/
  pause
  exit /b 1
)
echo This installs the exact study package versions into this project's library.
choice /C YN /M "Continue before your interview"
if errorlevel 2 exit /b 0
"%REALISE_RSCRIPT%" --vanilla install_packages.R --yes
if errorlevel 1 (
  pause
  exit /b 1
)
"%REALISE_RSCRIPT%" --vanilla validate_project.R
pause
