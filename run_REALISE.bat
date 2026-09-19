@echo off
setlocal
cd /d "%~dp0"
set "REALISE_RSCRIPT="
if exist "%ProgramFiles%\R\R-4.6.1\bin\Rscript.exe" set "REALISE_RSCRIPT=%ProgramFiles%\R\R-4.6.1\bin\Rscript.exe"
if not defined REALISE_RSCRIPT if exist "%LOCALAPPDATA%\Programs\R\R-4.6.1\bin\Rscript.exe" set "REALISE_RSCRIPT=%LOCALAPPDATA%\Programs\R\R-4.6.1\bin\Rscript.exe"
if not defined REALISE_RSCRIPT for %%I in (Rscript.exe) do set "REALISE_RSCRIPT=%%~$PATH:I"
if not defined REALISE_RSCRIPT (
  echo R 4.6.1 was not found. Install it, or open RStudio using R 4.6.1.
  echo https://cran.r-project.org/bin/windows/base/old/4.6.1/
  echo Then set the working directory to this folder and source run_app.R.
  pause
  exit /b 1
)
"%REALISE_RSCRIPT%" --vanilla run_app.R
if errorlevel 1 (
  echo.
  echo Setup is required before the next interview. Run setup_REALISE.bat.
  pause
)
