@echo off
setlocal
REM ===========================================================================
REM  Tidy the latest manual run into a structured run folder -- the SAME layout
REM  the R package's sv_run() produces:
REM
REM    runs\<scenario>_seed<seed>\
REM      native\        the model's own outputs (.out, .img/.hdr)
REM      tidy\          tidy long CSVs (scenario/seed tagged)
REM      config\        snapshot of parm\ + statesv\ + svpaths.dat
REM      MANIFEST.dcf   provenance (scenario, seed, horizon, commit, ...)
REM      geotiff\       per-variable GeoTIFFs (only if you choose maps below)
REM
REM  Run this AFTER 1_RUN_MODEL.bat. It reads the outputs in out\ and the deck in
REM  parm\. Needs R (Rscript on PATH) with the SAVANNA package installed:
REM    install.packages("SAVANNA_R_pkg_<version>.tar.gz", repos = NULL, type = "source")
REM ===========================================================================

where Rscript >nul 2>nul
if errorlevel 1 (
  echo Rscript was not found on your PATH.
  echo   Install R from https://cran.r-project.org/ and add its bin folder to PATH,
  echo   e.g. C:\Program Files\R\R-4.x.x\bin  -- then reopen this window.
  pause & exit /b 1
)

set "SCENARIO="
set /p SCENARIO=Scenario name for this run [manual]:
if "%SCENARIO%"=="" set "SCENARIO=manual"

set "GT="
set /p GT=Also build GeoTIFF maps? (slower; y/N):
set "GEO=FALSE"
if /i "%GT%"=="y" set "GEO=TRUE"

echo.
echo Tidying run (scenario: %SCENARIO%, geotiffs: %GEO%)...
echo This can take a few minutes for long/high-resolution runs. Please wait.
echo.

REM cd to this folder so the package's relative defaults (out\ parm\ statesv\
REM runs\) resolve here -- avoids any path-quoting issues.
cd /d "%~dp0"
Rscript -e "library(SAVANNA); sv_postprocess_run(scenario='%SCENARIO%', geotiffs=%GEO%)"
if errorlevel 1 (
  echo.
  echo The run was NOT tidied. The message above says why -- most often the model
  echo stopped before the end of the run, or run.log is missing. Nothing was written
  echo to runs\. Fix the cause and run 1_RUN_MODEL.bat again. See 0_QUICKSTART.md.
  pause & exit /b 1
)

echo.
echo Done. Your tidied run is under:  %~dp0runs
echo   (newest <scenario>_seed<seed> folder: tidy\, native\, config\, MANIFEST.dcf)
pause
