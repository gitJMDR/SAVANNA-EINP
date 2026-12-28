@echo off
setlocal
REM ===========================================================================
REM  Run the SAVANNA v6 (Elk Island) model from this bundle.
REM  Double-click this file and answer 100 or 500, or run it from a Command Prompt:
REM    1_RUN_MODEL.bat 500
REM
REM  It (0) sets the cell size: all the files of 100 m or of 500 m cells, together,
REM  every time, so that a run can never read files of both; (1) points the deck at
REM  THIS folder's current location (so the bundle is relocatable -- safe to run
REM  after moving/renaming/copying it); then (2) launches sav6.exe from the parm
REM  folder (where it reads svpaths.dat).
REM  Outputs land in out\ and the model's console output in run.log ; tidy them
REM  with 2_POSTPROCESS.bat.
REM ===========================================================================

REM --- bundle root (this file's folder, no trailing backslash) ---------------
set "ROOT=%~dp0"
if "%ROOT:~-1%"=="\" set "ROOT=%ROOT:~0,-1%"

REM --- (0) the cell size ------------------------------------------------------
REM Four files of the deck and the start state exist once for 100 m and once for
REM 500 m; the model reads the plain names. An edit belongs in the file with the
REM number (mapprm100.prm): one made in the plain file would be lost here, so the
REM launcher asks when a plain file equals neither of the two, and keeps it as .old1,
REM .old2 and so on.
set "RES=%~1"
if not defined RES set /p "RES=Cell size in metres: 100 (for results) or 500 (quick test) [100]: "
if not defined RES set "RES=100"
if not "%RES%"=="100" if not "%RES%"=="500" (
  echo The cell size must be 100 or 500, not "%RES%". Nothing was started.
  pause & exit /b 1
)
set "FILES="mapprm.prm mapprm100.prm mapprm500.prm" "spacedat.prm spacedat100.prm spacedat500.prm" "rangemaps.prm rangemaps_roads_100.prm rangemaps_roads_500.prm" "predranges.prm predranges100.prm predranges500.prm""

set "GONE="
for %%F in (%FILES%) do for /f "tokens=1-3" %%A in (%%F) do for %%N in (%%B %%C) do if not exist "%ROOT%\parm\%%N" (set "GONE=1" & echo   parm\%%N is missing)
if defined GONE (
  echo The files named above belong to this folder. Nothing was started.
  pause & exit /b 1
)

REM the start state: its .hdr begins with the number of cells, which tells the size.
REM One of the size asked for is left alone, whoever made it. One of the other size is
REM replaced only when it is the one that came with this folder.
set "STATE=%ROOT%\statesv\statesvout"
set "NOW=" & set "N100=" & set "N500=" & set "KEEP="
if exist "%STATE%.hdr" for /f "usebackq tokens=1" %%N in ("%STATE%.hdr") do if not defined NOW set "NOW=%%N"
if exist "%STATE%100.hdr" for /f "usebackq tokens=1" %%N in ("%STATE%100.hdr") do if not defined N100 set "N100=%%N"
if exist "%STATE%500.hdr" for /f "usebackq tokens=1" %%N in ("%STATE%500.hdr") do if not defined N500 set "N500=%%N"
if defined NOW if "%RES%"=="100" if "%NOW%"=="%N100%" set "KEEP=1"
if defined NOW if "%RES%"=="500" if "%NOW%"=="%N500%" set "KEEP=1"
if not exist "%STATE%.bin" set "KEEP="
set "OWN="
if not defined KEEP if exist "%STATE%.bin" (
  fc /b "%STATE%.hdr" "%STATE%100.hdr" <nul >nul 2>nul || fc /b "%STATE%.hdr" "%STATE%500.hdr" <nul >nul 2>nul || set "OWN=1"
)
if not defined KEEP for %%E in (bin hdr) do if not exist "%STATE%%RES%.%%E" (set "GONE=1" & echo   statesv\statesvout%RES%.%%E is missing)
if defined GONE (
  echo The files named above belong to this folder. Nothing was started.
  pause & exit /b 1
)
if defined OWN (
  echo.
  echo statesv\statesvout.bin is not a start state of %RES% m cells, and not one that came
  echo with this folder. If you need it, give it and its .hdr another name; if not, delete
  echo both. Then start again. Nothing was started.
  pause & exit /b 1
)

REM (fc reads the keyboard if it may, and would swallow the answer: hence <nul)
set "DIFF="
for %%F in (%FILES%) do for /f "tokens=1-3" %%A in (%%F) do if exist "%ROOT%\parm\%%A" (
  fc /b "%ROOT%\parm\%%A" "%ROOT%\parm\%%B" <nul >nul 2>nul || fc /b "%ROOT%\parm\%%A" "%ROOT%\parm\%%C" <nul >nul 2>nul || (set "DIFF=1" & echo   parm\%%A equals neither %%B nor %%C)
)
set "YES="
if defined DIFF (
  echo.
  echo One of the files named in each line above was edited. The first will be replaced.
  echo   y  the edit is in a file with a number: go on. The first file is kept as .old1, .old2 ...
  echo   n  the edit is in the first file: put it into the file with the number, then
  echo      start again
  set /p "YES=Go on? y or n [n]: "
)
if defined DIFF if /i not "%YES%"=="y" (
  echo Nothing was started.
  pause & exit /b 1
)
set "BAD="
if defined DIFF for %%F in (%FILES%) do for /f "tokens=1-3" %%A in (%%F) do if exist "%ROOT%\parm\%%A" (
  fc /b "%ROOT%\parm\%%A" "%ROOT%\parm\%%B" <nul >nul 2>nul || fc /b "%ROOT%\parm\%%A" "%ROOT%\parm\%%C" <nul >nul 2>nul || (
    set "SAVED="
    for /L %%N in (1,1,99) do if not defined SAVED if not exist "%ROOT%\parm\%%A.old%%N" copy "%ROOT%\parm\%%A" "%ROOT%\parm\%%A.old%%N" >nul && set "SAVED=1"
    if not defined SAVED set "BAD=1"
  )
)
if not defined BAD (
  copy /Y "%ROOT%\parm\mapprm%RES%.prm"           "%ROOT%\parm\mapprm.prm"     >nul || set "BAD=1"
  copy /Y "%ROOT%\parm\spacedat%RES%.prm"         "%ROOT%\parm\spacedat.prm"   >nul || set "BAD=1"
  copy /Y "%ROOT%\parm\rangemaps_roads_%RES%.prm" "%ROOT%\parm\rangemaps.prm"  >nul || set "BAD=1"
  copy /Y "%ROOT%\parm\predranges%RES%.prm"       "%ROOT%\parm\predranges.prm" >nul || set "BAD=1"
)
REM the long copy goes to a name of its own, so that one cut short leaves the old pair;
REM the old .hdr goes first, so that a stop in between never leaves a pair of two sizes
set "PUT="
if not defined BAD if not defined KEEP set "PUT=1"
if defined PUT copy /Y "%STATE%%RES%.bin" "%STATE%.new" >nul || set "BAD=1"
if defined PUT if not defined BAD if exist "%STATE%.hdr" del /F "%STATE%.hdr"
if defined PUT if not defined BAD if exist "%STATE%.hdr" set "BAD=1"
if defined PUT if not defined BAD move /Y "%STATE%.new" "%STATE%.bin" >nul || set "BAD=1"
if defined PUT if not defined BAD copy /Y "%STATE%%RES%.hdr" "%STATE%.hdr" >nul || set "BAD=1"
if defined BAD (
  echo Could not set the files of %RES% m cells. Is one of them missing or open? Nothing was started.
  pause & exit /b 1
)
echo Cell size: %RES% m.

echo Configuring paths for this folder...

REM (1a) write svpaths.dat -- only the 5 directories the model actually uses.
REM      (%%~R, not %ROOT%: a bracket in the folder's name would end the block)
for %%R in ("%ROOT%") do >"%ROOT%\parm\svpaths.dat" (
  echo  ^&svpaths
  echo  binpath=  '%%~R\bin\'
  echo  workpath= '%%~R\'
  echo  parmpath= '%%~R\parm\'
  echo  gispath=  '%%~R\gis\'
  echo  outpath=  '%%~R\out\'
  echo  /
)

REM (1b) patch the one absolute path inside simcon.prm (the restart-state dir).
REM     Single-quoted PowerShell + env vars keep the .bat free of quote-escaping.
set "SIMCON=%ROOT%\parm\simcon.prm"
powershell -NoProfile -ExecutionPolicy Bypass -Command "(Get-Content -Raw $env:SIMCON) -replace 'statesvpath *= *''[^'']*''', ('statesvpath = ''' + $env:ROOT + '\statesv\''') | Set-Content -NoNewline -Encoding ascii $env:SIMCON"
if errorlevel 1 (
  echo.
  echo Could not configure the state path. See 0_QUICKSTART.md and try again.
  pause & exit /b 1
)

REM (1c) ensure the output directory exists (the model writes here but won't
REM      create it; safe whether or not the empty out\ shipped/survived a zip).
if not exist "%ROOT%\out" mkdir "%ROOT%\out"

echo.
echo Starting sav6.exe. Ten years take minutes at 500 m and up to an hour at 100 m.
echo Adjust nmnths in parm\simcon.prm to change the run length. See 0_QUICKSTART.md.
echo.

REM (2) run the model, showing its console output AND saving it to run.log in
REM     this folder. 2_POSTPROCESS.bat reads run.log to confirm the run finished
REM     (the model prints "Done!" only at the end of the run; an early stop can
REM     still exit with code 0). Built-in PowerShell only, no admin rights needed.
REM     The log is written as plain ASCII so R can read it.
set "RUNLOG=%ROOT%\run.log"
set "SAVEXE=%ROOT%\bin\sav6.exe"
REM   unbuffered model output, so progress shows live through the pipe
set "GFORTRAN_UNBUFFERED_PRECONNECTED=y"
pushd "%ROOT%\parm"
powershell -NoProfile -ExecutionPolicy Bypass -Command "$w = New-Object System.IO.StreamWriter($env:RUNLOG, $false, [System.Text.Encoding]::ASCII); $rc = 1; try { & $env:SAVEXE 2>&1 | ForEach-Object { $s = [string]$_; [Console]::WriteLine($s); $w.WriteLine($s); $w.Flush() }; $rc = $LASTEXITCODE } finally { $w.Close() }; exit $rc"
set RC=%ERRORLEVEL%
popd
REM   record the exit code in run.log too: 2_POSTPROCESS.bat refuses a non-zero one
>>"%RUNLOG%" echo MODEL EXIT CODE: %RC%

echo.
echo Model finished ^(exit code %RC%^).
echo Outputs are in: %ROOT%\out
echo Console log:    %RUNLOG%
echo Tidy them into a structured run folder with 2_POSTPROCESS.bat, or in R install
echo the bundled SAVANNA_R_pkg_*.tar.gz and use sv_load^(^).
pause
