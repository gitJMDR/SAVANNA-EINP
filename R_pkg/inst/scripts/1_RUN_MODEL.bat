@echo off
setlocal
REM ===========================================================================
REM  Run the SAVANNA v6 (Elk Island) model from this bundle.
REM  Double-click this file, or run it from a Command Prompt.
REM
REM  It (1) points the deck at THIS folder's current location (so the bundle is
REM  relocatable -- safe to run after moving/renaming/copying it), then
REM  (2) launches sav6.exe from the parm folder (where it reads svpaths.dat).
REM  Outputs land in out\ and the model's console output in run.log ; tidy them
REM  with 2_POSTPROCESS.bat.
REM ===========================================================================

REM --- bundle root (this file's folder, no trailing backslash) ---------------
set "ROOT=%~dp0"
if "%ROOT:~-1%"=="\" set "ROOT=%ROOT:~0,-1%"

echo Configuring paths for this folder...

REM (1a) write svpaths.dat -- only the 5 directories the model actually uses.
>"%ROOT%\parm\svpaths.dat" (
  echo  ^&svpaths
  echo  binpath=  '%ROOT%\bin\'
  echo  workpath= '%ROOT%\'
  echo  parmpath= '%ROOT%\parm\'
  echo  gispath=  '%ROOT%\gis\'
  echo  outpath=  '%ROOT%\out\'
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
echo Starting sav6.exe. The deck ships at 100 m ^(production: a full run takes
echo ~1.5 hours^). For a fast ~5-minute test, double-click run_toggle500.bat
echo first ^(then run_toggle100.bat to switch back^). Adjust nmnths in
echo parm\simcon.prm to change the run length. See 0_QUICKSTART.md.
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
