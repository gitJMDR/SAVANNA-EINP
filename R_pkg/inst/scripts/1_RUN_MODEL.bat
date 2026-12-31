@echo off
setlocal
REM ===========================================================================
REM  Run the SAVANNA model (Elk Island) from this bundle.
REM  Double-click this file and answer 100 or 500, or run it from a Command Prompt:
REM    1_RUN_MODEL.bat 500
REM
REM  It (0) sets the cell size: all the files of 100 m or of 500 m cells, together,
REM  every time, so that a run can never read files of both; (1) points the deck at
REM  THIS folder's current location (so the bundle is relocatable -- safe to run
REM  after moving/renaming/copying it) and checks that it does; then (2) launches
REM  sav6.exe from the parm folder (where it reads svpaths.dat). Whatever it cannot
REM  do or does not understand stops it before the model starts, with the reason.
REM  Outputs land in out\ and the model's console output in run.log ; tidy them
REM  with 2_POSTPROCESS.bat.
REM ===========================================================================

REM --- bundle root (this file's folder, no trailing backslash) ---------------
set "ROOT=%~dp0"
if "%ROOT:~-1%"=="\" set "ROOT=%ROOT:~0,-1%"
set "SIMCON=%ROOT%\parm\simcon.prm"
set "PS=powershell -NoProfile -ExecutionPolicy Bypass -Command"

REM --- can this folder be used? Asked before any file is touched --------------
REM [ ] would be read as a wildcard, and a ' or an accent would end up wrong in the two
REM files that hold the path.
REM In simcon.prm one line must read  statesvpath = '...'  outside a comment: that is
REM the text between the quotes that step (1b) changes. Windows PowerShell does what
REM a .bat cannot; <nul keeps it from reading the answers typed below.
set "FIND=$t = [Text.Encoding]::GetEncoding(28591).GetString([IO.File]::ReadAllBytes($env:SIMCON));"
set "FIND=%FIND% $all = [regex]::Matches($t, '(?im)^[^!\r\n]*?\bstatesvpath[\t ]*=');"
set "FIND=%FIND% $one = [regex]::Matches($t, '(?im)^[^!\r\n]*?\bstatesvpath[\t ]*=[\t ]*''([^''\r\n]*)''');"
set "FIND=%FIND% if ($all.Count -ne 1 -or $one.Count -ne 1) { exit 5 };"
%PS% "$ErrorActionPreference = 'Stop'; try { if ($env:ROOT -match '[^\x20-\x7E]' -or $env:ROOT.IndexOfAny('[]'''.ToCharArray()) -ge 0) { exit 3 }; if (-not [IO.File]::Exists($env:SIMCON)) { exit 4 }; %FIND% exit 0 } catch { exit 6 }" <nul
set "WHY=%ERRORLEVEL%"
if "%WHY%"=="3" (
  echo This folder cannot be used where it stands:
  echo   "%ROOT%"
  echo Its path holds a square bracket, an apostrophe, or a character that is not plain
  echo English, such as a letter with an accent or a long dash. Rename the folder, or move
  echo it, for example to C:\savanna. Nothing was started.
  pause & exit /b 1
)
if "%WHY%"=="4" (
  echo parm\simcon.prm is missing. Nothing was started.
  pause & exit /b 1
)
if "%WHY%"=="5" (
  echo parm\simcon.prm must hold one line that reads
  echo   statesvpath = '..\statesv\'
  echo with single quotes and not behind an exclamation mark. The launcher writes the path
  echo of this folder there. Put the line right and start again. Nothing was started.
  pause & exit /b 1
)
if not "%WHY%"=="0" (
  echo parm\simcon.prm could not be read, or Windows PowerShell could not be started.
  echo Nothing was started.
  pause & exit /b 1
)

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
if not exist "%ROOT%\bin\sav6.exe" (set "GONE=1" & echo   bin\sav6.exe is missing)
if defined GONE (
  echo The files named above belong to this folder. Nothing was started.
  pause & exit /b 1
)

REM the start state: its .hdr begins with the number of cells, which tells the size.
REM One of the size asked for is left alone, whoever made it. One of the other size is
REM replaced only when nothing of the user's is lost by it: its .hdr is a shipped one, or
REM absent (the window was closed in the middle of a copy), and its .bin is a shipped one.
REM The .bin is long, and is compared only when it is about to be replaced.
set "STATE=%ROOT%\statesv\statesvout"
set "NOW=" & set "N100=" & set "N500=" & set "KEEP="
if exist "%STATE%.hdr" for /f "usebackq tokens=1" %%N in ("%STATE%.hdr") do if not defined NOW set "NOW=%%N"
if exist "%STATE%100.hdr" for /f "usebackq tokens=1" %%N in ("%STATE%100.hdr") do if not defined N100 set "N100=%%N"
if exist "%STATE%500.hdr" for /f "usebackq tokens=1" %%N in ("%STATE%500.hdr") do if not defined N500 set "N500=%%N"
if defined NOW if "%RES%"=="100" if "%NOW%"=="%N100%" set "KEEP=1"
if defined NOW if "%RES%"=="500" if "%NOW%"=="%N500%" set "KEEP=1"
if not exist "%STATE%.bin" set "KEEP="
set "OWN="
set "SAME="
set "BLIND="
for %%N in (100 500) do fc /b "%STATE%.hdr" "%STATE%%%N.hdr" <nul >nul 2>nul && set "SAME=%%N"
if not defined KEEP if exist "%STATE%.hdr" if not defined SAME set "OWN=1"
set "SUM=function Get-Sum($f) { $s = [IO.File]::OpenRead($f); try { [BitConverter]::ToString((New-Object Security.Cryptography.SHA256CryptoServiceProvider).ComputeHash($s)) } finally { $s.Close() } };"
if not defined KEEP if not defined OWN if exist "%STATE%.bin" (
  set "BLIND=1"
  %PS% "$ErrorActionPreference = 'Stop'; %SUM% try { $p = $env:STATE + '.bin'; foreach ($n in '100', '500') { $f = $env:STATE + $n + '.bin'; if ([IO.File]::Exists($f) -and (New-Object IO.FileInfo $f).Length -eq (New-Object IO.FileInfo $p).Length) { if ((Get-Sum $f) -eq (Get-Sum $p)) { exit 0 } } }; exit 7 } catch { exit 8 }" <nul && set "BLIND="
  if errorlevel 7 if not errorlevel 8 (set "OWN=1" & set "BLIND=")
)
if defined BLIND (
  echo statesv\statesvout.bin could not be compared with the ones that came with this folder.
  echo Is it open in another program? Nothing was started.
  pause & exit /b 1
)
if not defined KEEP for %%E in (bin hdr) do if not exist "%STATE%%RES%.%%E" (set "GONE=1" & echo   statesv\statesvout%RES%.%%E is missing)
if defined GONE (
  echo The files named above belong to this folder. Nothing was started.
  pause & exit /b 1
)
if defined OWN (
  echo.
  echo statesv\statesvout.bin and statesvout.hdr are not a start state of %RES% m cells, and not
  echo a pair that came with this folder. If you need them, give both another name; if not,
  echo delete both. Then start again. Nothing was started.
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

REM --- from here on files change ----------------------------------------------
REM run.log goes first, under the name run.log.last. It is held open while a model runs,
REM so if it cannot be renamed another run is going on in this folder; and the log of the
REM last run must not stand beside input files that are no longer that run's.
set "RUNLOG=%ROOT%\run.log"
set "LAST="
if exist "%RUNLOG%" move /Y "%RUNLOG%" "%RUNLOG%.last" >nul 2>nul && set "LAST=1"
if exist "%RUNLOG%" (
  echo run.log cannot be renamed. Is a model running in this folder, or run.log open in another
  echo program? Or may this folder not be written to? Nothing was started.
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
if defined PUT copy /Y "%STATE%%RES%.bin" "%STATE%.launcher_tmp" >nul || set "BAD=1"
if defined PUT if not defined BAD if exist "%STATE%.hdr" del /F "%STATE%.hdr"
if defined PUT if not defined BAD if exist "%STATE%.hdr" set "BAD=1"
if defined PUT if not defined BAD move /Y "%STATE%.launcher_tmp" "%STATE%.bin" >nul || set "BAD=1"
if defined PUT if not defined BAD copy /Y "%STATE%%RES%.hdr" "%STATE%.hdr" >nul || set "BAD=1"
if defined BAD (
  echo Could not set the files of %RES% m cells. Is one of them missing or open? Nothing was started.
  if defined LAST echo The log of the last run is now run.log.last.
  pause & exit /b 1
)
echo Cell size: %RES% m.
if defined PUT echo Start state: a copy of statesvout%RES%.
if not defined PUT if "%SAME%"=="%RES%" echo Start state: statesv\statesvout.bin as it lies there. By its .hdr it is statesvout%RES%.
if not defined PUT if not "%SAME%"=="%RES%" echo Start state: statesv\statesvout.bin as it lies there. It is NOT the one in statesvout%RES%.

echo Configuring paths for this folder...

REM (1a) write svpaths.dat -- only the 5 directories the model actually uses.
REM      (%%~R, not %ROOT%: a bracket in the folder's name would end the block)
REM      The old one goes first, so that it can never be read in place of this one.
if exist "%ROOT%\parm\svpaths.dat" del /F "%ROOT%\parm\svpaths.dat" 2>nul
if exist "%ROOT%\parm\svpaths.dat" (
  echo parm\svpaths.dat cannot be replaced. Is it open in another program? Nothing was started.
  if defined LAST echo The log of the last run is now run.log.last.
  pause & exit /b 1
)
for %%R in ("%ROOT%") do >"%ROOT%\parm\svpaths.dat" (
  echo  ^&svpaths
  echo  binpath=  '%%~R\bin\'
  echo  workpath= '%%~R\'
  echo  parmpath= '%%~R\parm\'
  echo  gispath=  '%%~R\gis\'
  echo  outpath=  '%%~R\out\'
  echo  /
)

REM (1b) check svpaths.dat, then put the folder of the start states into simcon.prm.
REM     simcon.prm keeps every other byte: it is read and written with one character for
REM     each byte. The new text goes to simcon.launcher_tmp, is read back, and only then moved over
REM     the old one; if the path is right already, nothing is written.
if exist "%ROOT%\parm\simcon.launcher_tmp" del /F "%ROOT%\parm\simcon.launcher_tmp" 2>nul
set "WANT=$r = $env:ROOT; $n = [string][char]13 + [char]10;"
set "WANT=%WANT% $want = ' &svpaths' + $n + ' binpath=  ''' + $r + '\bin\''' + $n + ' workpath= ''' + $r + '\''' + $n + ' parmpath= ''' + $r + '\parm\''' + $n + ' gispath=  ''' + $r + '\gis\''' + $n + ' outpath=  ''' + $r + '\out\''' + $n + ' /' + $n;"
set "WANT=%WANT% if ([IO.File]::ReadAllText($r + '\parm\svpaths.dat') -cne $want) { exit 8 };"
%PS% "$ErrorActionPreference = 'Stop'; try { %WANT% } catch { exit 8 }; try { %FIND% $g = $one[0].Groups[1]; $new = $t.Substring(0, $g.Index) + $r + '\statesv\' + $t.Substring($g.Index + $g.Length); if ($new -ceq $t) { exit 0 }; $e = [Text.Encoding]::GetEncoding(28591); $f = $r + '\parm\simcon.launcher_tmp'; [IO.File]::WriteAllBytes($f, $e.GetBytes($new)); if ($e.GetString([IO.File]::ReadAllBytes($f)) -cne $new) { exit 9 }; exit 10 } catch { exit 9 }" <nul
set "WHY=%ERRORLEVEL%"
if "%WHY%"=="10" move /Y "%ROOT%\parm\simcon.launcher_tmp" "%SIMCON%" >nul 2>nul && set "WHY=0"
if not "%WHY%"=="0" if exist "%ROOT%\parm\simcon.launcher_tmp" del /F "%ROOT%\parm\simcon.launcher_tmp" 2>nul
if "%WHY%"=="8" (
  echo parm\svpaths.dat could not be written whole. Is the disk full, or the folder closed
  echo to writing? Nothing was started.
  if defined LAST echo The log of the last run is now run.log.last.
  pause & exit /b 1
)
if not "%WHY%"=="0" (
  echo The path of the start states could not be written into parm\simcon.prm. Is the file
  echo read-only, or open in another program? It was left as it was. Nothing was started.
  if defined LAST echo The log of the last run is now run.log.last.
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
set "SAVEXE=%ROOT%\bin\sav6.exe"
REM   unbuffered model output, so progress shows live through the pipe
set "GFORTRAN_UNBUFFERED_PRECONNECTED=y"
pushd "%ROOT%\parm"
powershell -NoProfile -ExecutionPolicy Bypass -Command "$w = New-Object System.IO.StreamWriter($env:RUNLOG, $false, [System.Text.Encoding]::ASCII); $rc = 1; try { & $env:SAVEXE 2>&1 | ForEach-Object { $s = [string]$_; [Console]::WriteLine($s); $w.WriteLine($s); $w.Flush() }; $rc = $LASTEXITCODE } finally { $w.Close() }; exit $rc"
set RC=%ERRORLEVEL%
popd
REM   record the exit code in run.log too: 2_POSTPROCESS.bat refuses a non-zero one
>>"%RUNLOG%" echo MODEL EXIT CODE: %RC%

REM (3) say how it ended. Finished means both: "Done!" in the log, and exit code 0. A run
REM     that stopped early can end with 0; this window then ends with 1.
set "DONE="
findstr /r /c:"^ *Done! *$" "%RUNLOG%" >nul 2>nul && set "DONE=1"
set "CODE=%RC%"
if not defined DONE if "%RC%"=="0" set "RC=1"
echo.
if not "%RC%"=="0" (
  echo The run did NOT finish ^(exit code %CODE%^). The last lines above say where it stopped; what
  echo the model printed is also in run.log. Do not use what lies in out\.
  echo Console log:    "%RUNLOG%"
  pause
  exit /b %RC%
)
echo The run finished ^(exit code 0^).
echo Outputs are in: "%ROOT%\out"
echo Console log:    "%RUNLOG%"
echo Tidy them into a structured run folder with 2_POSTPROCESS.bat, or in R install
echo the bundled SAVANNA_R_pkg_*.tar.gz and use sv_load^(^).
pause
exit /b 0
