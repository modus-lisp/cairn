@echo off
rem bin\cairn.cmd -- cairn's command line on Windows, under modus.
rem
rem Loading cairn takes seconds and a saved core starts in a fifth of one, so the first run saves a
rem core in %LOCALAPPDATA%\cairn.  A core belongs to the modus.exe that wrote it: it is saved again
rem when that, or a source file, has changed (by size or time).  CAIRN_MODUS names another modus.exe.
setlocal DisableDelayedExpansion EnableExtensions
set "BIN=%~dp0"
if defined CAIRN_MODUS (set "MODUS=%CAIRN_MODUS%") else set "MODUS=%LOCALAPPDATA%\Programs\Vessel\vessel.exe"
if not exist "%MODUS%" (
  echo cairn: no modus at "%MODUS%" ^(set CAIRN_MODUS, or run kiln's --kiln windows^) 1>&2
  exit /b 128
)
set "STORE=%LOCALAPPDATA%\cairn"
set "CORE=%STORE%\cairn.core"
set "KEY=%BIN%"
for %%F in ("%MODUS%" "%BIN%boot.lisp" "%BIN%cairn.lisp" "%BIN%..\cairn.asd" "%BIN%..\src\*.lisp") do call :key "%%~zF" "%%~tF"
if not exist "%STORE%" mkdir "%STORE%"
set "NOW=%STORE%\key.%RANDOM%"
>"%NOW%" echo %KEY%
if exist "%CORE%" fc /b "%NOW%" "%STORE%\cairn.key" >nul 2>&1 && (del "%NOW%" & goto run)

echo cairn: saving a core ^(a few seconds, once^)... 1>&2
del "%STORE%\cairn.key" "%CORE%" 2>nul
set "SAVE=%STORE%\save.lisp"
set "CORE_SLASH=%CORE:\=/%"
>"%SAVE%" echo (modus-int::save-and-die "%CORE_SLASH%")
set "CAIRN_BUILD=1"
"%MODUS%" --load "%BIN:\=/%boot.lisp" --load "%SAVE:\=/%" >"%STORE%\build.log" 2>&1 <nul
set "CAIRN_BUILD="
if not exist "%CORE%" (
  echo cairn: could not save a core; see "%STORE%\build.log" 1>&2
  del "%NOW%"
  exit /b 128
)
move /y "%NOW%" "%STORE%\cairn.key" >nul

:run
"%MODUS%" --core "%CORE%" --script "%BIN:\=/%boot.lisp" %*
exit /b %ERRORLEVEL%

:key
set "KEY=%KEY%;%~1 %~2"
exit /b 0
