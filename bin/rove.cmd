@echo off
rem Fork-only Windows launcher: same CLI as bin/rove (scripts/run.sh).
setlocal
where sbcl >nul 2>&1
if errorlevel 1 (
  echo ERROR: sbcl is required to run rove. 1>&2
  exit /b 2
)
for %%I in ("%~dp0..") do set "ROVE_SOURCE_DIR=%%~fI"
sbcl --noinform --no-sysinit --no-userinit --non-interactive --load "%ROVE_SOURCE_DIR%\scripts\run.lisp" --eval "(rove/cli:main)" --end-toplevel-options %*
exit /b %ERRORLEVEL%
