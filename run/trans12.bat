:: -----------------------------------------------------------
:: Datei : trans2.bat 
:: Author: Jens Kallup - paule32.jk
::         (c) 2025 kallup non-profit
::
:: Siehe    : trans2.lisp
:: Parameter: keine
:: -----------------------------------------------------------
@echo off
setlocal

set "SBCL=sbcl.exe"
set "SCRIPT=%~dp0../src/trans12.lisp"

"%SBCL%" --noinform --script "%SCRIPT%"
set "RC=%ERRORLEVEL%"

endlocal & exit /b %RC%

:: -----------------------------------------------------------
:: Ende der Datei.
:: -----------------------------------------------------------
