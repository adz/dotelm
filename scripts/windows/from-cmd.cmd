@echo off
rem Runs a program whose output goes to a file, and shows that: from-cmd.cmd PROGRAM ARGUMENT...
setlocal
set "said=%TEMP%\dotelm-said-%RANDOM%%RANDOM%.txt"
%* >"%said%" 2>&1
set "code=%errorlevel%"
type "%said%"
del "%said%"
exit /b %code%
