@rem ---- Explorer pause: when started by double click the window stays open at the end ----
@if defined EXPLORER_PAUSE_CHILD goto :explorer_pause_skip
@if not "%~1"=="" goto :explorer_pause_skip
@echo %cmdcmdline% | "%SystemRoot%\System32\find.exe" /i "%~nx0" > NUL
@if errorlevel 1 goto :explorer_pause_skip
@echo %cmdcmdline% | "%SystemRoot%\System32\find.exe" /i "call " > NUL
@if not errorlevel 1 goto :explorer_pause_skip
@set EXPLORER_PAUSE_CHILD=1
@"%ComSpec%" /c ""%~f0""
@set EXPLORER_PAUSE_RC=%errorlevel%
@echo.
@pause
@exit /b %EXPLORER_PAUSE_RC%
:explorer_pause_skip
@echo off
rem Builds the BenchmarkConsole demo (Win32 -> Demo\Bin, Win64 -> Demo\Bin64).
rem Optional argument: RAD Studio install path (default C:\BDS\Studio\37.0).
call "%~dp0..\Build.cmd" BenchmarkConsole %1
