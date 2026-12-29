@echo off
rem ***************************************************************************
rem Project     : ULTRASAT Planner
rem Filename    : +planner/+cli/planner_cli_hcs.bat
rem Author      : Chen Tishler <chen@tishler.dev>
rem Created     : 2026-12-29
rem Modified    : 2026-12-29
rem Description : HCS plan, 6 months from 2027-01-13, save .mat and export .json
rem ***************************************************************************
rem Usage: planner_cli_hcs.bat [arguments of planner_cli_common.bat]
rem ***************************************************************************
call "%~dp0planner_cli_common.bat" hcs --start 2027-01-13 --months 6 %*
exit /b %ERRORLEVEL%
