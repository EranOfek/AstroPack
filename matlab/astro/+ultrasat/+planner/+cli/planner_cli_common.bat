@echo off
rem ***************************************************************************
rem Project     : ULTRASAT Planner
rem Filename    : +planner/+cli/planner_cli_common.bat
rem Author      : Chen Tishler <chen@tishler.dev>
rem Created     : 2026-12-29
rem Modified    : 2026-12-29
rem Description : Shared part of planner_cli_hcs.bat and planner_cli_lcs.bat
rem ***************************************************************************
rem Usage: planner_cli_common.bat hcs or lcs [--start yyyy-mm-dd] [--months N]
rem        [--out DIR] [--login] [--submit]     (--months is for HCS only)
rem Without --login and --submit no login and no server are needed.
rem MATLAB must be on the PATH (or set MATLAB_EXE) with the AstroPack startup.
rem ***************************************************************************
setlocal

set "PLAN_TYPE="
set "OUT_DIR="
set "START="
set "MONTHS=0"
set "LOGIN=false"
set "SUBMIT=false"
if not defined MATLAB_EXE set "MATLAB_EXE=matlab"

rem Read the arguments one by one
:next_arg
if "%~1"=="" goto args_done
if /i "%~1"=="hcs" (set "PLAN_TYPE=hcs") else if /i "%~1"=="lcs" (set "PLAN_TYPE=lcs") else if /i "%~1"=="--login" (set "LOGIN=true") else if /i "%~1"=="--submit" (set "SUBMIT=true") else if /i "%~1"=="--out" (goto read_out) else if /i "%~1"=="--start" (goto read_start) else if /i "%~1"=="--months" (goto read_months) else goto usage
shift
goto next_arg

:read_out
if "%~2"=="" goto usage
set "OUT_DIR=%~2"
shift
shift
goto next_arg

:read_start
if "%~2"=="" goto usage
set "START=%~2"
shift
shift
goto next_arg

:read_months
if "%~2"=="" goto usage
set "MONTHS=%~2"
shift
shift
goto next_arg

:args_done
if "%PLAN_TYPE%"=="" goto usage
if "%PLAN_TYPE%"=="lcs" if not "%MONTHS%"=="0" goto usage
if not defined ASTROPACK_DATA_PATH (
    echo ASTROPACK_DATA_PATH is not set
    exit /b 1
)

rem The logger needs a reachable SOC_PATH, use a temporary folder if there is none
if defined SOC_PATH if exist "%SOC_PATH%\" goto soc_ok
echo SOC_PATH is not available, logging to %TEMP%\ultrasat_soc
set "SOC_PATH=%TEMP%\ultrasat_soc"
if not exist "%SOC_PATH%" mkdir "%SOC_PATH%"
:soc_ok

"%MATLAB_EXE%" -batch "ultrasat.planner.cli.runPlannerCli('%PLAN_TYPE%', 'OutDir', '%OUT_DIR%', 'Login', %LOGIN%, 'Submit', %SUBMIT%, 'StartTime', '%START%', 'Months', %MONTHS%)"
exit /b %ERRORLEVEL%

:usage
echo Usage: planner_cli_hcs.bat [--start yyyy-mm-dd] [--months N] [--out DIR] [--login] [--submit]
echo        planner_cli_lcs.bat [--start yyyy-mm-dd] [--out DIR] [--login] [--submit]
exit /b 2
