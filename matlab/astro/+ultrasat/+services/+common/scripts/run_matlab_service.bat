@echo off
rem ***************************************************************************
rem Project     : ULTRASAT SOC
rem Filename    : +ultrasat/+services/+common/scripts/run_matlab_service.bat
rem Author      : Chen Tishler
rem Created     : 01/12/2026
rem Modified    : 01/12/2026
rem Description : Run a MATLAB worker service from source (licensed MATLAB).
rem               Called by <service>\scripts\run_service_windows.bat
rem ***************************************************************************
rem
rem Usage:  run_matlab_service.bat "CALL" ["SETUP"]
rem
rem   CALL    MATLAB statement that runs the service (blocking)
rem   SETUP   MATLAB statement that sets the path, instead of
rem           soc_service_setup_path()
rem
rem Required environment:  SOC_PATH
rem Optional:
rem   MATLAB_EXE              default: matlab (from PATH)
rem   ASTROPACK_PATH          default: the checkout containing this script
rem   ASTROPACK_CONFIG_PATH   default: %ASTROPACK_PATH%\config
rem
rem The worker is restarted if MATLAB exits. Stop with Ctrl+C.
rem ***************************************************************************

setlocal

set "SOC_CALL=%~1"
set "SOC_SETUP=%~2"

if "%SOC_CALL%"=="" (
    echo ERROR: missing MATLAB statement to run
    exit /b 2
)
if "%SOC_PATH%"=="" (
    echo ERROR: SOC_PATH is not set
    exit /b 1
)
if "%MATLAB_EXE%"=="" set "MATLAB_EXE=matlab"
if "%SOC_SETUP%"=="" set "SOC_SETUP=addpath('%~dp0'); soc_service_setup_path()"
if "%ASTROPACK_PATH%"=="" for %%I in ("%~dp0..\..\..\..\..\..") do set "ASTROPACK_PATH=%%~fI"
if "%ASTROPACK_CONFIG_PATH%"=="" set "ASTROPACK_CONFIG_PATH=%ASTROPACK_PATH%\config"

:run
"%MATLAB_EXE%" -batch "%SOC_SETUP%; %SOC_CALL%"
echo MATLAB exited, restarting in 5 seconds...
rem ping is used as a delay: "timeout" fails when the input is redirected
ping -n 6 127.0.0.1 >nul
goto run
