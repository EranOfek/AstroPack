%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : ultrasat/+services/+snr_calc/snr_calc_service.m
% Author      : Chen Tishler
% Created     : 11/12/2022
% Modified    : 01/12/2026
% Description : MATLAB service to process SNR calculator requests using
%               JsonFileIpc (same pattern as too_planner_service)
%==========================================================================

function snr_calc_service()
    % SNR calculator service - main function (blocking)
    %
    % Input  : environment variable SOC_PATH (required)
    % Output : none
    % Author : Chen Tishler
    % Example: ultrasat.services.snr_calc.snr_calc_service()
    %
    % Runs from source (matlab -batch) or as a compiled application, see
    % ../README.md and scripts/.

    fprintf('snr_calc_service started\n');

    % Get the SOC_PATH environment variable
    SOC_PATH = getenv('SOC_PATH');
    if isempty(SOC_PATH)
        error('SnrCalc:NoSocPath', 'SOC_PATH env must be set, terminated');
    end

    % Set log file name
    ultrasat.services.common.setLogFile('snr_calc_service', 'matlab_services/snr_calc/');

    % Set the exchange paths, shared with the web application
    ExchangePath     = fullfile(SOC_PATH, 'runtime', 'exchange', 'snr_calc');
    InputPath        = fullfile(ExchangePath, 'input');
    ProcessedPath    = fullfile(ExchangePath, 'processed');
    WatchdogFileName = fullfile(ExchangePath, 'snr_calc.watchdog');

    % Name a missing filter catalog: the self test error alone does not say what to do
    DataPath = getenv('ASTROPACK_DATA_PATH');
    FilterFile = fullfile(DataPath, '+cats', '+spec', '+filter', 'AstFilterCat.mat');
    if ~isempty(DataPath) && ~isfile(FilterFile)
        io.msgLog(LogLevel.Error, ['missing data file: %s - copy AstFilterCat.mat (exact name) ' ...
            'there from the old server or its backup'], strrep(FilterFile, '\', '/'));
    end

    % Self test: loads the calculator (so the first user does not wait for it)
    % and reports missing data files at startup
    Health = ultrasat.services.snr_calc.processRequest(struct('action', 'health'));
    if strcmp(Health.status, 'ok')
        io.msgLog(LogLevel.Info, 'self test passed');
    else
        io.msgLog(LogLevel.Error, 'self test FAILED: %s', Health.message);
    end

    % Create the JsonFileIpc object
    io.msgLog(LogLevel.Info, 'creating JsonFileIpc');
    jsonIpc = ultrasat.services.common.JsonFileIpc('InputPath', InputPath, 'ProcessedPath', ProcessedPath, ...
        'Callback', @ultrasat.services.snr_calc.processRequest, 'WatchdogFileName', WatchdogFileName);

    % Blocking loop: process files in the input folder, call processRequest.m for each file
    io.msgLog(LogLevel.Info, 'calling processLoop...');
    jsonIpc.processLoop('DelaySec', 0.05);

    io.msgLog(LogLevel.Info, 'snr_calc_service terminated');
end
