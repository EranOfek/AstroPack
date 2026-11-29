%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : +ultrasat/+services/+snr_calc/scripts/snr_calc_setup_path.m
% Author      : Chen Tishler
% Created     : 29/11/2026
% Modified    : 29/11/2026
% Description : Set the MATLAB path needed by the SNR calculator service, for
%               running from source and for compiling on a new machine.
%==========================================================================

function snr_calc_setup_path()
    % Add the AstroPack folders and the data folders to the MATLAB path.
    %
    % Input  : environment variable ASTROPACK_DATA_PATH (required): data root
    %          containing +cats/+spec/+filter and spec/SpecGalQSO
    % Output : none
    % Author : Chen Tishler (2026)
    % Example: snr_calc_setup_path()
    %
    % The AstroPack root is taken from the location of this file. The folder
    % order follows matlab/startup/startup.m, so that names resolve the same
    % way as on a developer machine.

    % .../matlab/astro/+ultrasat/+services/+snr_calc/scripts
    MatlabPath = fileparts(mfilename('fullpath'));
    for I = 1:5
        MatlabPath = fileparts(MatlabPath);
    end
    assert(isfolder(fullfile(MatlabPath, 'base')), 'AstroPack matlab folder not found: %s', MatlabPath);

    Folders = {'astro', 'base', 'external', ...
        fullfile('external', 'str2doubles', 'str2doubles'), ...
        'mex', 'image', 'util', 'obsolete'};
    for I = 1:numel(Folders)
        addpath(fullfile(MatlabPath, Folders{I}));
    end

    DataPath = getenv('ASTROPACK_DATA_PATH');
    assert(~isempty(DataPath), 'ASTROPACK_DATA_PATH env must be set');
    DataFolders = {DataPath, fullfile(DataPath, 'spec'), fullfile(DataPath, 'spec', 'SpecGalQSO')};
    for I = 1:numel(DataFolders)
        assert(isfolder(DataFolders{I}), 'data folder not found: %s', DataFolders{I});
        addpath(DataFolders{I});
    end

    % The scripts folder holds the entry point of the compiled application
    addpath(fileparts(mfilename('fullpath')));
end
