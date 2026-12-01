%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : +ultrasat/+services/+common/scripts/soc_service_setup_path.m
% Author      : Chen Tishler
% Created     : 01/12/2026
% Modified    : 01/12/2026
% Description : Set the MATLAB path of a SOC worker service, so that it does
%               not depend on the user's startup.m
%==========================================================================

function soc_service_setup_path()
    % Add the AstroPack folders and the data folders to the MATLAB path.
    %
    % Input  : environment variable ASTROPACK_DATA_PATH (optional): data root
    % Output : none
    % Author : Chen Tishler (2026)
    % Example: soc_service_setup_path()
    %
    % The AstroPack root is taken from the location of this file. The folder
    % list and order follow matlab/startup/startup.m.

    % .../matlab/astro/+ultrasat/+services/+common/scripts
    MatlabPath = fileparts(mfilename('fullpath'));
    for I = 1:5
        MatlabPath = fileparts(MatlabPath);
    end
    assert(isfolder(fullfile(MatlabPath, 'base')), 'AstroPack matlab folder not found: %s', MatlabPath);

    Folders = {'astro', 'base', 'external', ...
        fullfile('external', 'mie_scattering'), ...
        fullfile('external', 'kdtree', 'toolbox'), ...
        fullfile('external', 'mcount'), ...
        fullfile('external', 'str2doubles', 'str2doubles'), ...
        fullfile('external', 'VChooseK'), ...
        fullfile('external', 'Inpaint_nans'), ...
        fullfile('external', 'mcmcstat-master'), ...
        fullfile('external', 'mcmcstat-master', 'src'), ...
        'mex', fullfile('mex', 'writematrix'), ...
        'image', 'pipeline', 'soc', 'util', 'help', 'obsolete'};
    for I = 1:numel(Folders)
        addExisting(fullfile(MatlabPath, Folders{I}));
    end

    DataPath = getenv('ASTROPACK_DATA_PATH');
    if ~isempty(DataPath)
        if ~isfolder(DataPath)
            fprintf('soc_service_setup_path: WARNING: ASTROPACK_DATA_PATH folder not found: %s\n', DataPath);
        end
        addExisting(DataPath);
        addExisting(fullfile(DataPath, 'spec'));
        addExisting(fullfile(DataPath, 'spec', 'SpecGalQSO'));
        addExisting(fullfile(DataPath, 'spec', 'PicklesStellarSpec'));
    end
end

% ===========================================================================

function addExisting(Folder)
    % Add a folder to the path if it exists.

    if isfolder(Folder)
        addpath(Folder);
    end
end
