%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : ultrasat.services.on_demand.onDemandCodeVersion
% Author      : Chen Tishler
% Created     : 11/12/2026
% Description : Git commit of the AstroPack checkout that the worker runs.
%==========================================================================

function Version = onDemandCodeVersion()
    % onDemandCodeVersion Short commit hash, '' when it cannot be determined.
    %
    % Input  : -
    % Output : Version - char
    % Example: V = ultrasat.services.on_demand.onDemandCodeVersion()

    persistent Cached
    if isempty(Cached) && ~ischar(Cached)
        Folder = fileparts(mfilename('fullpath'));
        [Status, Out] = system(sprintf('git -C "%s" rev-parse --short HEAD', Folder));
        if Status == 0
            Cached = strtrim(Out);
        else
            Cached = '';
        end
    end
    Version = Cached;
end
