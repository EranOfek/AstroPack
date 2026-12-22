%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : ultrasat.services.on_demand.forced_photometry.algoVersion
% Author      : Chen Tishler <chen@tishler.dev>
% Created     : 2026-12-22
% Modified    : 2026-12-22
% Description : Version of the forced photometry science result.
%==========================================================================

function Version = algoVersion()
    % algoVersion Change it when the result changes; stored results of
    % another version are not reused.
    %
    % Input  : -
    % Output : Version - char
    % Example: V = ultrasat.services.on_demand.forced_photometry.algoVersion()

    Version = 'mock-1';
end
