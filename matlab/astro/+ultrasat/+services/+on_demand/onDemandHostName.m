%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : ultrasat.services.on_demand.onDemandHostName
% Author      : Chen Tishler
% Created     : 11/12/2026
% Description : Short host name, the same value as 'hostname -s'.
%==========================================================================

function Name = onDemandHostName()
    % onDemandHostName Host name used in worker ids and worker file names.
    %
    % Input  : -
    % Output : Name - char, characters other than letters, digits, '_' and '-' replaced by '_'
    % Example: Name = ultrasat.services.on_demand.onDemandHostName()

    persistent Cached
    if isempty(Cached)
        [Status, Out] = system('hostname -s');
        if Status ~= 0 || isempty(strtrim(Out))
            [~, Out] = system('hostname');
        end
        Cached = regexprep(strtok(strtrim(Out), '.'), '[^\w\-]', '_');
        if isempty(Cached)
            Cached = 'worker';
        end
    end
    Name = Cached;
end
