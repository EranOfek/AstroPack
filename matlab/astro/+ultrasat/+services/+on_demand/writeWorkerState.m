%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : ultrasat.services.on_demand.writeWorkerState
% Author      : Chen Tishler <chen@tishler.dev>
% Created     : 2026-12-11
% Modified    : 2026-12-22
% Description : Write the state file of one worker, <type>/workers/<host>.json.
%==========================================================================

function writeWorkerState(FileName, State, Args)
    % writeWorkerState Atomically replace the worker state file (read by monitoring).
    %
    % Input  : FileName - full path of <type>/workers/<host>.json
    %          State    - 'idle' | 'busy'
    %          Args.WorkerId, Args.RequestId, Args.TimeoutSec
    % Output : -
    % Example: writeWorkerState(F, 'busy', 'RequestId', 'x', 'TimeoutSec', 600)

    arguments
        FileName (1,1) string
        State (1,1) string
        Args.WorkerId (1,1) string = ""
        Args.RequestId (1,1) string = ""
        Args.TimeoutSec = []
    end

    S = struct( ...
        'host', ultrasat.services.on_demand.onDemandHostName(), ...
        'pid', feature('getpid'), ...
        'worker_id', char(Args.WorkerId), ...
        'state', char(State), ...
        'request_id', char(Args.RequestId), ...
        'timeout_sec', Args.TimeoutSec, ...
        'algo_versions', struct('forced_photometry', ...
            ultrasat.services.on_demand.forced_photometry.algoVersion()), ...
        'code_version', ultrasat.services.on_demand.onDemandCodeVersion(), ...
        'updated_at', ultrasat.services.on_demand.onDemandUtcNow());

    Folder = fileparts(FileName);
    if ~isfolder(Folder)
        mkdir(Folder);
    end
    TmpFile = char(strcat(FileName, '.tmp'));
    fid = fopen(TmpFile, 'wt');
    if fid < 0
        error('OnDemand:WorkerState', 'Cannot write %s', TmpFile);
    end
    fprintf(fid, '%s', jsonencode(S));
    fclose(fid);
    movefile(TmpFile, char(FileName), 'f');
end
