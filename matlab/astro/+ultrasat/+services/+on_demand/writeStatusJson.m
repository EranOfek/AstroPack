%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : ultrasat.services.on_demand.writeStatusJson
% Author      : Chen Tishler
% Created     : 19/11/2026
% Modified    : 11/12/2026
% Description : Create or merge workdir status.json (paths serialized for JSON).
%==========================================================================

function StatusFile = writeStatusJson(WorkFolder, Patch)
    % writeStatusJson Write status.json under WorkFolder.

    arguments
        WorkFolder (1,1) string
        Patch struct
    end

  WorkFolder = string(ultrasat.tools.localPathForIo(WorkFolder));
    if ~isfolder(WorkFolder)
        mkdir(WorkFolder);
    end

    StatusFile = fullfile(WorkFolder, 'status.json');
    Status = defaultStatusTemplate();
    if isfile(StatusFile)
        try
            Status = jsondecode(fileread(StatusFile));
        catch
        end
    end

    % Record which host and which code ran the job
    if isfield(Patch, 'state') && strcmp(Patch.state, 'running')
        Patch.host = ultrasat.services.on_demand.onDemandHostName();
        Patch.code_version = ultrasat.services.on_demand.onDemandCodeVersion();
    end

    Fn = fieldnames(Patch);
    for K = 1:numel(Fn)
        Val = Patch.(Fn{K});
        if isstring(Val) || ischar(Val)
            if any(strcmp(Fn{K}, {'message', 'state', 'action', 'worker_id', 'request_id'}))
                Status.(Fn{K}) = char(Val);
            else
                Status.(Fn{K}) = char(ultrasat.tools.pathForJson(Val));
            end
        else
            Status.(Fn{K}) = Val;
        end
    end

    Text = jsonencode(Status, 'PrettyPrint', true);
    TmpFile = char(strcat(StatusFile, '.tmp'));  % StatusFile is a string
    fid = fopen(TmpFile, 'wt');
    if fid < 0
        error('OnDemand:StatusWrite', 'Cannot write %s', StatusFile);
    end
    fprintf(fid, '%s', Text);
    fclose(fid);
    movefile(TmpFile, StatusFile, 'f');
end

% -------------------------------------------------------------------------

function S = defaultStatusTemplate()
    S = struct( ...
        'state', 'queued', ...
        'request_id', '', ...
        'action', '', ...
        'created_at', '', ...
        'claimed_at', '', ...
        'started_at', '', ...
        'completed_at', '', ...
        'worker_id', '', ...
        'reclaim_count', 0, ...
        'heartbeat_at', '', ...
        'message', '');
end