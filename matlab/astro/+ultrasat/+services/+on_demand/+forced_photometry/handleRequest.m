%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : ultrasat.services.on_demand.forced_photometry.handleRequest
% Author      : Chen Tishler <chen@tishler.dev>
% Created     : 2026-11-19
% Modified    : 2026-12-22
% Description : Forced photometry on-demand handler: validate, calculate,
%               write the result table and result.json in the workdir.
%
% Notes       : This worker never accesses ClickHouse. The Python store
%               module reads the workdir files and stores them
%               (docs/DATABASE.md). The calculation is a mock for now.
%==========================================================================

function Output = handleRequest(Trigger)
    % handleRequest Run one forced photometry request, one at a time.
    %
    % Input  : Trigger - inbox JSON struct (request_file, work_folder, ...)
    % Output : IPC response struct with status, message, artifact paths
    % Example: Out = ultrasat.services.on_demand.forced_photometry.handleRequest(Trigger)

    Output = struct();
    Output.status = 'error';
    Output.message = '';
    Output.action = 'forced_photometry';

    Timer = tic();
    WorkFolder = "";
    try
        [WorkReq, WorkFolder] = ultrasat.services.on_demand.loadWorkRequest(Trigger);

        % The trigger id wins; request.json is the fallback
        RequestId = "";
        if isfield(Trigger, 'request_id') && ~isempty(Trigger.request_id)
            RequestId = string(Trigger.request_id);
        elseif isfield(WorkReq, 'request_id')
            RequestId = string(WorkReq.request_id);
        end
        Output.request_id = char(RequestId);

        WorkerId = "";
        if isfield(Trigger, 'IpcWorkerId')
            WorkerId = char(Trigger.IpcWorkerId);
        end

        % Tell clients that poll the workdir that the job started
        Now = ultrasat.services.on_demand.onDemandUtcNow();
        ultrasat.services.on_demand.writeStatusJson(WorkFolder, struct( ...
            'state', 'running', ...
            'request_id', char(RequestId), ...
            'action', 'forced_photometry', ...
            'started_at', Now, ...
            'claimed_at', Now, ...
            'worker_id', WorkerId, ...
            'heartbeat_at', Now));

        ultrasat.services.on_demand.forced_photometry.validateRequest(WorkReq);

        % Common part of result.json
        Payload = struct( ...
            'action', 'forced_photometry', ...
            'request_id', char(RequestId), ...
            'status', 'ok', ...
            'message', '', ...
            'algo_version', ultrasat.services.on_demand.forced_photometry.algoVersion(), ...
            'code_version', ultrasat.services.on_demand.onDemandCodeVersion(), ...
            'host', ultrasat.services.on_demand.onDemandHostName());

        % A dry run only tests the IPC path: no calculation and no table
        if ultrasat.services.on_demand.isDryRunRequest(WorkReq)
            Payload.dry_run = true;
            Payload.message = 'forced_photometry: dry_run mock result';
        else
            Result = ultrasat.services.on_demand.forced_photometry.calculateMock(WorkReq);
            Payload.images_found = height(Result);
            Payload.images_ok = height(Result);
            Payload.failed = {};
            Payload.table_file = 'forced_photometry.parquet';
            writeTable(WorkFolder, Payload.table_file, Result);
        end

        % result.json first, then the terminal state that readers wait for
        Payload.elapsed_sec = toc(Timer);
        ResultFile = ultrasat.services.on_demand.writeResultJson(WorkFolder, Payload);
        ultrasat.services.on_demand.writeStatusJson(WorkFolder, struct( ...
            'state', 'ok', ...
            'completed_at', ultrasat.services.on_demand.onDemandUtcNow(), ...
            'message', ''));

        Output.status = 'ok';
        Output.message = 'forced_photometry: OK';
        Output = ultrasat.services.on_demand.appendWorkArtifactPaths(Output, WorkFolder, ResultFile);
    catch Ex
        Output.status = 'error';
        Output.message = Ex.message;
        if strlength(WorkFolder) > 0
            try
                ultrasat.services.on_demand.writeStatusJson(WorkFolder, struct( ...
                    'state', 'error', ...
                    'completed_at', ultrasat.services.on_demand.onDemandUtcNow(), ...
                    'message', Ex.message));
            catch
            end
            Output = ultrasat.services.on_demand.appendWorkArtifactPaths(Output, WorkFolder, "");
        end
    end
end

% -------------------------------------------------------------------------

function writeTable(WorkFolder, Name, Result)
    % writeTable Write the result table as Parquet, replaced atomically.
    Folder = char(ultrasat.tools.localPathForIo(WorkFolder));
    TmpFile = fullfile(Folder, ['tmp_', Name]);
    parquetwrite(TmpFile, Result);
    movefile(TmpFile, fullfile(Folder, Name), 'f');
end
