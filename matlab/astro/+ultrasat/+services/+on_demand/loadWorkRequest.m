%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : ultrasat.services.on_demand.loadWorkRequest
% Author      : Chen Tishler
% Created     : 19/11/2026
% Modified    : 11/12/2026
% Description : Load workdir request.json from inbox trigger fields.
%==========================================================================

function [WorkReq, WorkFolder] = loadWorkRequest(Trigger)
    % loadWorkRequest Validate trigger pointers and decode workdir request.json.
    % A trigger taken from an inbox may only point inside <type>/work of that inbox.

    if ~isfield(Trigger, 'request_file') || isempty(Trigger.request_file)
        error('OnDemand:MissingField', 'Missing required field: request_file');
    end
    if ~isfield(Trigger, 'work_folder') || isempty(Trigger.work_folder)
        error('OnDemand:MissingField', 'Missing required field: work_folder');
    end

    WorkFolder = string(ultrasat.tools.localPathForIo(Trigger.work_folder));
    RequestPath = string(ultrasat.tools.localPathForIo(Trigger.request_file));

    % The inbox is written by other hosts: do not follow paths out of the work tree
    if isfield(Trigger, 'IpcInputJsonFilename') && ~isempty(Trigger.IpcInputJsonFilename)
        WorkRoot = fullfile(fileparts(fileparts(char(Trigger.IpcInputJsonFilename))), 'work');
        requireInside(WorkFolder, WorkRoot, 'work_folder');
        requireInside(RequestPath, WorkFolder, 'request_file');
    end

    if ~isfile(RequestPath)
        error('OnDemand:RequestNotFound', 'request_file not found: %s', char(RequestPath));
    end

    Raw = fileread(RequestPath);
    WorkReq = jsondecode(Raw);
end

% -------------------------------------------------------------------------

function requireInside(Path, Root, Name)
    % Error unless Path is below Root, after resolving '..' and symbolic links.
    Full = char(java.io.File(char(Path)).getCanonicalPath());
    Base = char(java.io.File(char(Root)).getCanonicalPath());
    if ~startsWith(Full, [Base, filesep])
        error('OnDemand:PathNotAllowed', '%s is outside %s: %s', Name, Base, char(Path));
    end
end