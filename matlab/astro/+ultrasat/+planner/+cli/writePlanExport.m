%==========================================================================
% Project     : ULTRASAT Planner
% File        : +planner/+cli/writePlanExport.m
% Author      : Chen Tishler <chen@tishler.dev>
% Created     : 2026-12-29
% Updated     : 2026-12-29
% Description : Write a plan to a JSON file that the MCS web app imports
%==========================================================================

function writePlanExport(PlanData, Planner, FileName, IncludeMatlabMat)
    % Write PlanData as indented JSON: {format, version, exported_time, plan}
    % Input  : PlanData         - ultrasat.api.models.PlanData, synced with Planner
    %          Planner          - ultrasat.planner.uplanner of the plan
    %          FileName         - output .json file
    %          IncludeMatlabMat - add the planner object as base64 'matlab_mat'
    % Note   : 'plan' is the body /save-plan accepts, so MCS needs no conversion
    % Example: ultrasat.planner.cli.writePlanExport(PlanData, Planner, 'p.json', true)

    % The client only formats the plan here, nothing is sent
    Client = ultrasat.api.clients.PlansManagerClient('');
    Plan = Client.toApiPlan(PlanData.toStruct());

    % The importing database assigns its own pk
    Plan.pk = missing;      % JSON null ([] would be written as an empty list)

    if IncludeMatlabMat
        % Same object as submit stores: no visibility matrix or clients
        PlannerCopy = Planner.clone();
        PlannerCopy.prepareForSave();
        PlannerCopy.Pk = 0;
        PlannerCopy.Status = 'submitted';
        Plan.matlab_mat = char(ultrasat.api.utils.MatBase64Utils.matToBase64(PlannerCopy, 'planner'));
        if isempty(Plan.matlab_mat)
            error('PlannerCli:ExportFailed', 'Could not serialize the planner object');
        end
    end

    Export = struct('format', 'ultrasat-plan', 'version', 1, ...
        'exported_time', ultrasat.api.utils.DateTimeUtils.nowUtcStr(), 'plan', Plan);

    fid = fopen(char(FileName), 'w', 'n', 'UTF-8');
    if fid == -1
        error('PlannerCli:ExportFailed', 'Cannot write %s', char(FileName));
    end
    Close = onCleanup(@() fclose(fid));
    fwrite(fid, jsonencode(Export, 'PrettyPrint', true), 'char');
end
