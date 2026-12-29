%==========================================================================
% Project     : ULTRASAT Planner
% File        : +planner/+cli/runPlannerCli.m
% Author      : Chen Tishler <chen@tishler.dev>
% Created     : 2026-12-29
% Updated     : 2026-12-29
% Description : Create, build, save and export HCS / LCS plans in one call.
%               Used by planner_cli_test.bat and planner_cli_test.sh.
%==========================================================================

function runPlannerCli(PlanType, Args)
    % Run the command-line planner for HCS, LCS or both
    % Input  : PlanType - 'hcs', 'lcs' or 'all'
    %          OutDir   - folder of the .mat and .json files
    %          Login    - false (default): no server is used, only local files
    %                     true : also save to the database, credentials from
    %                            ULTRASAT_PLANNER_* environment variables
    %          Submit   - also submit the plan (implies Login)
    % Output : cli_<type>.mat (GUI load) and cli_<type>.json (MCS import)
    % Example: ultrasat.planner.cli.runPlannerCli('hcs')
    arguments
        PlanType {mustBeTextScalar} = 'all'
        Args.OutDir {mustBeTextScalar} = ''
        Args.Login (1,1) logical = false
        Args.Submit (1,1) logical = false
    end

    switch lower(char(PlanType))
        case 'all', Types = {'HCS', 'LCS'};
        case {'hcs', 'lcs'}, Types = {upper(char(PlanType))};
        otherwise
            error('PlannerCli:UnsupportedType', 'PlanType must be hcs, lcs or all');
    end

    OutDir = char(Args.OutDir);
    if isempty(OutDir)
        OutDir = fullfile(getenv('ASTROPACK_DATA_PATH'), 'ULTRASAT', 'PlannerGUI');
    end
    if ~isfolder(OutDir)
        mkdir(OutDir);
    end

    % Login once for all plans, only when the server is wanted
    p = ultrasat.planner.cli.PlannerCli();
    UseServer = Args.Login || Args.Submit;
    if UseServer
        p.login();
    end

    for I = 1:numel(Types)
        Type = Types{I};
        Name = sprintf('cli_%s', lower(Type));
        p.newPlan(Type, 'Title', Name);
        p.build();
        p.saveToFile(fullfile(OutDir, [Name '.mat']));
        p.exportPlan(fullfile(OutDir, [Name '.json']));

        if Args.Submit
            p.submit('AllowUnvalidated', true);     % submit saves first
        elseif UseServer
            p.savePlan();
        end
    end

    if UseServer
        p.logout();
    end
    fprintf('Done. Files are in %s\n', OutDir);
end
