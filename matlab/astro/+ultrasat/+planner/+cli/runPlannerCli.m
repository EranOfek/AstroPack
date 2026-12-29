%==========================================================================
% Project     : ULTRASAT Planner
% File        : +planner/+cli/runPlannerCli.m
% Author      : Chen Tishler <chen@tishler.dev>
% Created     : 2026-12-29
% Updated     : 2026-12-29
% Description : Create, build, save and export one HCS or LCS plan.
%               Used by the planner_cli_*.bat and planner_cli_*.sh scripts.
%==========================================================================

function runPlannerCli(PlanType, Args)
    % Run the command-line planner for one plan
    % Input  : PlanType - 'hcs' or 'lcs'
    %          OutDir   - folder of the .mat and .json files
    %          StartTime - 'yyyy-mm-dd', default: the newPlan() default
    %          Months   - HCS only: length from StartTime, 0 = the newPlan() default
    %          Login    - false (default): no server is used, only local files
    %                     true : also save to the database, credentials from
    %                            ULTRASAT_PLANNER_* environment variables
    %          Submit   - also submit the plan (implies Login)
    % Output : cli_<type>.mat (GUI load) and cli_<type>.json (MCS import);
    %          with StartTime the names end with _yyyymmdd
    % Example: ultrasat.planner.cli.runPlannerCli('hcs')
    arguments
        PlanType {mustBeTextScalar}
        Args.OutDir {mustBeTextScalar} = ''
        Args.Login (1,1) logical = false
        Args.Submit (1,1) logical = false
        Args.StartTime {mustBeTextScalar} = ''
        Args.Months (1,1) double {mustBeInteger, mustBeNonnegative} = 0
    end

    Type = upper(char(PlanType));
    if ~any(strcmp(Type, {'HCS', 'LCS'}))
        error('PlannerCli:UnsupportedType', 'PlanType must be hcs or lcs');
    end
    if strcmp(Type, 'LCS') && Args.Months > 0
        error('PlannerCli:LcsMonths', 'Months is for HCS only, LCS uses its 420-day window');
    end

    OutDir = char(Args.OutDir);
    if isempty(OutDir)
        OutDir = fullfile(getenv('ASTROPACK_DATA_PATH'), 'ULTRASAT', 'PlannerGUI');
    end
    if ~isfolder(OutDir)
        mkdir(OutDir);
    end

    % Optional time range, given to newPlan()
    TimeArgs = {};
    Suffix = '';
    if ~isempty(char(Args.StartTime))
        Start = datetime(char(Args.StartTime), 'InputFormat', 'yyyy-MM-dd');
        TimeArgs = {'StartTime', Start};
        Suffix = ['_' char(Start, 'yyyyMMdd')];
    elseif Args.Months > 0
        error('PlannerCli:NoStartTime', 'Months needs StartTime');
    end

    % Login only when the server is wanted
    p = ultrasat.planner.cli.PlannerCli();
    UseServer = Args.Login || Args.Submit;
    if UseServer
        p.login();
    end

    if Args.Months > 0
        TimeArgs = [TimeArgs, {'EndTime', Start + calmonths(Args.Months)}];
    end
    Name = sprintf('cli_%s%s', lower(Type), Suffix);
    p.newPlan(Type, 'Title', Name, TimeArgs{:});
    p.build();
    p.saveToFile(fullfile(OutDir, [Name '.mat']));
    p.exportPlan(fullfile(OutDir, [Name '.json']));

    if Args.Submit
        p.submit('AllowUnvalidated', true);     % submit saves first
    elseif UseServer
        p.savePlan();
    end

    if UseServer
        p.logout();
    end
    fprintf('Done. Files are in %s\n', OutDir);
end
