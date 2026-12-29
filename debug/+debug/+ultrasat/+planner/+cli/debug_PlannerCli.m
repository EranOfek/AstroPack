%==========================================================================
% Project     : ULTRASAT Planner
% File        : debug/+debug/+ultrasat/+planner/+cli/debug_PlannerCli.m
% Author      : Chen Tishler <chen@tishler.dev>
% Created     : 2026-12-29
% Updated     : 2026-12-29
% Description : Create HCS and LCS plans from the command line and save them to
%               .mat files (GUI "load from file") and .json files (MCS import).
%==========================================================================

function debug_PlannerCli(OutDir)
    % Usage: debug.ultrasat.planner.cli.debug_PlannerCli()
    arguments
        OutDir {mustBeTextScalar} = fullfile(getenv('ASTROPACK_DATA_PATH'), 'ULTRASAT', 'PlannerGUI')
    end

    OutDir = char(OutDir);
    if ~isfolder(OutDir)
        mkdir(OutDir);
    end

    p = ultrasat.planner.cli.PlannerCli('UserName', 'debug');

    % HCS: one target, from the default HCS list
    p.newPlan('HCS', 'Title', 'cli_hcs');
    disp(p.listTargets());
    p.build('Target', 'HCS_S1');
    p.saveToFile(fullfile(OutDir, 'cli_hcs.mat'));
    p.exportPlan(fullfile(OutDir, 'cli_hcs.json'));     % import in MCS

    % LCS: all default targets
    p.newPlan('LCS', 'Title', 'cli_lcs');
    p.build();
    p.saveToFile(fullfile(OutDir, 'cli_lcs.mat'));
    p.exportPlan(fullfile(OutDir, 'cli_lcs.json'));     % import in MCS

    % Server actions need services.json, ULTRASAT_PLANNER_* and running services:
    %   p.login();
    %   p.savePlan();
    %   p.submit('AllowUnvalidated', true);
end
