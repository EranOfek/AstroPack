%==========================================================================
% Project     : ULTRASAT Planner
% File        : tests/astro/ultrasat/TestPlannerCli.m
% Author      : Chen Tishler <chen@tishler.dev>
% Created     : 2026-12-29
% Updated     : 2026-12-29
% Description : Offline tests of ultrasat.planner.cli.PlannerCli
%==========================================================================

function tests = TestPlannerCli
    tests = functiontests(localfunctions);
end


function setupOnce(testCase)
    % Skip when the planner data files are not available
    DataDir = fullfile(getenv('ASTROPACK_DATA_PATH'), 'ULTRASAT');
    assumeTrue(testCase, isfile(fullfile(DataDir, 'starlib23_table.mat')), 'Planner data not found');
    testCase.TestData.TmpFile = [tempname '.mat'];
end


function teardownOnce(testCase)
    if isfield(testCase.TestData, 'TmpFile') && isfile(testCase.TestData.TmpFile)
        delete(testCase.TestData.TmpFile);
    end
end


function testHcsBuildAndFileRoundTrip(testCase)
    p = newSession();
    p.newPlan('HCS', 'Title', 'test_hcs');
    p.build('Target', 'HCS_N2');
    verifyEqual(testCase, height(p.Planner.Plan), 1);
    verifyEqual(testCase, char(p.Planner.Plan.Name(1)), 'HCS_N2');
    p.saveToFile(testCase.TestData.TmpFile);

    % The file holds the variable the GUI loads
    Data = load(testCase.TestData.TmpFile);
    verifyEqual(testCase, Data.PlanData.plan_type, 'HCS');
    verifyNumElements(testCase, Data.PlanData.targets, 1);

    q = newSession();
    q.loadFromFile(testCase.TestData.TmpFile);
    verifyEqual(testCase, q.Planner.Title, 'test_hcs');
    verifyEqual(testCase, height(q.Planner.Plan), 1);
end


function testExportJson(testCase)
    p = newSession();
    p.newPlan('HCS', 'Title', 'test_export');
    JsonFile = [tempname '.json'];
    verifyError(testCase, @() p.exportPlan(JsonFile), 'PlannerCli:NotBuilt');
    p.build();
    p.exportPlan(JsonFile);
    Cleanup = onCleanup(@() delete(JsonFile));

    verifySubstring(testCase, fileread(JsonFile), '"pk": null');       % indented JSON
    Data = jsondecode(fileread(JsonFile));
    verifyEqual(testCase, Data.format, 'ultrasat-plan');
    verifyEmpty(testCase, Data.plan.pk);
    verifyEqual(testCase, Data.plan.title, 'test_export');
    verifyNumElements(testCase, Data.plan.targets, 1);
    verifyFalse(testCase, isfield(Data.plan, 'matlab_mat'));

    % The planner object is added only on request
    p.exportPlan(JsonFile, 'IncludeMatlabMat', true);
    Data = jsondecode(fileread(JsonFile));
    verifyNotEmpty(testCase, Data.plan.matlab_mat);
end


function testLcsBuild(testCase)
    p = newSession();
    p.newPlan('LCS');
    p.build();
    verifyGreaterThan(testCase, height(p.Planner.Plan), 0);
    verifyNotEmpty(testCase, p.Planner.LCS_obj);
end


function testLcsMovesInfeasibleDate(testCase)
    % The grid CSV accepts this date, the plan's own target table does not
    p = newSession();
    p.newPlan('LCS', 'StartTime', datetime(2027, 1, 13));
    p.build();
    verifyGreaterThan(testCase, height(p.Planner.Plan), 0);
    % Moved forward only, never before the requested date
    verifyGreaterThan(testCase, p.Planner.StartTime, datetime(2027, 1, 13, 'TimeZone', 'UTC'));
    verifyGreaterThanOrEqual(testCase, min(p.Planner.Plan.Tstart), datetime(2027, 1, 13, 'TimeZone', 'UTC'));
end


function testLcsTooShort(testCase)
    p = newSession();
    p.newPlan('LCS', 'StartTime', datetime(2029, 2, 1), 'EndTime', datetime(2029, 8, 1));
    verifyError(testCase, @() p.build(), 'PlannerCli:LcsTooShort');
end


function testUnknownTarget(testCase)
    p = newSession();
    p.newPlan('HCS');
    verifyError(testCase, @() p.build('Target', 'NoSuchTarget'), 'PlannerCli:UnknownTarget');
    verifyEqual(testCase, height(p.Planner.Plan), 0);
end


function testServerActionsNeedLogin(testCase)
    p = newSession();
    p.newPlan('HCS');
    verifyError(testCase, @() p.savePlan(), 'PlannerCli:NotLoggedIn');
    verifyError(testCase, @() p.submit(), 'PlannerCli:NotLoggedIn');
end


function p = newSession()
    p = ultrasat.planner.cli.PlannerCli('UserName', 'tester');
end
