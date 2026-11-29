%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : +ultrasat/+services/+snr_calc/tests/test_JsonFileIpc.m
% Author      : Chen Tishler
% Created     : 29/11/2026
% Modified    : 29/11/2026
% Description : Regression tests for two fixes in
%               ultrasat.services.common.JsonFileIpc (see docs/FIXES.md)
%==========================================================================

function tests = test_JsonFileIpc
    % Function-based tests.
    % Example: runtests(<this folder>)
    tests = functiontests(localfunctions);
end


function setup(TestCase)
    TestCase.TestData.Folder = tempname;
    mkdir(TestCase.TestData.Folder);
end


function teardown(TestCase)
    rmdir(TestCase.TestData.Folder, 's');
end


function testPercentAndBackslashInResponse(TestCase)
    Text = 'at 50% of C:\data\new\table %s %d';
    Ipc = makeIpc(TestCase, @(In) struct('status', 'ok', 'message', Text));
    InputFile = writeRequest(Ipc.InputPath, 'a.json');

    Ipc.processSingleInputFile();

    Out = jsondecode(fileread(strrep(InputFile, '.json', '.out.json')));
    verifyEqual(TestCase, Out.message, Text);
    verifyFalse(TestCase, isfile(InputFile));
end


function testFileThatCannotBeMovedIsProcessedOnce(TestCase)
    Counter = containers.Map('KeyType', 'char', 'ValueType', 'double');
    Counter('n') = 0;
    Ipc = makeIpc(TestCase, @(In) countCalls(Counter));

    % Replace the processed folder with a file, so that the move fails
    rmdir(Ipc.ProcessedPath);
    fclose(fopen(Ipc.ProcessedPath, 'w'));
    writeRequest(Ipc.InputPath, 'first.json');
    writeRequest(Ipc.InputPath, 'second_with_a_longer_name.json');

    for I = 1:5
        Ipc.processSingleInputFile();
    end

    verifyEqual(TestCase, Counter('n'), 2);
    verifyEqual(TestCase, numel(Ipc.AlreadyProcessedFiles), 2);
end


function Ipc = makeIpc(TestCase, Callback)
    Ipc = ultrasat.services.common.JsonFileIpc( ...
        'InputPath', fullfile(TestCase.TestData.Folder, 'input'), ...
        'ProcessedPath', fullfile(TestCase.TestData.Folder, 'processed'), ...
        'Callback', Callback);
end


function FileName = writeRequest(Folder, Name)
    FileName = fullfile(Folder, Name);
    Fid = fopen(FileName, 'wt');
    fprintf(Fid, '%s', '{"action":"health"}');
    fclose(Fid);
end


function Out = countCalls(Counter)
    Counter('n') = Counter('n') + 1; %#ok<NASGU>
    Out = struct('status', 'ok');
end
