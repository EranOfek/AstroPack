function tests = test_buildRefImagesMinEpoch
    % Unit tests for the MinEpoch guard of pipeline.last.reference.buildRefImages (issue #1404).
    %
    % A mock DB (a struct whose 'query' field returns a fixed table of crops) stands in
    % for ClickHouse, and the fields are ad hoc sky points, so no image is read and
    % no catalog is fetched: every case below stops at the epoch count of the DB.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testUnknownActionIsRejected(testCase)
    testCase.verifyError(@() build(mockDB(3), 'MinEpochAction','none'), 'buildRefImages:MinEpochAction');
end

function testErrorActionThrows(testCase)
    testCase.verifyError(@() build(mockDB(3), 'MinEpochAction','error'), 'buildRefImages:TooFewEpochs');
end

function testSkipActionSkipsFewEpochs(testCase)
    % with 'skip', a field with 3 epochs in the DB is not built
    [Result, Info] = build(mockDB(3), 'MinEpochAction','skip');
    testCase.verifyTrue(isemptyImage(Result), 'A skipped field must give an empty AstroImage.');
    testCase.verifyEqual(Info.RefMode, "skipped");
    testCase.verifyEqual(Info.Nepoch, 3);
end

function testBestActionSkipsFieldWithoutEpochs(testCase)
    % with the default 'best', a field with no epoch at all is still skipped
    [Result, Info] = build(mockDB(0));
    testCase.verifyTrue(isemptyImage(Result), 'A field with no epoch must give an empty AstroImage.');
    testCase.verifyEqual(Info.RefMode, "skipped");
    testCase.verifyEqual(Info.Nepoch, 0);
end

function testInfoHasOneElementPerField(testCase)
    % every field has its own Info element, also when the fields are skipped
    [Result, Info] = build(mockDB(2), 'MinEpochAction','skip', 'RA',[210 211], 'Dec',[54 54], 'RefName',["a","b"]);
    testCase.verifySize(Result, [2 1]);
    testCase.verifySize(Info, [1 2]);
    testCase.verifyEqual([Info.RefMode], ["skipped","skipped"]);
    testCase.verifyEqual([Info.Nepoch], [2 2]);
    testCase.verifyEqual([Info.CounterBadWCS], [0 0]);
end

function testFailedFieldIsRecorded(testCase)
    % an error in one field is recorded in Info, and the next field is still processed (issue #1556)
    [Result, Info] = build(failFirstDB(3), 'MinEpochAction','skip', 'RA',[210 211], 'Dec',[54 54], 'RefName',["a","b"]);
    testCase.verifySize(Result, [2 1]);
    testCase.verifyTrue(isemptyImage(Result), 'A failed or skipped field must give an empty AstroImage.');
    testCase.verifyEqual([Info.RefMode], ["failed","skipped"]);
    testCase.verifyEqual(Info(1).ErrorId, "mock:dbDown");
    testCase.verifyTrue(contains(Info(1).ErrorMessage, "DB is down"));
    testCase.verifyEqual(Info(2).ErrorMessage, "");
end

function testStopOnErrorRethrows(testCase)
    % with 'StopOnError' the error of the first field stops the run
    testCase.verifyError(@() build(failFirstDB(3), 'MinEpochAction','skip', 'StopOnError',true, ...
        'RA',[210 211], 'Dec',[54 54], 'RefName',["a","b"]), 'mock:dbDown');
end

function testNewInfoFieldsDefaults(testCase)
    % the counters added by issue #1556 start from 0 in every field
    [~, Info] = build(mockDB(3), 'MinEpochAction','skip');
    testCase.verifyEqual(Info.CounterCoverage, 0);
    testCase.verifyEqual(Info.CounterNoZP, 0);
    testCase.verifyTrue(isnan(Info.BestCoverage));
    testCase.verifyEqual(Info.ErrorId, "");
end

%% Helpers

function [Result, Info] = build(DB, varargin)
    % one ad hoc field unless RA/Dec are given; nothing is written
    Args = [{'DB',DB, 'RA',210.8, 'Dec',54.3, 'Write2Disk',false, 'Verbose',0, 'BasePath',{tempdir}}, varargin];
    [Result, Info] = pipeline.last.reference.buildRefImages([], Args{:});
end

function DB = mockDB(Nepoch)
    % a DB whose query returns 2 crops for each of Nepoch epochs of one telescope, one night
    % per epoch (the columns of the default 'GroupByFields', InputVersion 'v1')
    N = 2 * Nepoch;
    Day = repelem((1:Nepoch).', 2);
    T = table(ones(N,1), ones(N,1), 2026*ones(N,1), ones(N,1), Day, repmat("000000v1",N,1), ...
              2460000 + Day, 2.5 * ones(N,1), ...
              'VariableNames', {'mountnum','camnum','diryear','dirmon','dirday','subdir','jd_start','fwhm'});
    DB = struct('query', @(Q) T);
end

function DB = failFirstDB(Nepoch)
    % as mockDB, but the first query throws mock:dbDown
    Good  = mockDB(Nepoch);
    Calls = containers.Map('n', 0);   % a handle, so that the count survives between calls
    DB = struct('query', @(Q) failFirstQuery(Q, Good, Calls));
end

function T = failFirstQuery(Q, Good, Calls)
    Calls('n') = Calls('n') + 1;
    if Calls('n') == 1
        error('mock:dbDown', 'DB is down');
    end
    T = Good.query(Q);
end

function Flag = isemptyImage(AI)
    Flag = all(arrayfun(@(A) isempty(A.Image), AI(:)));
end
