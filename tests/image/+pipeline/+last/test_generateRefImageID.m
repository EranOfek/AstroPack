function tests = test_generateRefImageID
    % Unit tests for pipeline.last.reference.generateRefImageID (issue #1555):
    % ID_REF = REFID * 2^32 + build time [s since 2020-01-01 UTC].

    tests = functiontests(localfunctions);
end

%% Test Functions

function testKnownValue(testCase)
    % area 238584 built on 2026-12-20 12:00:00 UTC (JD 2461395.0)
    [~, ID] = pipeline.last.reference.generateRefImageID(refImage(238584), 2461395);
    testCase.verifyClass(ID, 'uint64');
    testCase.verifyEqual(ID, uint64(1024710697280064));
end

function testDecode(testCase)
    % the area and the build time are read back, also for the last area of the grid
    RefID = [1 238584 248506];
    [~, ID] = pipeline.last.reference.generateRefImageID(refImage(RefID), 2461395);
    testCase.verifyEqual(double(bitshift(ID, -32)), RefID);
    testCase.verifyEqual(double(bitand(ID, uint64(2^32-1))), repmat(219931200, 1, 3));
end

function testAreasFromSameEpochs(testCase)
    % two areas made from the same epochs, even in the same second, have different IDs
    [~, ID] = pipeline.last.reference.generateRefImageID(refImage([238584 237864]), 2461395);
    testCase.verifyNotEqual(ID(1), ID(2));
end

function testRebuildOfSameArea(testCase)
    % the same area built again from the same epochs has another ID
    [~, ID] = pipeline.last.reference.generateRefImageID(refImage([238584 238584]), 2461395 + [0 1]./86400);
    testCase.verifyEqual(ID(2) - ID(1), uint64(1));
end

function testNoRefID(testCase)
    % an ad hoc sky point has no REFID: 0 is used
    [~, ID] = pipeline.last.reference.generateRefImageID(refImage(NaN), 2461395);
    testCase.verifyEqual(ID, uint64(219931200));
end

function testHeaderKeyword(testCase)
    % the ID is written to ID_REF as text, with no digit lost, and replaces an old value
    AI = refImage(238584);
    AI.HeaderData = replaceVal(AI.HeaderData, 'ID_REF', '1986882527532417642');
    [AI, ID] = pipeline.last.reference.generateRefImageID(AI, 2461395);
    Val = AI.HeaderData.getVal('ID_REF');
    testCase.verifyEqual(sscanf(char(string(Val)), '%lu'), ID);
    testCase.verifyEqual(sum(strcmp(AI.HeaderData.Data(:,1), 'ID_REF')), 1);
end

function testDefaultTimeIsNow(testCase)
    Now = @() posixtime(datetime('now', 'TimeZone','UTC')) - posixtime(datetime(2020,1,1, 'TimeZone','UTC'));
    T1 = Now();
    [~, ID] = pipeline.last.reference.generateRefImageID(refImage(238584));
    T2 = Now();
    T = double(bitand(ID, uint64(2^32-1)));
    testCase.verifyGreaterThanOrEqual(T, T1 - 1);
    testCase.verifyLessThanOrEqual(T, T2 + 1);
end

%% Helpers

function AI = refImage(RefID)
    % small images with the header keywords of a reference; all have the same MIDJD
    AI = AstroImage(repmat({ones(3)}, 1, numel(RefID)));
    for I = 1:numel(RefID)
        AI(I).HeaderData = replaceVal(AI(I).HeaderData, {'IMTYPE','LEVEL','MIDJD'}, {'sci','ref',2460112.29884728});
        if ~isnan(RefID(I))
            AI(I).HeaderData = replaceVal(AI(I).HeaderData, 'REFID', {RefID(I)});
        end
    end
end
