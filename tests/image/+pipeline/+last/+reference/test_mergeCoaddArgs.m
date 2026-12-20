function tests = test_mergeCoaddArgs
    % Unit tests for pipeline.last.reference.mergeCoaddArgs (issue #1560).

    tests = functiontests(localfunctions);
end

%% Test Functions

function testKeyIsAddedToEmptyList(testCase)
    % without the key in the list, the pair {Key, Extra} is added
    Actual = pipeline.last.reference.mergeCoaddArgs({}, 'coadd_WRobustArgs', {'Niter',0});
    testCase.verifyEqual(Actual, {'coadd_WRobustArgs',{'Niter',0}}, 'The pair must be added.');
end

function testExtraFollowsGivenPairs(testCase)
    % the extra pairs come last, so that they override the same keys
    Actual = pipeline.last.reference.mergeCoaddArgs({'coadd_WRobustArgs',{'Niter',2}}, 'coadd_WRobustArgs', {'Niter',0});
    testCase.verifyEqual(Actual, {'coadd_WRobustArgs',{'Niter',2,'Niter',0}}, 'The extra pairs must be last.');
end

function testOtherKeysAreKept(testCase)
    % the other pairs of the list are not changed
    List   = {'SubBack',true, 'coadd_ProperArgs',{'LowWeight',1}, 'ZP',25};
    Actual = pipeline.last.reference.mergeCoaddArgs(List, 'coadd_ProperArgs', {'LowWeight',0.1});
    testCase.verifyEqual(Actual, {'SubBack',true, 'ZP',25, 'coadd_ProperArgs',{'LowWeight',1,'LowWeight',0.1}}, ...
        'Only the value of the key must change.');
end

function testLastOfRepeatedKeysIsUsed(testCase)
    % of a repeated key only the last value is kept, as procCoadd would do
    List   = {'coadd_WRobustArgs',{'Niter',1}, 'coadd_WRobustArgs',{'Niter',2}};
    Actual = pipeline.last.reference.mergeCoaddArgs(List, 'coadd_WRobustArgs', {'ClearMaskBits',{'Negative'}});
    testCase.verifyEqual(Actual, {'coadd_WRobustArgs',{'Niter',2,'ClearMaskBits',{'Negative'}}}, ...
        'Only the last value of a repeated key must be kept.');
end

function testKeyIsCaseInsensitiveAndMayBeString(testCase)
    % the key is found also as a string and in another case
    Actual = pipeline.last.reference.mergeCoaddArgs({"COADD_wrobustargs",{'Niter',2}}, 'coadd_WRobustArgs', {'A',1});
    testCase.verifyEqual(Actual, {'coadd_WRobustArgs',{'Niter',2,'A',1}}, 'The key must be found.');
end

function testColumnCells(testCase)
    % column cells in the list and in the extra pairs give a row
    Actual = pipeline.last.reference.mergeCoaddArgs({'K',{'A';1}}, 'K', {'B';2});
    testCase.verifyEqual(Actual, {'K',{'A',1,'B',2}}, 'The merged value must be a row.');
end
