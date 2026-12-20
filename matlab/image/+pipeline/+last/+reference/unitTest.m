function Result = unitTest
    % Unit tests of the pipeline.last.reference package
    %   Runs the test files of the package in the tests/ folder of AstroPack. They need
    %   neither the DB nor any images: the DB is replaced by a mock object.
    % Input  : null
    % Output : - true if all the tests passed.
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % Example: Result = pipeline.last.reference.unitTest

    % <root>/matlab/image/+pipeline/+last/+reference/unitTest.m -> <root>
    Root = fileparts(mfilename('fullpath'));
    for Ilevel = 1:5
        Root = fileparts(Root);
    end
    TestDir = fullfile(Root, 'tests', 'image', '+pipeline', '+last');
    Files   = [fullfile(TestDir, 'test_buildRefImagesMinEpoch.m'), ...
               fullfile(TestDir, '+reference', ["test_buildRefImagesConfig.m", "test_buildSkyPointGrid.m", "test_mergeCoaddArgs.m"])];

    io.msgStyle(LogLevel.Test, '@start', 'pipeline.last.reference test started');
    Res    = runtests(cellstr(Files));
    Result = ~isempty(Res) && all([Res.Passed]);
    if Result
        io.msgStyle(LogLevel.Test, '@passed', 'pipeline.last.reference test passed');
    else
        io.msgStyle(LogLevel.Test, '@failed', 'pipeline.last.reference test failed');
    end
end
