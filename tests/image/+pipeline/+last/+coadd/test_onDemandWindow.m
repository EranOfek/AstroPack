function tests = test_onDemandWindow
    % Unit tests for pipeline.last.coadd.onDemandWindow.
    %
    % A synthetic grid of two cells: the nearest used cell is taken, and the
    % window is its projection shifted by whole pixels, centered on the position.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testNearestUsedCell(testCase)
    % the nearest cell with use=true, by its REFID
    G = testCase.TestData.Grid;
    W = pipeline.last.coadd.onDemandWindow(150.05, 20.05, 1716, 512, 'RefTable',G);
    testCase.verifyEqual(W.GridRefId, 11, 'The nearest cell must be taken.');

    G.use(1) = false;
    W = pipeline.last.coadd.onDemandWindow(150.05, 20.05, 1716, 512, 'RefTable',G);
    testCase.verifyEqual(W.GridRefId, 12, 'A cell not used for references must be skipped.');
end

function testPixelAlignment(testCase)
    % any sky point falls on the cell pixel minus the integer offset
    G  = testCase.TestData.Grid;
    W  = pipeline.last.coadd.onDemandWindow(150.13, 20.21, 2000, 600, 'RefTable',G);
    Cell = AstroWCS.buildSimpleWCS(G.RA(1), G.Dec(1), 'Naxis1',1716, 'Naxis2',1716, 'PA',G.PA(1)./(180./pi), 'PixScale',1.25);
    RA   = [150.0; 150.2; 150.3];
    Dec  = [20.0; 20.1; 20.4];
    [Xc, Yc] = Cell.sky2xy(RA, Dec);
    [Xw, Yw] = W.WCS.sky2xy(RA, Dec);

    testCase.verifyEqual(W.Offset, round(W.Offset), 'The offset must be whole pixels.');
    testCase.verifyEqual([Xw Yw], [Xc Yc] - W.Offset, 'AbsTol',1e-6, 'The window must be on the cell pixel grid.');
end

function testCenteredWindows(testCase)
    % the position is within half a pixel of the central pixel of both windows
    G = testCase.TestData.Grid;
    W = pipeline.last.coadd.onDemandWindow(150.13, 20.21, 2000, 600, 'RefTable',G);

    Center = floor(2000/2) + 1;
    testCase.verifyLessThanOrEqual(abs(W.PosXY - Center), 0.5 + 1e-9, 'The position must be at the central pixel.');
    testCase.verifyEqual(W.OutSec, [Center-300, Center+299, Center-300, Center+299], 'Wrong output section.');
    testCase.verifyEqual(W.OutSec(2)-W.OutSec(1)+1, 600, 'Wrong output size.');
    testCase.verifyError(@() pipeline.last.coadd.onDemandWindow(150.13, 20.21, 600, 2000, 'RefTable',G), ...
                         'pipeline:last:coadd:onDemandWindow:size', 'An output larger than the build window must be an error.');
end

function testRefTableCorners(testCase)
    % the one-row table for buildRefImages: center and corners of the build window
    G = testCase.TestData.Grid;
    W = pipeline.last.coadd.onDemandWindow(150.13, 20.21, 1716, 1716, 'RefTable',G);
    [X, Y] = W.WCS.sky2xy([W.RefTable.RA1; W.RefTable.RA2; W.RefTable.RA3; W.RefTable.RA4], ...
                          [W.RefTable.Dec1; W.RefTable.Dec2; W.RefTable.Dec3; W.RefTable.Dec4]);
    testCase.verifyEqual([X Y], [1716.5 1716.5; 1716.5 0.5; 0.5 0.5; 0.5 1716.5], 'AbsTol',1e-6, 'Wrong corners.');
    testCase.verifyEqual(W.RefTable.PA, G.PA(1), 'The cell PA must be kept.');
end

%% Fixtures

function setupOnce(testCase)
    % two cells 0.6 deg apart, the first rotated by 10 deg
    testCase.TestData.Grid = table([11; 12], [150.0; 150.6], [20.0; 20.0], [10; 0], [true; true], ...
                                   'VariableNames',{'REFID','RA','Dec','PA','use'});
end
