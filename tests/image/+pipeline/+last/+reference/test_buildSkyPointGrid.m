function tests = test_buildSkyPointGrid
    % Unit tests for pipeline.last.reference.buildSkyPointGrid (issue #1560).

    tests = functiontests(localfunctions);
end

%% Test Functions

function testOneRowPerPoint(testCase)
    % the table, the WCS and the names have one element per sky point
    [Grid, WCS, Name] = pipeline.last.reference.buildSkyPointGrid([210.8 10.7 300], [54.3 41.3 -20], [], 1716, 1716, 1.25);
    testCase.verifyEqual(height(Grid), 3, 'One row per point.');
    testCase.verifySize(WCS, [3 1], 'One WCS per point.');
    testCase.verifyEqual(Name, ["1","2","3"], 'The default names are sequential.');
    testCase.verifyEqual(Grid.RA,  [210.8; 10.7; 300], 'RA must be kept.');
    testCase.verifyEqual(Grid.Dec, [54.3; 41.3; -20],  'Dec must be kept.');
end

function testGivenNames(testCase)
    % the names are returned as strings
    [~, ~, Name] = pipeline.last.reference.buildSkyPointGrid([10 20], [0 0], {'a','b'}, 1716, 1716, 1.25);
    testCase.verifyEqual(Name, ["a","b"], 'The given names must be kept.');
end

function testCentreIsAtImageCentre(testCase)
    % the sky point is at the pixel (Naxis+1)/2 (issue #1559)
    [~, WCS] = pipeline.last.reference.buildSkyPointGrid(210.8, 54.3, [], 1716, 1000, 1.25);
    [RA, Dec] = WCS.xy2sky(858.5, 500.5, 'OutUnits','deg');
    testCase.verifyEqual([RA, Dec], [210.8, 54.3], 'AbsTol',1e-8, 'The sky point must be at the image centre.');
end

function testCornersOrderAndSize(testCase)
    % the corners are (+X,+Y), (+X,-Y), (-X,-Y), (-X,+Y) from the centre, at the
    % image edges: their tangent-plane offsets are half the image size
    Naxis1 = 1716;  Naxis2 = 1000;  PixScale = 1.25;
    RA0 = 210.8;    Dec0 = 54.3;
    Grid = pipeline.last.reference.buildSkyPointGrid(RA0, Dec0, [], Naxis1, Naxis2, PixScale);
    RA   = [Grid.RA1, Grid.RA2, Grid.RA3, Grid.RA4];
    Dec  = [Grid.Dec1, Grid.Dec2, Grid.Dec3, Grid.Dec4];
    % gnomonic projection, independent of AstroWCS
    CosC = sind(Dec0).*sind(Dec) + cosd(Dec0).*cosd(Dec).*cosd(RA - RA0);
    Xi   = cosd(Dec).*sind(RA - RA0)./CosC;
    Eta  = (cosd(Dec0).*sind(Dec) - sind(Dec0).*cosd(Dec).*cosd(RA - RA0))./CosC;
    Scale = 180/pi*3600/PixScale;   % [pix/rad]
    testCase.verifyEqual(abs(Xi).*Scale,  Naxis1/2*ones(1,4), 'AbsTol',0.01, 'Half size along X.');
    testCase.verifyEqual(Eta.*Scale, Naxis2/2*[1 -1 -1 1],    'AbsTol',0.01, 'Order and half size along Y.');
    testCase.verifyEqual(sign(Xi), sign(Xi(1))*[1 1 -1 -1], 'Order along X.');
end

function testSizeMismatchIsRejected(testCase)
    % RA, Dec and the names must match element-by-element
    testCase.verifyError(@() pipeline.last.reference.buildSkyPointGrid([1 2], 1, [], 1716, 1716, 1.25), ?MException);
    testCase.verifyError(@() pipeline.last.reference.buildSkyPointGrid([1 2], [1 2], "a", 1716, 1716, 1.25), ?MException);
end
