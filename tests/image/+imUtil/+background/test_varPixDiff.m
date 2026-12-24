function tests = test_varPixDiff
    % Unit tests for imUtil.background.varPixDiff (issue #1579).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: runtests('tests/image/+imUtil/+background/test_varPixDiff.m')
    tests = functiontests(localfunctions);
end

function testNoiseOfEachImage(testCase)
    % one variance per image, in a column, also with NaN pixels
    rng(1);
    Cube = cat(3, 2.*randn(500,500), 5.*randn(500,500));
    Cube(1:50,:,1) = NaN;
    Var = imUtil.background.varPixDiff(Cube);
    testCase.verifySize(Var, [2 1]);
    testCase.verifyEqual(Var, [4; 25], 'RelTol',0.03);
end

function testSmoothLightIsNotNoise(testCase)
    % a gradient much larger than the noise over the image changes nothing
    rng(2);
    [X,~] = meshgrid(1:500, 1:500);
    Var   = imUtil.background.varPixDiff(randn(500,500) + 0.5.*X);
    testCase.verifyEqual(Var, 1, 'RelTol',0.03);
end

function testNoValidPixels(testCase)
    % no estimate is possible, and the class is kept
    Var = imUtil.background.varPixDiff(nan(50,50,'single'));
    testCase.verifyTrue(isnan(Var));
    testCase.verifyClass(Var, 'single');
end
