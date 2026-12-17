function tests = test_coaddWsigmaclip
    % Unit tests for the weighted mean with sigma clipping:
    % imUtil.image.wmean_sigclip and the 'wsigmaclip' method of imProc.stack.coaddW (issue #1574).

    tests = functiontests(localfunctions);
end

%% Test Functions

function testOutlierIsRejected(testCase)
    % an outlier in one image, also if there are only a few images
    for Nim=[6 20 40]
        Coadd = runCoadd(makeImages(Nim));
        testCase.verifyEqual(double(Coadd.Image(5,5)), 100, 'AbsTol',5./sqrt(Nim-1), sprintf('The outlier was not rejected, %d images.',Nim));
        testCase.verifyEqual(double(Coadd.Exp(5,5)), Nim-1, sprintf('Wrong number of images, %d images.',Nim));
        testCase.verifyEqual(double(Coadd.Var(5,5)), 1./(Nim-1), 'RelTol',1e-6, sprintf('Wrong variance, %d images.',Nim));
    end
end

function testNaNPixel(testCase)
    % a pixel which is NaN in 5 of 20 images has the weight of 15 images
    Coadd = runCoadd(makeImages(20));
    testCase.verifyEqual(double(Coadd.Image(9,9)), 100, 'AbsTol',5./sqrt(15), 'Wrong mean where some images are NaN.');
    testCase.verifyEqual(double(Coadd.Exp(9,9)), 15, 'Wrong number of images where some are NaN.');
    testCase.verifyEqual(double(Coadd.Var(9,9)), 1./15, 'RelTol',1e-6, 'Wrong variance where some images are NaN.');
end

function testGoodPixelsAreKept(testCase)
    % almost no good pixels are rejected
    Coadd     = runCoadd(makeImages(20));
    Good      = true(size(Coadd.Image));
    Good(5,5) = false;
    Good(9,9) = false;
    testCase.verifyGreaterThan(mean(double(Coadd.Exp(Good)))./20, 0.995, 'Too many good pixels were rejected.');
end

function testOutputsOfWmeanSigclip(testCase)
    % the weighted mean, its variance, the mask of good data, and their number
    rng(1);
    Data        = 100 + randn(30,30,20);
    Data(5,5,3) = 10000;
    Data(9,9,7) = NaN;
    Var         = repmat(reshape(1:20,1,1,20), 30, 30);
    [Mean, VarMean, FlagGood, N] = imUtil.image.wmean_sigclip(Data, Var, 3);
    testCase.verifyClass(FlagGood, 'logical', 'The third output must be a mask.');
    testCase.verifySize(FlagGood, size(Data), 'Wrong size of the mask.');
    testCase.verifyFalse(FlagGood(5,5,3) || FlagGood(9,9,7), 'The outlier and the NaN pixel are not good.');
    W         = FlagGood./Var;
    Data(~FlagGood) = 0;
    testCase.verifyEqual(Mean, sum(Data.*W,3)./sum(W,3), 'RelTol',1e-9, 'Wrong weighted mean.');
    testCase.verifyEqual(VarMean, 1./sum(W,3), 'RelTol',1e-9, 'Wrong variance.');
    testCase.verifyEqual(double(N), sum(FlagGood,3), 'Wrong number of good data.');
end

function testListOfRejected(testCase)
    % the third output of mean_sigclip has the data rejected in all the iterations, without the NaN
    rng(1);
    Data        = 100 + randn(30,30,20);
    Data(5,5,3) = 10000;
    Data(6,6,7) = 130;
    Data(9,9,7) = NaN;
    [~,~,IndBad,N] = imUtil.image.mean_sigclip(Data, 3, 'MeanFun',@tools.math.stat.nanmedian, 'StdFun',@imUtil.background.rstd);
    testCase.verifyTrue(all(ismember(sub2ind(size(Data),[5 6],[5 6],[3 7]), IndBad)), 'The outliers are not in the list.');
    testCase.verifyEqual(numel(Data)-1-sum(double(N),'all'), numel(IndBad), 'The list and the number of good data disagree.');
end

%% Helpers

function Coadd = runCoadd(AI)
    % weighted mean with clipping, without the mask
    Coadd = imProc.stack.coaddW(AI, 'StackMethod','wsigmaclip', 'FluxMatch',[], 'SubBack',false, 'AddMask',false, 'AddCoaddN',true);
end

function AI = makeImages(Nim)
    % images of 100 with a noise of 1, an outlier in one image, and a pixel which is NaN in a quarter of them
    rng(1);
    AI = AstroImage([Nim 1]);
    for I=1:1:Nim
        Im = 100 + randn(60);
        if I==3
            Im(5,5) = 10000;
        end
        if I<=Nim./4
            Im(9,9) = NaN;
        end
        AI(I) = AstroImage({Im}, 'Var',{ones(60)}, 'Back',{zeros(60)});
    end
end
