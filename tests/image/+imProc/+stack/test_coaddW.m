function tests = test_coaddW
    % Unit tests for the 'wmean' method of imProc.stack.coaddW (issue #1571).

    tests = functiontests(localfunctions);
end

%% Test Functions

function testNumberOfImages(testCase)
    % the number of images per pixel, in Exp and in the header
    AI    = makeImages;
    Coadd = runCoadd(AI, 'FluxMatch',ones(4,1));
    Expected      = 4.*ones(6,7);
    Expected(2,3) = 3;
    Expected(5,5) = 3;
    testCase.verifyEqual(double(Coadd.Exp), Expected, 'Wrong number of images per pixel.');
    testCase.verifyEqual(Coadd.HeaderData.getVal('AVNCOADD'), mean(Expected,'all'), 'AbsTol',1e-6, 'Wrong AVNCOADD.');
    testCase.verifyEqual(Coadd.HeaderData.getVal('MINCOADD'), 3, 'Wrong MINCOADD.');
end

function testWeightedMean(testCase)
    % weights of 1, 1/2, 1/3, 1/4; a pixel with NaN in the image or in the variance has no weight
    Coadd = runCoadd(makeImages, 'FluxMatch',ones(4,1));
    W     = 1./(1:4);
    testCase.verifyEqual(double(Coadd.Image(1,1)), 4./sum(W), 'RelTol',1e-6, 'Wrong weighted mean.');
    testCase.verifyEqual(double(Coadd.Var(1,1)), 1./sum(W), 'RelTol',1e-6, 'Wrong variance.');
    testCase.verifyEqual(double(Coadd.Image(2,3)), 3./sum(W(1:3)), 'RelTol',1e-6, 'Wrong mean where one image is NaN.');
    testCase.verifyEqual(double(Coadd.Var(2,3)), 1./sum(W(1:3)), 'RelTol',1e-6, 'Wrong variance where one image is NaN.');
    testCase.verifyEqual(double(Coadd.Image(5,5)), 3./sum(W(2:4)), 'RelTol',1e-6, 'Wrong mean where one variance is NaN.');
end

function testNoDataPixel(testCase)
    % a pixel which is NaN in all the images has no value
    AI = makeImages;
    for I=1:1:numel(AI)
        AI(I).Image(4,4) = NaN;
    end
    Coadd = runCoadd(AI, 'FluxMatch',ones(4,1));
    testCase.verifyTrue(isnan(Coadd.Image(4,4)), 'A pixel without data must be NaN.');
    testCase.verifyEqual(double(Coadd.Exp(4,4)), 0, 'A pixel without data must have no images.');
end

function testNoFluxMatch(testCase)
    % an empty FluxMatch is the same as factors of 1
    A = runCoadd(makeImages, 'FluxMatch',[]);
    B = runCoadd(makeImages, 'FluxMatch',ones(4,1));
    testCase.verifyEqual(A.Image, B.Image, 'Different coadds.');
    testCase.verifyEqual(A.Var, B.Var, 'Different variances.');
end

%% Helpers

function Coadd = runCoadd(AI, varargin)
    % weighted mean without the mask
    Coadd = imProc.stack.coaddW(AI, 'StackMethod','wmean', 'AddMask',false, 'AddCoaddN',true, varargin{:});
end

function AI = makeImages
    % 4 images with values and variances of 1..4, NaN in one image and in one variance
    AI = AstroImage([4 1]);
    for I=1:1:4
        AI(I) = AstroImage({I.*ones(6,7)}, 'Var',{I.*ones(6,7)}, 'Back',{zeros(6,7)});
        AI(I).HeaderData.Data = {'EXPTIME',20,''; 'JD',2461000+I,''};
    end
    AI(4).Image(2,3) = NaN;
    AI(1).Var(5,5)   = NaN;
end
