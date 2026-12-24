function tests = test_psfNoiseFactor
    % Unit tests for imUtil.sources.psfNoiseFactor and for the option
    % CleanSNRealNoise of imProc.sources.multiIterExtractor (issue #1578).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: runtests('tests/image/+imUtil/+sources/test_psfNoiseFactor.m')
    tests = functiontests(localfunctions);
end

function testWhiteNoise(testCase)
    % independent pixels: only the noise of the background ring is added, also with a variance map
    rng(1);
    Var    = repmat(linspace(1,9,800), 800, 1);
    Factor = imUtil.sources.psfNoiseFactor(randn(800,800).*sqrt(Var), Var, makePSF(), zeros(0,2), []);
    testCase.verifyEqual(Factor, expectedFactor(1), 'RelTol',0.03);
    testCase.verifyLessThan(expectedFactor(1), 1.1);
end

function testCorrelatedNoise(testCase)
    % correlated pixels: the expected ratio is the scatter of the filtered noise
    Expected = expectedFactor(noiseKernel());
    Factor   = imUtil.sources.psfNoiseFactor(correlatedNoise(2), 1, makePSF(), zeros(0,2), []);
    testCase.verifyGreaterThan(Expected, 1.4);
    testCase.verifyEqual(Factor, Expected, 'RelTol',0.05);
end

function testDenseField(testCase)
    % many stars change the result only a little if they are in the list; the
    % stars in the background ring add to the scatter
    [Image, XY, SN] = addStars(correlatedNoise(3), 3000, 5);
    Factor = imUtil.sources.psfNoiseFactor(Image, 1, makePSF(), XY, SN);
    testCase.verifyEqual(Factor, expectedFactor(noiseKernel()), 'RelTol',0.15);
end

function testNoFreePixels(testCase)
    % no estimate if all the pixels are masked
    [X, Y] = meshgrid(1:4:200, 1:4:200);
    Factor = imUtil.sources.psfNoiseFactor(randn(200,200), 1, makePSF(), [X(:) Y(:)], 50.*ones(numel(X),1));
    testCase.verifyTrue(isnan(Factor));
end

function testExtractorLimit(testCase)
    % with the option the noise peaks are removed and the stars are kept
    [Image, XY] = addStars(correlatedNoise(4), 200, 12);
    Off = extract(Image, false);
    On  = extract(Image, true);
    [FalseOff, StarsOff] = countSources(Off, XY);
    [FalseOn,  StarsOn]  = countSources(On, XY);
    testCase.verifyGreaterThan(FalseOff, 100);
    testCase.verifyLessThan(FalseOn, 0.1.*FalseOff);
    testCase.verifyGreaterThan(StarsOn, 0.97.*StarsOff);

    % the limit is in the header, and the S/N of the sources is not changed
    Limit = On.HeaderData.getVal('SNLIMIT');
    testCase.verifyEqual(On.HeaderData.getVal('SNFACTOR'), Limit./4, 'RelTol',1e-6);
    SNOff = Off.CatData.getCol('SN');
    testCase.verifyEqual(sort(On.CatData.getCol('SN')), sort(SNOff(SNOff>Limit)));
    testCase.verifyTrue(isnan(Off.HeaderData.getVal('SNLIMIT')));
end

function PSF = makePSF()
    % A Gaussian PSF stamp with a FWHM of 2.6 pix, as in the references
    PSF = imUtil.kernel2.gauss([1.1 1.1 0], [25 25]);
end

function Kernel = noiseKernel()
    % The kernel which correlates the noise of neighboring pixels, normalized to keep the variance
    Kernel = imUtil.kernel2.gauss([0.5 0.5 0], [7 7]);
    Kernel = Kernel./sqrt(sum(Kernel(:).^2));
end

function Noise = correlatedNoise(Seed)
    % Noise with a variance of 1, correlated between neighboring pixels
    % Input  : - Seed of the random numbers.
    % Output : - A matrix of 800 by 800 pixels.
    rng(Seed);
    Noise = conv2(randn(806,806), noiseKernel(), 'valid');
end

function Factor = expectedFactor(Kernel)
    % Noise of a PSF flux with a ring background, relative to the one assumed for independent pixels
    % Input  : - The kernel which correlates the noise (1 for independent pixels).
    % Output : - The expected ratio.
    PSF    = makePSF();
    [X, Y] = meshgrid(-12:12, -12:12);
    R      = hypot(X, Y);
    Weight = PSF.*(R<=3);
    Ring   = double(R>=10 & R<=12);
    Total  = conv2(Weight - sum(Weight(:)).*Ring./sum(Ring(:)), Kernel);
    Factor = sqrt(sum(Total(:).^2)./sum(Weight(:).^2));
end

function [Image, XY, SN] = addStars(Image, Nstar, MinSN)
    % Add stars with an assumed S/N between MinSN and 20 to an image, most of them faint
    % Input  : - The image.
    %          - Number of stars.
    %          - The lowest S/N, MinSN.
    % Output : - The image, the positions and the S/N of the stars.
    PSF   = makePSF();
    XY    = round(30 + rand(Nstar,2).*(size(Image,1)-60));
    SN    = 1./(1./20 + rand(Nstar,1).*(1./MinSN - 1./20));
    Flux  = SN./sqrt(sum(PSF(:).^2));
    Stars = accumarray(XY(:,[2 1]), Flux, size(Image));
    Image = Image + conv2(Stars, PSF, 'same');
end

function Result = extract(Image, UseOption)
    % Run the extractor on an image with a background of 0 and a variance of 1
    % Input  : - The image.
    %          - Value of CleanSNRealNoise.
    % Output : - An AstroImage with the catalog.
    AI                   = AstroImage({single(Image)});
    AI.BackData.Image    = zeros(size(Image), 'single');
    AI.VarData.Image     = ones(size(Image), 'single');
    AI.PSFData.Data      = makePSF();
    Result = imProc.sources.multiIterExtractor(AI, 'Threshold',[50 4], 'CleanSNRealNoise',UseOption, ...
                    'FlagCR',false, 'AddSkyCoo',false, 'AddBackNoise',false, 'Gain',1000);
end

function [Nfalse, Nstar] = countSources(Result, XY)
    % Number of false sources and of found stars
    % Input  : - An AstroImage with a catalog.
    %          - The positions of the stars.
    % Output : - Number of sources more than 5 pix from any star.
    %          - Number of stars with a source within 2 pix.
    Pos       = Result.CatData.getColMulti({'X1','Y1'});
    [~, Dist] = knnsearch(XY, Pos);
    Nfalse    = sum(Dist>5);
    [~, Dist] = knnsearch(Pos, XY);
    Nstar     = sum(Dist<=2);
end
