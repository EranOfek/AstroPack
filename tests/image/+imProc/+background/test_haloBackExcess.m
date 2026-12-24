function tests = test_haloBackExcess
    % Unit tests for the bright-star halos counted twice in the background
    % (issue #1578): imProc.background.haloBackExcess and 'BS_ReMeasureBack'
    % of imProc.sources.multiIterExtractor.
    tests = functiontests(localfunctions);
end

%% Test Functions

function testNoHaloNoExcess(testCase)
    % without halos there is nothing to subtract
    rng(1);
    Im     = randn(400, 400, 'single') + 10;
    Excess = imProc.background.haloBackExcess(Im, zeros(400, 400, 'single'));
    testCase.verifyEqual(Excess, zeros(400, 400, 'single'));
end

function testSmoothHaloIsFound(testCase)
    % a halo without structure is fully contained in the background map
    rng(1);
    Halo   = 5.*ones(400, 400, 'single');
    Im     = randn(400, 400, 'single') + 10 + Halo;
    Im(1:20,1:20) = NaN;
    Excess = imProc.background.haloBackExcess(Im, Halo);
    testCase.verifyEqual(median(Excess,'all'), single(5), 'AbsTol',0.02);
end

function testSizeMismatch(testCase)
    % the model must have the size of the image
    testCase.verifyError(@() imProc.background.haloBackExcess(ones(10,10), ones(5,5)), ...
        'imProc:background:haloBackExcess:size');
end

function testExtractorCountsHaloOnce(testCase)
    % extractor on stars with wide halos: with BS_ReMeasureBack=true the
    % background far from the stars is near the true one, and more faint
    % stars are found
    [AI, True, Xf, Yf] = makeHalos();
    Args = {'Gain',1000, 'Threshold',[500 50 5], 'AperRadius',[3 5 6 7], 'Annulus',[10 12], 'AddSkyCoo',false, ...
            'IsBackSub',true, 'AddExtraVar',false, 'UpdateHeaderDataBkgVar',false};

    [CatDef] = run(AI, Args);
    [CatOff] = run(AI, [Args, {'BS_ReMeasureBack',false}]);
    [CatOn]  = run(AI, [Args, {'BS_ReMeasureBack',true}]);

    % the default is off
    testCase.verifyEqual(CatDef.Catalog, CatOff.Catalog);

    % the background at the faint stars [noise units]
    ErrOff = backError(CatOff, True, Xf, Yf);
    ErrOn  = backError(CatOn,  True, Xf, Yf);
    testCase.assumeGreaterThan(sum(isfinite(ErrOff)), 10);
    testCase.verifyGreaterThan(median(ErrOff,'omitnan'), 0.3);
    testCase.verifyLessThan(abs(median(ErrOn,'omitnan')), 0.1);

    % the number of faint stars found
    testCase.verifyGreaterThan(sum(isfinite(ErrOn)), sum(isfinite(ErrOff)));
end

%% Helpers

function Cat = run(AI, Args)
    % run the extractor on a copy, return its catalog
    A   = AI.copy;
    A   = imProc.sources.multiIterExtractor(A, Args{:});
    Cat = A.CatData;
end

function Err = backError(Cat, True, X, Y)
    % BACK_IM minus the true background at the given stars, NaN where not found
    XY  = Cat.getCol({'X','Y'});
    B   = Cat.getCol('BACK_IM');
    Err = nan(numel(X), 1);
    for I=1:1:numel(X)
        [D, Ind] = min(hypot(XY(:,1)-X(I), XY(:,2)-Y(I)));
        if D<1.5
            Err(I) = B(Ind) - True(Y(I), X(I));
        end
    end
end

function [AI, Halos, Xf, Yf] = makeHalos()
    % image with unit noise: bright stars with the wide halo profile of the
    % extractor, and faint stars far from them
    rng(7);
    Size = 1000;
    PSF  = single(imUtil.kernel2.gauss(1.5, [25 25]));
    Prof = @(R) 10.^polyval([0.57111 -4.1984 4.7473], log10(max(R,1)));

    % halos of the bright stars, beyond 9 pix from the star
    [Xb, Yb] = meshgrid([200 500 800], [200 500 800]);
    [X, Y]   = meshgrid(1:Size, 1:Size);
    Halos    = zeros(Size, Size);
    Im       = zeros(Size, Size);
    for I=1:1:numel(Xb)
        R     = hypot(X-Xb(I), Y-Yb(I));
        Halos = Halos + 6.*Prof(R).*(R>9);
        Im(Yb(I)+(-12:12), Xb(I)+(-12:12)) = Im(Yb(I)+(-12:12), Xb(I)+(-12:12)) + 1e5.*PSF;
    end

    % faint stars, S/N of about 8, between the bright ones
    [Xf, Yf] = meshgrid(80:45:950, 80:45:950);
    Far      = min(hypot(Xf(:)-Xb(:).', Yf(:)-Yb(:).'), [], 2) > 90;
    Xf       = Xf(Far);
    Yf       = Yf(Far);
    FluxF    = 8./sqrt(sum(PSF(:).^2));
    for I=1:1:numel(Xf)
        Im(Yf(I)+(-12:12), Xf(I)+(-12:12)) = Im(Yf(I)+(-12:12), Xf(I)+(-12:12)) + FluxF.*PSF;
    end

    % the background map is measured with the halos in the image, as in a reference
    AI = AstroImage({single(Im + Halos + randn(Size))});
    AI = imProc.background.backVar(AI, 'Method','backBertinLowerRMS', 'MethodArgs',{}, 'ReCalc',true);
    AI.VarData.Data  = ones(Size, Size, 'single');
    AI.PSFData.Data  = PSF;
end
