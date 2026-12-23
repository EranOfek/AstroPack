function tests = test_brightAnnulus
    % Unit tests for 'BrightAnnulusFlux' of multiIterExtractor and
    % PSFMethod 'wmeanclip' of stitchCrops (issue #1514).
    % Author : Dana Kovaleva (Dec 2026)
    tests = functiontests(localfunctions);
end

function testBrightAnnulus(testCase)
    % stars with wide wings: only the bright ones change, towards the true flux

    [AI, X, Y, Flux] = makeStars();
    Args = {'Gain',1, 'Threshold',[500 50 5], 'AperRadius',[3 5 6 7], 'Annulus',[10 12], 'AddSkyCoo',false, 'AddBackNoise',false};
    CatDef = run(AI, Args);
    CatOff = run(AI, [Args, {'BrightAnnulusFlux',Inf}]);
    CatOn  = run(AI, [Args, {'BrightAnnulusFlux',3e5, 'BrightAnnulus',[30 35]}]);
    testCase.verifyEqual(CatDef.Catalog, CatOff.Catalog);
    testCase.verifyEqual(size(CatOn.Catalog), size(CatOff.Catalog));

    Cols   = {'BACK_ANNULUS','FLUX_APER_1','FLUX_APER_2','FLUX_APER_3','FLUX_APER_4', ...
              'FLUXERR_APER_1','FLUXERR_APER_2','FLUXERR_APER_3','FLUXERR_APER_4'};
    Bright = CatOff.getCol('FLUX_APER_4') > 3e5;
    testCase.assumeGreaterThan(sum(Bright), 3);
    testCase.assumeGreaterThan(sum(~Bright), 3);
    % the faint sources and all the other columns do not change
    testCase.verifyEqual(CatOn.Catalog(~Bright,:), CatOff.Catalog(~Bright,:));
    Other  = CatOff.ColNames(~contains(CatOff.ColNames, {'APER','BACK_ANNULUS'}));
    testCase.verifyEqual(CatOn.getCol(Other), CatOff.getCol(Other));
    testCase.verifyTrue(all(isfinite(CatOn.Catalog(Bright, CatOn.colname2ind(Cols))), 'all'));
    testCase.verifyLessThan(CatOn.Catalog(Bright, CatOn.colname2ind('BACK_ANNULUS')), CatOff.Catalog(Bright, CatOff.colname2ind('BACK_ANNULUS')));

    % true flux in 7 pix
    XY  = CatOn.getCol({'X1','Y1'});
    On  = CatOn.getCol('FLUX_APER_4');
    Off = CatOff.getCol('FLUX_APER_4');
    for I = find(Bright).'
        [D, K] = min(hypot(X-XY(I,1), Y-XY(I,2)));
        testCase.assumeLessThan(D, 1);
        testCase.verifyLessThan(abs(On(I)-Flux(K)), 0.3.*abs(Off(I)-Flux(K)));
    end
end

function testWmeanClip(testCase)
    % a crop with a flat, broad PSF is left out; crops with equally wide PSFs are kept
    rng(1);
    SI  = imProc.image.image2subimages(AstroImage({rand(200,200)}), [], 'Nxy',[2 2], 'OverlapXY',[10 10]);
    Ncr = numel(SI);
    for I = 1:Ncr
        XY = 5 + rand(20,2).*80;
        SI(I).CatData = AstroCatalog({[XY XY XY XY./100]}, 'ColNames',{'XPEAK','YPEAK','X1','Y1','X','Y','RA','Dec'});
        P  = single(imUtil.kernel2.gauss([2 2 0], [25 25]));
        SI(I).PSFData.DataPSF = P./sum(P,'all');
        SI(I).PSFData.Nstars  = 10;
    end
    Good = SI(1).PSFData.DataPSF;
    Rkey = {'RecoverKeysFromProjName',{}};
    Same = imProc.stack.stitchCrops(SI, 'PSFMethod','wmeanclip', Rkey{:});
    testCase.verifyEqual(Same.PSFData.Nstars, 10.*Ncr);

    Bad  = SI.copy;
    Bad(2).PSFData.DataPSF = 0.3.*Good + 0.7.*ones(25,25,'single')./625;
    Mean = imProc.stack.stitchCrops(Bad, 'PSFMethod','wmean', Rkey{:});
    Clip = imProc.stack.stitchCrops(Bad, 'PSFMethod','wmeanclip', Rkey{:});
    testCase.verifyEqual(Clip.PSFData.DataPSF, Good, 'AbsTol',single(1e-6));
    testCase.verifyEqual(Clip.PSFData.Nstars, 10.*(Ncr-1));
    testCase.verifyGreaterThan(max(abs(Mean.PSFData.DataPSF-Good),[],'all'), 1e-3);
    testCase.verifyEqual(Clip.Image, Mean.Image);   % the pixels do not depend on the PSF method

    % an epoch with the same broad PSF everywhere keeps all the crops
    for I = 1:Ncr
        Bad(I).PSFData.DataPSF = Bad(2).PSFData.DataPSF;
    end
    Wide = imProc.stack.stitchCrops(Bad, 'PSFMethod','wmeanclip', Rkey{:});
    testCase.verifyEqual(Wide.PSFData.Nstars, 10.*Ncr);
end

function Cat = run(AI, Args)
    % run the extractor on a copy
    Cat = imProc.sources.multiIterExtractor(AI.copy, Args{:}).CatData;
end

function [AI, X, Y, Flux7] = makeStars()
    % bright and faint stars with wings beyond the 10-12 pix annulus; Flux7 is the flux within 7 pix
    rng(5);
    Size    = 700;
    [X, Y]  = meshgrid(100:125:600, 100:125:600);
    X = X(:); Y = Y(:);
    Total   = repmat([1e6; 2e4], ceil(numel(X)./2), 1);
    Total   = Total(1:numel(X));
    [MX,MY] = meshgrid(-60:60, -60:60);
    R2      = MX.^2 + MY.^2;
    P       = (1 + R2./6).^(-1.6);
    P       = P./sum(P,'all');
    Im      = zeros(Size, Size);
    for I = 1:numel(X)
        Im(Y(I)+(-60:60), X(I)+(-60:60)) = Im(Y(I)+(-60:60), X(I)+(-60:60)) + Total(I).*P;
    end
    Flux7   = Total.*sum(P(R2<=49));
    Im      = single(Im + sqrt(Im + 25).*randn(Size));
    AI      = AstroImage({Im});
    AI.Back = zeros(Size, Size, 'single');
    AI.Var  = 25.*ones(Size, Size, 'single');
    Stamp   = single(P(49:73, 49:73));
    AI.PSFData.Data = Stamp./sum(Stamp,'all');
end
