function tests = test_photBackNoMoat
    % Unit tests for the measurement background of the iterative source
    % extraction (issue #1553): 'MeasureBackIm' of find_measure_sources and
    % 'PhotBackNoMoat' of multiIterExtractor.
    tests = functiontests(localfunctions);
end

function testMeasureBackImKeepsDetection(testCase)
    % MeasureBackIm changes the measured background, not the detection

    rng(3);
    Im   = randn(200,200,'single').*3 + 100;
    PSF  = imUtil.kernel2.gauss(1.5, [15 15]);
    Im(93:107,93:107) = Im(93:107,93:107) + 5000.*PSF;
    Args = {'ColCell',{'XPEAK','YPEAK','SN','BACK_IM','FLUX_XYPEAK'}, 'Threshold',10, ...
            'OutType','AstroCatalog', 'BackIm',100.*ones(200,200,'single'), 'VarIm',9.*ones(200,200,'single')};

    Cat  = imUtil.sources.find_measure_sources(Im, Args{:});
    CatM = imUtil.sources.find_measure_sources(Im, Args{:}, 'MeasureBackIm',90.*ones(200,200,'single'));

    testCase.assumeGreaterThan(size(Cat.Catalog,1), 0);
    testCase.verifyEqual(CatM.getCol({'XPEAK','YPEAK','SN_1'}), Cat.getCol({'XPEAK','YPEAK','SN_1'}));
    testCase.verifyEqual(CatM.getCol('BACK_IM'), Cat.getCol('BACK_IM') - 10, 'AbsTol',1e-3);
    testCase.verifyEqual(CatM.getCol('FLUX_XYPEAK'), Cat.getCol('FLUX_XYPEAK') + 10, 'AbsTol',1e-3);
end

function testNeighborsOfBrightStars(testCase)
    % stars 7 pix from 15 times brighter ones: correct aperture flux with
    % PhotBackNoMoat=true, negative with the default

    [AI, XN, YN, FluxN] = makePairs();
    Args = {'Gain',1, 'Threshold',[500 50 5], 'AperRadius',[3 5 6 7], 'Annulus',[10 12], 'AddSkyCoo',false, 'AddBackNoise',false};

    CatDef = run(AI, Args);
    CatOff = run(AI, [Args, {'PhotBackNoMoat',false}]);
    CatOn  = run(AI, [Args, {'PhotBackNoMoat',true}]);

    % the default is off
    testCase.verifyEqual(CatDef.Catalog, CatOff.Catalog);

    % the sources of the first iteration do not change
    It1Off = CatOff.Catalog(CatOff.getCol('MITER')==1,:);
    It1On  = CatOn.Catalog(CatOn.getCol('MITER')==1,:);
    testCase.assumeGreaterThan(size(It1Off,1), 0);
    testCase.verifyEqual(It1On, It1Off);

    FluxOff = fluxAt(CatOff, XN, YN);
    FluxOn  = fluxAt(CatOn,  XN, YN);
    testCase.assumeGreaterThan(sum(isfinite(FluxOff) & isfinite(FluxOn)), 5);
    testCase.verifyLessThan(median(FluxOff,'omitnan'), 0);
    testCase.verifyEqual(median(FluxOn,'omitnan'), FluxN, 'RelTol',0.1);
end

function Cat = run(AI, Args)
    % run the extractor on a copy
    A   = AI.copy;
    A   = imProc.sources.multiIterExtractor(A, Args{:});
    Cat = A.CatData;
end

function Flux = fluxAt(Cat, X, Y)
    % FLUX_APER_3 of the catalog source within 1 pix of each position
    XY   = Cat.getCol({'X','Y'});
    F    = Cat.getCol('FLUX_APER_3');
    Flux = nan(numel(X),1);
    for I=1:1:numel(X)
        [D, Ind] = min(hypot(XY(:,1)-X(I), XY(:,2)-Y(I)));
        if D<1
            Flux(I) = F(Ind);
        end
    end
end

function [AI, XN, YN, FluxN] = makePairs()
    % image of bright stars, each with a 15 times fainter star 7 pix away
    rng(5);
    Size   = 600;
    FluxB  = 1.5e5;
    FluxN  = 1e4;
    Var0   = 25;
    PSF    = single(imUtil.kernel2.gauss(1.5, [25 25]));
    [Xb, Yb] = meshgrid(60:80:540, 60:80:540);
    Xb     = Xb(:);
    Yb     = Yb(:);
    XN     = Xb + 7;
    YN     = Yb;
    Im     = zeros(Size, Size, 'single');
    for I=1:1:numel(Xb)
        Im(Yb(I)+(-12:12), Xb(I)+(-12:12)) = Im(Yb(I)+(-12:12), Xb(I)+(-12:12)) + FluxB.*PSF;
        Im(YN(I)+(-12:12), XN(I)+(-12:12)) = Im(YN(I)+(-12:12), XN(I)+(-12:12)) + FluxN.*PSF;
    end
    Im     = Im + sqrt(Im + Var0).*randn(Size, Size, 'single');
    AI     = AstroImage({Im});
    AI.Back = zeros(Size, Size, 'single');
    AI.Var  = Var0.*ones(Size, Size, 'single');
    AI.PSFData.Data = PSF;
end
