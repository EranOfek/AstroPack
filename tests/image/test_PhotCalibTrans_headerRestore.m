function tests = test_PhotCalibTrans_headerRestore
    % Unit tests for restoring a calibration from its header
    % (photCalibTransFromHeader). The header carries the parameter values,
    % fit flags, Tran2D coefficients and aperture-correction surfaces, but
    % not the parameter names or the global parameter mapping; these are
    % rebuilt by PhotCalibTrans.restoreParamMapping. A restored calibration
    % must give the same global parameter list, zero point and exposure
    % magnitudes (applyPhotCalibShifts) as the calibration it was written
    % from.
    % Author : D. Kovaleva (Dec 2026)
    % Example: runtests('tests/image/test_PhotCalibTrans_headerRestore.m')
    tests = functiontests(localfunctions);
end

%% Setup

function setupOnce(TestCase)
    % The coadd header: the image keywords the restore also reads
    % (exposure, number of coadded frames, image section, conditions)
    % plus the PT_*/APC* block written by photCalibTransToHeader.
    PC = localFittedPC();
    H  = AstroHeader;
    H.insertKey({'EXPTIME', PC.ExpTime, ''; 'NCOADD', PC.NCoadd, ''; ...
                 'CCDSEC', sprintf('[%d %d %d %d]', PC.CCDSEC), ''; ...
                 'AIRMASS', PC.AirMass, ''; 'MNTTEMP', PC.Temp, ''; ...
                 'PRESSURE', PC.Pressure, ''});
    H  = PC.photCalibTransToHeader(H);
    TestCase.TestData.PC = PC;
    TestCase.TestData.PR = PhotCalibTrans().photCalibTransFromHeader(H);
end

%% Test Functions

function testGlobalParameterList(TestCase)
    A = TestCase.TestData.PC.TransModel.getAllFunPar();
    B = TestCase.TestData.PR.TransModel.getAllFunPar();
    verifyEqual(TestCase, B.Name, A.Name, 'Parameter names differ.');
    verifyEqual(TestCase, B.Val, A.Val, 'AbsTol', 1e-12, 'Parameter values differ.');
    verifyEqual(TestCase, B.FitPar, A.FitPar, 'Fit flags differ.');
    verifyEqual(TestCase, B.Min, A.Min, 'Lower bounds differ.');
    verifyEqual(TestCase, B.Max, A.Max, 'Upper bounds differ.');
end

function testSharedParameterHasOneIndex(TestCase)
    % ZenithAngle_deg enters several atmospheric functions: one global index.
    M = TestCase.TestData.PR.TransModel;
    Idx = [];
    for Ifun = 1:numel(M.Funs)
        Is = strcmp({M.Funs(Ifun).ArgNames.Description}, 'ZenithAngle_deg');
        Idx = [Idx, M.Funs(Ifun).ArgMapping(Is)]; %#ok<AGROW>
    end
    verifyGreaterThan(TestCase, numel(Idx), 1, 'ZenithAngle_deg should enter several functions.');
    verifyEqual(TestCase, numel(unique(Idx)), 1, 'A shared parameter must map to one global index.');
end

function testFunctionNames(TestCase)
    verifyEqual(TestCase, {TestCase.TestData.PR.TransModel.Funs.Desc}, ...
                          {TestCase.TestData.PC.TransModel.Funs.Desc}, 'Function names differ.');
end

function testZeroPoint(TestCase)
    PC = TestCase.TestData.PC;
    PR = TestCase.TestData.PR;
    verifyEqual(TestCase, PR.evaluateZP(), PC.evaluateZP(), 'AbsTol', 1e-9, 'Zero point at the center differs.');
    % Per-source zenith angles go through the global parameter list.
    ZA = [30; 45; 60];
    verifyEqual(TestCase, PR.evaluateZP('PerSourceZenithAngles', ZA), ...
                          PC.evaluateZP('PerSourceZenithAngles', ZA), 'AbsTol', 1e-9, 'Per-source zero points differ.');
end

function testExposureMagnitudes(TestCase)
    % The restored calibration applied to an exposure catalog gives the same
    % magnitudes as the original, including the position-dependent
    % aperture correction (the default 'auto' mode).
    PC  = TestCase.TestData.PC;
    PR  = TestCase.TestData.PR;
    Cat = localExposureCat();
    MagCols = {'MAG_AB_APER_1', 'MAG_AB_APER_3', 'MAG_AB_PSF'};
    MC = localApply(PC, Cat, 'auto', MagCols);
    MR = localApply(PR, Cat, 'auto', MagCols);
    verifyTrue(TestCase, all(isfinite(MC(:))), 'Original magnitudes must be finite.');
    verifyEqual(TestCase, MR, MC, 'AbsTol', 1e-9, 'Exposure magnitudes from the restored calibration differ.');
end

function testExposureCorrectionIsTheSurface(TestCase)
    % In 'auto' mode an exposure source gets the coadd's surface at its
    % position instead of the scalar median; the reference aperture is
    % not corrected.
    PC  = TestCase.TestData.PC;
    Cat = localExposureCat();
    MagCols = {'MAG_AB_APER_1', 'MAG_AB_PSF', 'MAG_AB_APER_3'};
    MA = localApply(PC, Cat, 'auto',   MagCols);
    MS = localApply(PC, Cat, 'scalar', MagCols);
    X = Cat.getCol('X'); Y = Cat.getCol('Y');
    for Iap = 1:2
        Surf = PhotCalibTrans.evalAperPos(PC.AperCorrPositional{Iap}.Par, X, Y, PC.CCDSEC);
        verifyEqual(TestCase, MA(:,Iap) - MS(:,Iap), Surf(:) - PC.AperCorr(Iap), 'AbsTol', 1e-9, ...
            sprintf('%s: auto - scalar should be surface - median.', MagCols{Iap}));
    end
    verifyEqual(TestCase, MA(:,3), MS(:,3), 'AbsTol', 1e-12, 'Reference aperture must not change.');
end

function testScalarModeUsesCenterValue(TestCase)
    % The header does not carry the scalar median aperture correction; the
    % restored scalar is the surface value at the center (APC0). In
    % 'scalar' mode the restored MAG_APER_1 and MAG_PSF differ from the
    % original by exactly APC0 - median of their aperture.
    PC  = TestCase.TestData.PC;
    PR  = TestCase.TestData.PR;
    Cat = localExposureCat();
    MagCols = {'MAG_AB_APER_1', 'MAG_AB_PSF'};
    MC = localApply(PC, Cat, 'scalar', MagCols);
    MR = localApply(PR, Cat, 'scalar', MagCols);
    for Iap = 1:2
        Expected = PC.AperCorrPositional{Iap}.Par(1) - PC.AperCorr(Iap);
        verifyEqual(TestCase, MR(:,Iap) - MC(:,Iap), repmat(Expected, size(MC,1), 1), 'AbsTol', 1e-9, ...
            sprintf('%s offset should be APC0 - median.', MagCols{Iap}));
    end
end

function testFluxModeColumnNames(TestCase)
    % calcAperCorr's flux mode keys the corrections by FLUX_* names; they
    % must correct the matching MAG columns exactly as the mag-mode names.
    PC  = TestCase.TestData.PC;
    PF  = localFittedPC();
    PF.AperCorrColNames = {'FLUX_APER_1', 'FLUX_PSF'};
    Cat = localExposureCat();
    MagCols = {'MAG_AB_APER_1', 'MAG_AB_PSF'};
    for Mode = {'auto', 'scalar'}
        verifyEqual(TestCase, localApply(PF, Cat, Mode{1}, [MagCols, {'FLUX_APER_1'}]), ...
                              localApply(PC, Cat, Mode{1}, [MagCols, {'FLUX_APER_1'}]), 'AbsTol', 1e-12, ...
            sprintf('Flux-mode names must give the mag-mode result (%s); fluxes unchanged.', Mode{1}));
    end
end

%% Helpers

function PC = localFittedPC()
    % A calibration with the structure calibrate builds (DefaultLASTFunList,
    % cheby1_4_xt Tran2D, positional aperture corrections) and fixed values.
    FC = imUtil.calib.predefSeqCompositeFun();
    PC = PhotCalibTrans('AirMass', 1.3, 'ExpTime', 400, 'NCoadd', 20);
    PC.CCDSEC = [1 1716 1 1716];
    PC.TransModel = tools.math.fun.CompositeFun.model(FC.DefaultLASTFunList, ...
        'UseTran2D', true, 'Tran2DType', 'cheby1_4_xt');
    T = PC.TransModel.Tran2DObj;
    T.ParNX = [858.5 857.5];
    T.ParNY = [858.5 857.5];
    T.ParX  = 0.002 * (1:numel(T.ParX));
    T.ParY  = zeros(size(T.ParX));
    % As after a fit; the number of calibrators goes to PT_NCALI.
    PC.CalFound   = true;
    PC.FitResults = struct('NCalUsed', 25);
    PC = PC.evaluatePhotZP();
    % Aperture corrections: APER_1 and PSF with a surface; the scalar
    % median differs from the center value APC0.
    PC.AperCorrColNames   = {'MAG_AB_APER_1', 'MAG_AB_PSF'};
    PC.AperCorr           = [-0.110, -0.020];
    PC.AperCorrPositional = {struct('Par', [-0.100 0.010 -0.020 0.005]), ...
                             struct('Par', [-0.015 -0.008 0.004 0.002])};
end

function Cat = localExposureCat()
    % Exposure catalog: positions over the sub-image, fluxes for 3 columns.
    N = 25;
    [Xg, Yg] = meshgrid(linspace(20, 1700, 5));
    X = Xg(:); Y = Yg(:);
    F = 1e4 * (1:N)';
    ColNames = {'X', 'Y', 'FLUX_APER_1', 'FLUXERR_APER_1', 'FLUX_APER_3', ...
                'FLUXERR_APER_3', 'FLUX_PSF', 'SN'};
    Cat = AstroCatalog({[X, Y, 0.8*F, 0.01*ones(N,1), F, 0.01*ones(N,1), 0.95*F, 100*ones(N,1)]}, ...
                       'ColNames', ColNames);
end

function M = localApply(PC, Cat, Mode, MagCols)
    Out = PC.applyPhotCalibShifts(Cat.copy(), 'DeltaZP', 0, 'AperCorrMode', Mode, ...
        'UpdateHeader', false, 'Verbose', false);
    M = Out.getCol(MagCols);
end
