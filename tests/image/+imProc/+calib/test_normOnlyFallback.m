function tests = test_normOnlyFallback
    % Unit tests for the Norm-only fallback and the keyword contract around it
    % (issue #1381).
    %
    % A full end-to-end calibration needs a real coadd plus catsHTM
    % calibrators, so calibrate cannot be driven from here. These tests
    % cover the parts that are reachable without data: the FitMode property
    % that records which model was fitted, fitNormOnly on synthetic
    % calibrators with a known zero point, and blankCalibKeys,
    % which guarantees that a product whose calibration did not run carries
    % the same keyword set as one that did.
    % @TODO - drive calibrate end to end once a data fixture exists.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testFitModeDefaultIsFull(testCase)
    % A fresh PhotCalibTrans reports the full model until told otherwise.

    PC = PhotCalibTrans;
    testCase.verifyEqual(PC.FitMode, 'full', ...
        'Default PhotCalibTrans.FitMode should be ''full''.');
end

function testFitModeRecordsFallback(testCase)
    % FitMode is what the header writer keys the positional fit flags on, so it
    % must be settable to the reduced mode.

    PC = PhotCalibTrans;
    PC.FitMode = 'norm';
    testCase.verifyEqual(PC.FitMode, 'norm', ...
        'PhotCalibTrans.FitMode should record the Norm-only fallback.');
end

function testNormEstimatorRejectsInvalidValue(testCase)
    % fitPar validates NormEstimator through mustBeMember: only the
    % least-squares 'wmean' and the robust 'median' are accepted.

    CF = tools.math.fun.CompositeFun;
    testCase.verifyError(@() CF.fitPar([], [], 'NormEstimator', 'nonsense'), ...
        ?MException, 'An out-of-set NormEstimator should be rejected.');
end

function testZeroPointIsTheWeightedMean(testCase)
    % 'wmean', the default of calibrate: stars weighted by their errors.

    Dm     = [0.010 -0.020 0.005 0.030 -0.012 0.018 -0.007 0.002];
    MagErr = [0.002 0.030 0.030 0.002 0.030 0.030 0.030 0.030];
    Weight = 1./MagErr.^2;
    [PC, Norm] = localNormOnly(Dm, MagErr, 'wmean');
    testCase.verifyEqual(-2.5*log10(Norm), sum(Dm.*Weight)./sum(Weight), 'AbsTol', 1e-9);
    testCase.verifyEqual(PC.FitResults(end).NCalUsed, 8);
end

function testZeroPointIsTheUnweightedMedian(testCase)
    % 'median': the median of the stars', whatever their errors.

    Dm     = [0.010 -0.020 0.005 0.030 -0.012 0.018 -0.007 0.002];
    MagErr = [0.002 0.030 0.030 0.002 0.030 0.030 0.030 0.030];
    [PC, Norm] = localNormOnly(Dm, MagErr, 'median');
    testCase.verifyEqual(-2.5*log10(Norm), median(Dm), 'AbsTol', 1e-9);
    testCase.verifyEqual(median(PC.FitResults(end).Residuals), 0, 'AbsTol', 1e-9);
end

function testQualityIsThatOfTheFallback(testCase)
    % RMS, Chi2 and DOF describe the Norm-only fit, not the abandoned one.

    Dm     = [0.010 -0.020 0.005 0.030 -0.012 0.018 -0.007 0.002];
    MagErr = [0.002 0.030 0.030 0.002 0.030 0.030 0.030 0.030];
    PC     = localNormOnly(Dm, MagErr, 'median');
    testCase.verifyEqual(PC.TransModel.RMS, sqrt(mean((Dm - median(Dm)).^2)), 'AbsTol', 1e-9);
    testCase.verifyEqual(PC.TransModel.Chi2, sum(((Dm - median(Dm))./MagErr).^2), 'RelTol', 1e-6);
    testCase.verifyEqual(PC.TransModel.DOF, 7);
end

function testOneOutlierDoesNotShiftTheMedian(testCase)
    % 'median': one star 0.2 mag off, with a small error: the zero point stays within
    % the scatter of the others. Nothing is clipped.

    Dm     = [0.010 -0.020 0.005 0.030 -0.012 0.018 -0.007 0.200];
    MagErr = [0.010*ones(1,7) 0.004];
    [PC, Norm] = localNormOnly(Dm, MagErr, 'median');
    testCase.verifyEqual(-2.5*log10(Norm), median(Dm), 'AbsTol', 1e-9);
    testCase.verifyEqual(PC.FitResults(end).NCalUsed, 8);
    testCase.verifyTrue(all(PC.FitResults(end).KeepMask));
end

function testOneCalibrator(testCase)
    % A single star gives the zero point; its scatter is not a measurement.

    [PC, Norm] = localNormOnly(0.05, 0.01, 'wmean');
    testCase.verifyEqual(-2.5*log10(Norm), 0.05, 'AbsTol', 1e-9);
    testCase.verifyTrue(isnan(PC.TransModel.RMS));
end

function testOnlyNormIsFitted(testCase)
    % All other parameters return to their values before the abandoned fit, the
    % field term is zero, and the model is recorded as Norm only.

    [PC, ~, Before] = localNormOnly([0.01 -0.02 0.03], [0.01 0.01 0.01], 'wmean');
    After  = PC.TransModel.getAllFunPar();
    IsNorm = strcmp(After.Name, 'Norm');
    testCase.verifyEqual(After.Val(~IsNorm), Before.Val(~IsNorm));
    testCase.verifyEqual(PC.TransModel.Tran2DObj.ParX, zeros(size(PC.TransModel.Tran2DObj.ParX)));
    testCase.verifyEqual(PC.FitMode, 'norm');
    testCase.verifyEqual({PC.TransModel.OptSeq.StageName}, {'NormOnly_Fallback'});
end

function testBlankCalibKeysBlanksFitProducts(testCase)
    % Every quantity a successful fit would have produced is present and blank,
    % so a failed product is never missing a card that a calibrated one has.

    H = PhotCalibTrans.blankCalibKeys(AstroHeader(), {'MAG_PSF'});
    Blank = {'PT_ZP','PT_RMS','PT_ARMS','PT_CHI2','PT_DOF','PT_CTA','PT_DZPAB', ...
             'PT_P_V1','PT_P_F1','PT_P_NX1','APCOR_N','APCC_REF'};
    for I = 1:numel(Blank)
        testCase.verifyTrue(H.isKeyExist(Blank{I}), ...
            sprintf('%s should be present even when the fit did not run.', Blank{I}));
        testCase.verifyTrue(isnan(H.getVal(Blank{I})), ...
            sprintf('%s should be blank (NaN), not a value.', Blank{I}));
    end
end

function testBlankCalibKeysCoversEachApertureColumn(testCase)
    % The aperture-correction keys are emitted per magnitude column, so the set
    % matches what a successful fit would have written for the same catalog.

    H = PhotCalibTrans.blankCalibKeys(AstroHeader(), {'MAG_APER_1','MAG_PSF'});
    Expected = {'APC0_A1','APCX_A1','APCY_A1','APCXY_A1','APCC_A1','APCCE_A1', ...
                'APC0_PS','APCX_PS','APCY_PS','APCXY_PS','APCC_PS','APCCE_PS'};
    for I = 1:numel(Expected)
        testCase.verifyTrue(H.isKeyExist(Expected{I}), ...
            sprintf('%s should be written for its magnitude column.', Expected{I}));
    end
end

function testBlankCalibKeysKeepsConfigurationValues(testCase)
    % Configuration constants are known whatever the fit did, so they carry
    % real values rather than blanks.

    Const = struct('PT_REFSL', 1.642, 'PT_REFPV', 5500, 'PT_REFC', 1);
    H = PhotCalibTrans.blankCalibKeys(AstroHeader(), {}, 'Const', Const);
    testCase.verifyEqual(H.getVal('PT_REFSL'), 1.642, ...
        'PT_REFSL is configuration, not a fit product.');
    testCase.verifyEqual(H.getVal('PT_REFPV'), 5500, ...
        'PT_REFPV is configuration, not a fit product.');
    testCase.verifyEqual(H.getVal('PT_REFC'), 1, ...
        'PT_REFC is configuration, not a fit product.');
end

%% Local helpers

function [PC, Norm, Before] = localNormOnly(Dm, MagErr, NormEstimator)
    % Norm-only fit of synthetic stars of which star I is Dm(I) mag fainter than
    % the model with Norm=1. Returns the fitted Norm and the parameters before the fit.
    Nstar = numel(Dm);
    FC    = imUtil.calib.predefSeqCompositeFun();
    PC    = PhotCalibTrans('AirMass', 1.3, 'ExpTime', 400, 'NCoadd', 20);
    PC.TransModel = tools.math.fun.CompositeFun.model(FC.DefaultLASTFunList, ...
        'UseTran2D', true, 'Tran2DType', 'cheby1_4_xt');
    T       = PC.TransModel.Tran2DObj;
    T.ParNX = [858.5 857.5];
    T.ParNY = [858.5 857.5];
    T.ParX  = zeros(size(T.ParX));
    T.ParY  = zeros(size(T.ParX));
    ParX    = T.ParX;
    X    = linspace(100, 1600, Nstar).';
    Y    = linspace(1500, 200, Nstar).';
    Wvl  = PC.TransWvl(:);
    Spec = 1e-16 .* (Wvl./5000).^linspace(-2, 1, Nstar);
    Cost = {'WeightMatrix', Spec, 'PrecomputedMagErr', MagErr(:), 'PrecomputedSpecFluxMatrix', Spec, ...
            'TransmissionMode', true, 'CalibWavelength', Wvl, 'ExpTime', 20};

    Before = PC.TransModel.getAllFunPar();
    IsNorm = strcmp(Before.Name, 'Norm');
    Unit   = Before;
    Unit.Val(IsNorm) = 1;
    PC.TransModel.setAllFunPar(Unit);
    [~, ~, Pred] = PC.TransModel.costFun(PC.TransWvl, ones(Nstar,1), Cost{:}, 'X',X, 'Y',Y);
    Flux = Pred(:) .* 10.^(-0.4.*Dm(:));

    % What an abandoned fit leaves behind
    Left     = Before;
    Left.Val = Left.Val .* 1.1;
    PC.TransModel.setAllFunPar(Left);
    T.ParX(:) = 0.01;
    PC.TransModel.RMS  = 99;
    PC.TransModel.Chi2 = 99;
    PC.TransModel.DOF  = 99;

    PC    = PC.fitNormOnly(Flux, X, Y, Cost, Before, ParX, NormEstimator, false);
    After = PC.TransModel.getAllFunPar();
    Norm  = After.Val(IsNorm);
end
