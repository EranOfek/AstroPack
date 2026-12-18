function tests = test_PhotCalibTrans_epochZPSign
    % Unit tests for the relative epoch zero point in
    % PhotCalibTrans.applyPhotCalibShifts (issues #1561, #1562, #1565). DeltaZP has the zp_meddiff
    % convention: the median over the stars of MAG_epoch - MAG_ref, positive
    % when the epoch is fainter. Applying it must remove the epoch-to-epoch
    % change, so the same stars get the same magnitudes in every epoch.
    % Author : D. Kovaleva (Dec 2026)
    % Example: runtests('tests/image/test_PhotCalibTrans_epochZPSign.m')
    tests = functiontests(localfunctions);
end

%% Setup

function setupOnce(TestCase)
    % Two epochs of the same stars, the second fainter by DZ mag, and the
    % zp_meddiff DeltaZP measured from them: [0; DZ].
    DZ  = 0.05;
    PC  = localFittedPC();
    C1  = localExposureCat(1);
    C2  = localExposureCat(10^(-0.4*DZ));
    Cat = [C1; C2];
    [Out, Norm, DeltaZP] = PC.applyPhotCalibShifts(Cat, 'DeltaZP', [0; DZ], ...
        'UpdateHeader', false, 'Verbose', false);
    TestCase.TestData.DZ      = DZ;
    TestCase.TestData.Out     = Out;
    TestCase.TestData.Norm    = Norm;
    TestCase.TestData.DeltaZP = DeltaZP;
    TestCase.TestData.NormFit = PC.TransModel.getAllFunPar().Val(strcmp(PC.TransModel.getAllFunPar().Name, 'Norm'));
end

%% Test Functions

function testEpochMagnitudesAgree(TestCase)
    % The fainter epoch is brought to the level of the other one.
    MagCols = {'MAG_AB_APER_1', 'MAG_AB_APER_3', 'MAG_AB_PSF'};
    M1 = TestCase.TestData.Out(1).getCol(MagCols);
    M2 = TestCase.TestData.Out(2).getCol(MagCols);
    verifyTrue(TestCase, all(isfinite(M1(:))), 'Epoch magnitudes are not finite.');
    verifyEqual(TestCase, M2, M1, 'AbsTol', 1e-9, ...
        'The epoch zero point does not remove the epoch-to-epoch change.');
end

function testZeroPointShift(TestCase)
    % The fainter epoch gets the lower zero point, by DZ.
    Z1 = TestCase.TestData.Out(1).getCol('AB_ZP');
    Z2 = TestCase.TestData.Out(2).getCol('AB_ZP');
    verifyEqual(TestCase, Z2 - Z1, -TestCase.TestData.DZ * ones(size(Z1)), 'AbsTol', 1e-12, ...
        'The fainter epoch must have the lower zero point.');
end

function testNormPerEpoch(TestCase)
    % The fainter epoch has the lower transmission. DeltaZP is centred,
    % so the two Norm values bracket the fitted one.
    N  = TestCase.TestData.Norm;
    DZ = TestCase.TestData.DZ;
    verifyEqual(TestCase, TestCase.TestData.DeltaZP, [-DZ/2; DZ/2], 'AbsTol', 1e-15);
    verifyEqual(TestCase, N(2)/N(1), 10^(-0.4*DZ), 'RelTol', 1e-12, ...
        'The fainter epoch must have the lower Norm.');
    verifyEqual(TestCase, sqrt(N(1)*N(2)), TestCase.TestData.NormFit, 'RelTol', 1e-12);
end

function testHeaderZeroPointPerEpoch(TestCase)
    % PT_ZP of an epoch is its own (issue #1562): the coadd's minus DeltaZP, the
    % zero point of its magnitudes; BACKMAG follows it. An epoch without
    % DeltaZP has NaN magnitudes and a NaN PT_ZP.
    DZ = TestCase.TestData.DZ;
    PC = localFittedPC();
    AI = AstroImage([3 1]);
    Scale = [1, 10^(-0.4*DZ), 1];
    for Ie = 1:3
        AI(Ie).CatData    = localExposureCat(Scale(Ie));
        AI(Ie).HeaderData = AstroHeader();
        AI(Ie).HeaderData.Data = {'EXPTIME', 20, ''; 'MEDBCK', 200, ''; 'PIXSCALE', 1.25, ''; 'PT_ZP', 99, ''};
    end
    [Out, ~, DeltaZP] = PC.applyPhotCalibShifts(AI, 'DeltaZP', [0; DZ; NaN], 'Verbose', false);
    ZP = arrayfun(@(A) A.HeaderData.getVal('PT_ZP'), Out);
    verifyEqual(TestCase, ZP(1:2), PC.PhotZP - DeltaZP(1:2), 'AbsTol', 1e-12, 'PT_ZP is not the zero point of the epoch.');
    verifyTrue(TestCase, isnan(ZP(3)) && all(isnan(Out(3).CatData.getCol('MAG_AB_APER_3'))));
    verifyEqual(TestCase, sum(strcmp(Out(1).HeaderData.Data(:,1), 'PT_ZP')), 1);

    % a coadd without a zero point (not calibrated) gives none to its epochs
    PC.PhotZP = NaN;
    AI = AstroImage([1 1]);
    AI.CatData    = localExposureCat(1);
    AI.HeaderData = AstroHeader();
    AI.HeaderData.Data = {'EXPTIME', 20, ''};
    NoZP = PC.applyPhotCalibShifts(AI, 'DeltaZP', 0, 'Verbose', false);
    verifyTrue(TestCase, isnan(NoZP.HeaderData.getVal('PT_ZP')));

    Out  = imProc.calib.backmag(Out, 'KeyZP', 'PT_ZP');
    Back = arrayfun(@(A) A.HeaderData.getVal('BACKMAG'), Out);
    verifyEqual(TestCase, Back(1:2), ZP(1:2) - 2.5*log10(200/1.25^2), 'AbsTol', 1e-12);
end

function testEpochWithoutDeltaZP(TestCase)
    % An epoch without DeltaZP is not calibrated: no magnitudes, no
    % magnitude errors, no Norm or throughput. The other epochs are not affected.
    DZ = TestCase.TestData.DZ;
    PC = localFittedPC();
    AI = localEpochs([1, 10^(-0.4*DZ), 1]);
    [Out, Norm] = PC.applyPhotCalibShifts(AI, 'DeltaZP', [0; DZ; NaN], 'Verbose', false);
    ErrCols = {'MAGERR_AB_APER_1', 'MAGERR_AB_APER_3', 'MAGERR_AB_PSF'};
    MagCols = {'MAG_AB_APER_1', 'MAG_AB_APER_3', 'MAG_AB_PSF', 'AB_ZP'};
    Bad     = Out(3).CatData.getCol([MagCols, ErrCols]);
    verifyTrue(TestCase, all(isnan(Bad(:))), 'The epoch without DeltaZP has calibrated columns.');
    for Key = {'PT_1_V1', 'PT_FNORM', 'PT_ZP'}
        Val = arrayfun(@(A) A.HeaderData.getVal(Key{1}), Out);
        verifyEqual(TestCase, isfinite(Val(:)), [true; true; false], Key{1});
    end
    verifyEqual(TestCase, isfinite(Norm), [true; true; false]);
    Good = Out(2).CatData.getCol(ErrCols);
    verifyEqual(TestCase, Good, 0.01086*ones(size(Good)), 'AbsTol', 1e-12);
    verifyEqual(TestCase, Out(3).CatData.ColNames, Out(1).CatData.ColNames);
    verifyEqual(TestCase, Out(3).HeaderData.Data(:,1), Out(1).HeaderData.Data(:,1));
end

function testThroughputFollowsNorm(TestCase)
    % PT_FNORM is Norm / collecting area in each epoch, as in the coadd.
    DZ  = TestCase.TestData.DZ;
    PC  = localFittedPC();
    Out = PC.applyPhotCalibShifts(localEpochs([1, 10^(-0.4*DZ)]), 'DeltaZP', [0; DZ], 'Verbose', false);
    Norm  = arrayfun(@(A) A.HeaderData.getVal('PT_1_V1'),  Out);
    FNorm = arrayfun(@(A) A.HeaderData.getVal('PT_FNORM'), Out);
    verifyEqual(TestCase, FNorm, Norm / PhotCalibTrans.CollectingAreaLAST, 'RelTol', 1e-12);
    verifyEqual(TestCase, FNorm(2)/FNorm(1), 10^(-0.4*DZ), 'RelTol', 1e-12);
end

function testEpochsOnTheCoaddScale(TestCase)
    % Transparency changing by 2.5 mag during the visit: the epochs get the
    % magnitudes of the coadd, in the catalogs and in the header zero points.
    [PC, AI, Trans] = localCloudyVisit();
    DZ = -2.5*log10(Trans(:)/Trans(1));
    [Out, Norm, DeltaZP] = PC.applyPhotCalibShifts(AI, 'DeltaZP', DZ, 'Verbose', false);
    Level = -2.5*log10(Trans(:));                          % of every epoch below the coadd
    verifyEqual(TestCase, DeltaZP, Level, 'AbsTol', 1e-6);
    for Ie = 1:numel(Trans)
        verifyEqual(TestCase, Out(Ie).CatData.getCol('MAG_AB_APER_3'), PC.AperCorrStars.Mag, 'AbsTol', 1e-6);
        verifyEqual(TestCase, Out(Ie).HeaderData.getVal('PT_ZP'), PC.PhotZP - Level(Ie), 'AbsTol', 1e-6);
        verifyEqual(TestCase, Out(Ie).HeaderData.getVal('PT_1_V1'), Norm(Ie), 'RelTol', 1e-12);
    end
    % without it the offset remains, the same for all the epochs
    [PC, AI] = localCloudyVisit();
    [Out, ~, DeltaZP] = PC.applyPhotCalibShifts(AI, 'DeltaZP', DZ, 'MatchCoadd', false, 'Verbose', false);
    verifyEqual(TestCase, mean(DeltaZP), 0, 'AbsTol', 1e-12);
    Diff = Out(1).CatData.getCol('MAG_AB_APER_3') - PC.AperCorrStars.Mag;
    verifyEqual(TestCase, Diff, mean(Level)*ones(size(Diff)), 'AbsTol', 1e-6);
end

function testTooFewStarsForTheOffset(TestCase)
    % Fewer than 10 stars above the S/N limit: the mean level, no offset.
    [PC, AI, Trans] = localCloudyVisit();
    PC.AperCorrStars.SN(10:end) = 50;
    [~, ~, DeltaZP] = PC.applyPhotCalibShifts(AI, 'DeltaZP', -2.5*log10(Trans(:)), 'Verbose', false);
    verifyEqual(TestCase, mean(DeltaZP), 0, 'AbsTol', 1e-12);
end

function testMagOffset(TestCase)
    % Nearest source within 2 arcsec, across RA = 0; unrelated sources and
    % epochs with few stars are not used.
    rng(1);
    N    = 200;
    Ref  = [mod(359.9 + 0.2*rand(N,1), 360), 60 + 0.2*rand(N,1), 12 + 3*rand(N,1)];
    Near = [mod(Ref(:,1) + 0.5/3600/cosd(60), 360), Ref(:,2) - 0.3/3600, Ref(:,3) + 0.1];
    Far  = [Ref(:,1), Ref(:,2) + 2.5/3600, Ref(:,3) - 5];
    Close = [Ref(:,1), Ref(:,2) + 1.5/3600, Ref(:,3) - 5];
    [Offset, Epoch] = PhotCalibTrans.magOffset(Ref, {[Far; Near]; [Close; Near]; Near(1:5,:); zeros(0,3)});
    verifyEqual(TestCase, Epoch, [0.1; 0.1; NaN; NaN], 'AbsTol', 1e-9);
    verifyEqual(TestCase, Offset, 0.1, 'AbsTol', 1e-9);
    verifyEqual(TestCase, PhotCalibTrans.magOffset(zeros(0,3), {Near}), 0);
end

%% Local functions

function [PC, AI, Trans] = localCloudyVisit()
    % Four epochs of the same stars with the transparency Trans relative to the
    % coadd, and the coadd's stars with their magnitudes.
    Trans = [1.4 1.3 0.6 0.14];
    PC    = localFittedPC();
    PC.AperCorrPositional = {};
    AI    = localEpochs(Trans);
    Ref   = localExposureCat(1);
    XY    = Ref.getCol({'X', 'Y'});
    RA    = 100 + XY(:,1)*1.25/3600;
    Dec   = 10 + XY(:,2)*1.25/3600;
    ZP    = PC.evaluateZP() - reshape(PC.TransModel.Tran2DObj.forward(XY), [], 1);
    Mag   = PhotCalibTrans.fluxToMag(PC.MagType, Ref.getCol('FLUX_APER_3')/20, ZP);
    PC.AperCorrStars = struct('RA', RA, 'Dec', Dec, 'SN', 200*ones(size(RA)), 'Mag', Mag, 'RefFluxCol', 'FLUX_APER_3');
    for Ie = 1:numel(Trans)
        AI(Ie).CatData.insertCol([RA, Dec], Inf, {'RA', 'Dec'}, {'deg', 'deg'});
    end
end

function AI = localEpochs(Scale)
    % Epoch images (catalog and header) of the same stars, fluxes multiplied by Scale.
    AI = AstroImage([numel(Scale) 1]);
    for Ie = 1:numel(Scale)
        AI(Ie).CatData    = localExposureCat(Scale(Ie));
        AI(Ie).HeaderData = AstroHeader();
        AI(Ie).HeaderData.Data = {'EXPTIME', 20, ''};
    end
end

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
    PC.CalFound = true;
    PC = PC.evaluatePhotZP();
    % Aperture corrections: APER_1 and PSF with a surface; the scalar
    % median differs from the center value APC0.
    PC.AperCorrColNames   = {'MAG_AB_APER_1', 'MAG_AB_PSF'};
    PC.AperCorr           = [-0.110, -0.020];
    PC.AperCorrPositional = {struct('Par', [-0.100 0.010 -0.020 0.005]), ...
                             struct('Par', [-0.015 -0.008 0.004 0.002])};
end

function Cat = localExposureCat(Scale)
    % Exposure catalog: positions over the sub-image, fluxes for 3 columns,
    % all multiplied by Scale.
    N = 25;
    [Xg, Yg] = meshgrid(linspace(20, 1700, 5));
    X = Xg(:); Y = Yg(:);
    F = Scale * 1e4 * (1:N)';
    ColNames = {'X', 'Y', 'FLUX_APER_1', 'FLUXERR_APER_1', 'FLUX_APER_3', ...
                'FLUXERR_APER_3', 'FLUX_PSF', 'SN'};
    Cat = AstroCatalog({[X, Y, 0.8*F, 0.01*ones(N,1), F, 0.01*ones(N,1), 0.95*F, 100*ones(N,1)]}, ...
                       'ColNames', ColNames);
end
