function tests = test_PhotCalibTrans_uncalibratedCrop
    % Unit tests for the epochs of a crop whose coadd was not calibrated
    % (PhotCalibTrans.applyPhotCalibShifts). The calibration
    % object of such a crop holds a transmission model with its starting
    % parameters, never fitted. The epochs must get NaN magnitudes and blank
    % calibration keywords, like the coadd, and not magnitudes evaluated from
    % the starting parameters (issue #1563).
    % Author : D. Kovaleva (Dec 2026)
    % Example: runtests('tests/image/test_PhotCalibTrans_uncalibratedCrop.m')
    tests = functiontests(localfunctions);
end

%% Test Functions

function testCoaddWithoutCalibrators(TestCase)
    % The coadd has sources but no calibrators (no RA/Dec to match).
    [Coadd, PC] = localFit(localImage(400, 20));
    verifyFalse(TestCase, isempty(PC.TransModel), 'The unfitted model is expected to be present.');
    verifyFalse(TestCase, PC.CalFound);
    localVerifyBlank(TestCase, PC.applyPhotCalibShifts(localEpochs(), 'DeltaZP', [0.1; -0.1], 'Verbose', false));
    verifyTrue(TestCase, all(isnan(Coadd.CatData.getCol('MAG_APER_3'))));
end

function testNoCoadd(TestCase)
    % No coadd was made for the crop (e.g. too few good epochs).
    [~, PC] = localFit(AstroImage);
    verifyFalse(TestCase, PC.CalFound);
    localVerifyBlank(TestCase, PC.applyPhotCalibShifts(localEpochs(), 'DeltaZP', [0.1; -0.1], 'Verbose', false));
end

function testHeaderKeysAsCoadd(TestCase)
    % The epochs of the crop carry the same calibration keywords as its
    % coadd, plus PT_NORMU (the fixed unit of Norm), which the coadd's
    % failure header leaves out.
    [Coadd, PC] = localFit(localImage(400, 20));
    Ep = PC.applyPhotCalibShifts(localEpochs(), 'DeltaZP', [0.1; -0.1], 'Verbose', false);
    verifyEqual(TestCase, setdiff(localCalibKeys(Ep(1)), {'PT_NORMU'}), localCalibKeys(Coadd));
end

function testCalibratedCropIsNotAffected(TestCase)
    % A calibrated crop next to an uncalibrated one keeps its magnitudes.
    [~, Bad] = localFit(localImage(400, 20));
    Good = localFittedPC();
    Ref  = Good.applyPhotCalibShifts(localEpochs(), 'DeltaZP', [0.1; -0.1], 'Verbose', false);
    Out  = applyPhotCalibShifts([Bad, Good], [localEpochs(), localEpochs()], ...
                                'DeltaZP', [0.1 0.1; -0.1 -0.1], 'Verbose', false);
    localVerifyBlank(TestCase, Out(:,1));
    for Iep = 1:2
        M = Out(Iep,2).CatData.getCol({'MAG_APER_1','MAG_APER_3','MAG_PSF','AB_ZP'});
        verifyTrue(TestCase, all(isfinite(M(:))));
        verifyEqual(TestCase, M, Ref(Iep).CatData.getCol({'MAG_APER_1','MAG_APER_3','MAG_PSF','AB_ZP'}));
    end
end

function testRestoredCalibration(TestCase)
    % A calibration restored from a header is applied if it was successful
    % and not applied if it failed.
    Good = localFittedPC();
    PR   = PhotCalibTrans('MagColPrefix','MAG_').photCalibTransFromHeader(Good.photCalibTransToHeader(AstroHeader));
    Ep   = PR.applyPhotCalibShifts(localEpochs(), 'DeltaZP', [0.1; -0.1], 'Verbose', false);
    M    = Ep(1).CatData.getCol({'MAG_APER_3','AB_ZP'});
    verifyTrue(TestCase, all(isfinite(M(:))));
    Coadd = localFit(localImage(400, 20));
    PR   = PhotCalibTrans('MagColPrefix','MAG_').photCalibTransFromHeader(Coadd.HeaderData);
    localVerifyBlank(TestCase, PR.applyPhotCalibShifts(localEpochs(), 'DeltaZP', [0.1; -0.1], 'Verbose', false));
end

%% Local functions

function [Coadd, PC] = localFit(Coadd)
    [Coadd, PC] = imProc.calib.fitPhotCalibTrans(Coadd, 'MagType','mag', 'Verbose',false, 'AddMagErr',true);
end

function localVerifyBlank(TestCase, Ep)
    for Iep = 1:numel(Ep)
        M = Ep(Iep).CatData.getCol({'MAG_APER_1','MAG_APER_3','MAG_PSF','MAGERR_APER_1','MAGERR_APER_3','MAGERR_PSF','AB_ZP'});
        verifyTrue(TestCase, all(isnan(M(:))), 'An uncalibrated epoch has finite magnitudes.');
        for Key = {'PT_1_V1','PT_FNORM','PT_ZP','PT_DOF','PT_RMS','PT_P_V1','APC0_PS'}
            verifyTrue(TestCase, isnan(Ep(Iep).HeaderData.getVal(Key{1})), [Key{1}, ' is not blank.']);
        end
        verifyEqual(TestCase, Ep(Iep).HeaderData.getVal('EXPTIME'), 20);
    end
end

function Keys = localCalibKeys(AI)
    Keys = AI.HeaderData.Data(:,1);
    Keys = sort(Keys(startsWith(Keys, {'PT_','APC'})));
end

function Ep = localEpochs()
    Ep = [localImage(20, 1); localImage(20, 1)];
end

function AI = localImage(ExpTime, Ncoadd)
    % An image with a catalog of 25 sources, instrumental MAG_* included.
    N = 25;
    [Xg, Yg] = meshgrid(linspace(20, 1700, 5));
    F  = 1e4 * (1:N)';
    E  = 0.01*ones(N,1);
    AI = AstroImage;
    AI.CatData = AstroCatalog({[Xg(:), Yg(:), 0.8*F, E, F, E, 0.95*F, 100*ones(N,1), zeros(N,1), ...
                                25-2.5*log10([0.8*F, F, 0.95*F])]}, ...
        'ColNames', {'X','Y','FLUX_APER_1','FLUXERR_APER_1','FLUX_APER_3','FLUXERR_APER_3', ...
                     'FLUX_PSF','SN','FLAGS','MAG_APER_1','MAG_APER_3','MAG_PSF'});
    AI.HeaderData.Data = {'EXPTIME',ExpTime,''; 'NCOADD',Ncoadd,''; 'AIRMASS',1.2,''; ...
                          'MNTTEMP',15,''; 'PRESSURE',960,''; 'CCDSEC','[1 1716 1 1716]',''};
end

function PC = localFittedPC()
    % A successful calibration with fixed values, as calibrate leaves it.
    FC = imUtil.calib.predefSeqCompositeFun();
    PC = PhotCalibTrans('AirMass', 1.2, 'ExpTime', 400, 'NCoadd', 20);
    PC.MagColPrefix = 'MAG_';
    PC.MagType      = 'mag';
    PC.CCDSEC       = [1 1716 1 1716];
    PC.TransModel   = tools.math.fun.CompositeFun.model(FC.DefaultLASTFunList, ...
        'UseTran2D', true, 'Tran2DType', 'cheby1_4_xt');
    T = PC.TransModel.Tran2DObj;
    T.ParNX = [858.5 857.5];
    T.ParNY = [858.5 857.5];
    T.ParX  = 0.002 * (1:numel(T.ParX));
    T.ParY  = zeros(size(T.ParX));
    PC.CalFound   = true;
    PC.FitResults = struct('NCalUsed', 25);
end
