function tests = test_PhotCalibTrans_epochAperCorr
    % Unit tests for the per-epoch aperture correction (issue #1535).
    %
    % An epoch fits all the coefficients of the coadd's positional aperture
    % correction on the coadd's aperture-correction stars that pass the same
    % selection in the epoch (PhotCalibTrans.epochAperCorr). Synthetic coadd
    % with a known bilinear surface; the epoch has the same stars shifted by a
    % few pixels, a surface that differs from the coadd's in the constant and
    % in the x slope, half of the stars below the S/N cut, and unrelated stars
    % that must not be used.
    % Author : D. Kovaleva (Dec 2026)
    % Example: runtests('tests/image/test_PhotCalibTrans_epochAperCorr.m')
    tests = functiontests(localfunctions);
end

%% Test Functions

function testCoaddKeepsItsStars(TestCase)
    % calcAperCorr stores the stars of the positional fit, their selection and the model.
    [PC, D] = localCoadd();
    verifyEqual(TestCase, numel(PC.AperCorrStars.RA), D.Ncat, ...
        'The stored stars are not the stars of the fit.');
    verifyEqual(TestCase, PC.AperCorrStars.Sel.MinSN, 30);
    verifyEqual(TestCase, numel(PC.AperCorrStars.Model), 4);
    verifyEqual(TestCase, PC.AperCorrStars.CCDSEC, [1 1716 1 1716]);
end

function testCoefficientsAreRecovered(TestCase)
    % The fitted shifts are the epoch's coefficients minus the coadd's, per
    % aperture; the reference aperture gets none; only stars above the S/N cut
    % are used.
    [PC, D] = localCoadd();
    [Shift, N] = PC.epochAperCorr(localEpoch(D, localHalfLow(D)));
    Iap = @(Name) find(strcmp(PC.AperCorrColNames, Name));
    verifyEqual(TestCase, size(Shift), [4 numel(PC.AperCorrColNames)]);
    verifyEqual(TestCase, N, sum(localHalfLow(D) > 30), 'AbsTol', 2, 'Wrong number of matched stars.');
    verifyEqual(TestCase, Shift(:, Iap('MAG_AB_PSF')),    [0.007; 0.010; 0; 0], 'AbsTol', 0.003);
    verifyEqual(TestCase, Shift(:, Iap('MAG_AB_APER_1')), [-0.004; -0.008; 0; 0], 'AbsTol', 0.003);
    verifyTrue(TestCase, all(isnan(Shift(:, Iap('MAG_AB_APER_3')))), 'The reference aperture got a shift.');
end

function testShiftIsAddedToTheSurface(TestCase)
    % applyAperCorr evaluates the surface with the shifted coefficients, per column.
    [PC, D] = localCoadd();
    Cat   = localEpoch(D, localHalfLow(D));
    Shift = PC.epochAperCorr(Cat);
    C1 = PC.applyAperCorr(Cat.copy());
    C2 = PC.applyAperCorr(Cat.copy(), 'ParShift', Shift);
    Ip = strcmp(PC.AperCorrColNames, 'MAG_AB_PSF');
    xn = (Cat.getCol('X') - 858.5)/857.5;  yn = (Cat.getCol('Y') - 858.5)/857.5;
    verifyEqual(TestCase, C2.getCol('MAG_AB_PSF') - C1.getCol('MAG_AB_PSF'), ...
        [ones(size(xn)) xn yn xn.*yn]*Shift(:, Ip), 'AbsTol', 1e-12);
end

function testEpochSurfaceIsCorrect(TestCase)
    % After the epoch's own correction, MAG_PSF equals MAG_APER_3 on the
    % stars of the coadd (no residual slope across the crop).
    [PC, D] = localCoadd();
    Cat = PC.applyAperCorr(localEpoch(D, localHalfLow(D)), 'ParShift', PC.epochAperCorr(localEpoch(D, localHalfLow(D))));
    Res = Cat.getCol('MAG_AB_PSF') - Cat.getCol('MAG_AB_APER_3');
    Res = Res(1:D.Ncat);
    xn  = (D.X + 5 - 858.5)/857.5;
    verifyEqual(TestCase, median(Res), 0, 'AbsTol', 0.002);
    P = [ones(D.Ncat,1) xn] \ Res;
    verifyEqual(TestCase, P(2), 0, 'AbsTol', 0.003, 'A slope is left across the crop.');
end

function testEpochHeaderHasItsCoefficients(TestCase)
    % applyPhotCalibShifts writes the epoch's own APC0/APCX/APCY/APCXY_<tag> to
    % the epoch header, and corrects its catalog with them.
    [PC, D] = localCoadd();
    FC = imUtil.calib.predefSeqCompositeFun();
    PC.TransModel = tools.math.fun.CompositeFun.model(FC.DefaultLASTFunList);
    PC.AirMass = 1.3;  PC.ExpTime = 400;  PC.NCoadd = 20;  PC.CalFound = true;
    PC = PC.evaluatePhotZP();
    Cat   = localEpoch(D, localHalfLow(D));
    Shift = PC.epochAperCorr(Cat);
    AI = AstroImage([1 1]);
    AI.CatData    = Cat;
    AI.HeaderData = AstroHeader();
    AI.HeaderData.Data = {'EXPTIME', 20, ''};
    Out = PC.applyPhotCalibShifts(AI, 'DeltaZP', 0, 'MatchCoadd', false, 'Verbose', false);
    Ip  = strcmp(PC.AperCorrColNames, 'MAG_AB_PSF');
    Hc  = PC.aperCorrToHeader(AstroHeader());
    Key = {'APC0_PS', 'APCX_PS', 'APCY_PS', 'APCXY_PS'};
    for Ik = 1:4
        verifyEqual(TestCase, Out.HeaderData.getVal(Key{Ik}), Hc.getVal(Key{Ik}) + Shift(Ik, Ip), ...
            'AbsTol', 1e-12, sprintf('%s is not the epoch''s own.', Key{Ik}));
    end
    Res = Out.CatData.getCol('MAG_AB_PSF') - Out.CatData.getCol('MAG_AB_APER_3');
    verifyEqual(TestCase, median(Res(1:D.Ncat)), 0, 'AbsTol', 0.002);

    % EpochAperCorr false: the coadd's coefficients
    Out = PC.applyPhotCalibShifts(AI, 'DeltaZP', 0, 'MatchCoadd', false, 'EpochAperCorr', false, 'Verbose', false);
    verifyEqual(TestCase, Out.HeaderData.getVal('APCX_PS'), Hc.getVal('APCX_PS'), 'AbsTol', 1e-12);
end

function testTooFewStarsKeepsTheCoaddCoefficients(TestCase)
    % Fewer than MinStars (default 10) stars passing the selection: NaN shift.
    [PC, D] = localCoadd();
    SN = 10*ones(D.Ncat, 1);  SN(1:8) = 100;
    Shift = PC.epochAperCorr(localEpoch(D, SN));
    verifyTrue(TestCase, all(isnan(Shift(:))));
end

function testNoStoredStarsKeepsTheCoaddCoefficients(TestCase)
    % A calibration without stored stars (e.g. restored from a header).
    [PC, D] = localCoadd();
    PC.AperCorrStars = [];
    Shift = PC.epochAperCorr(localEpoch(D, localHalfLow(D)));
    verifyTrue(TestCase, all(isnan(Shift(:))));
end

%% Local helpers

function [PC, D] = localCoadd()
    rng(1535);
    D.Ncat = 600;  D.Sc = 1.25/3600;
    D.X  = 1 + 1715*rand(D.Ncat, 1);  D.Y = 1 + 1715*rand(D.Ncat, 1);
    D.Dec = 30 + (D.Y - 858.5)*D.Sc;  D.RA = 100 + (D.X - 858.5)*D.Sc/cosd(30);
    D.F3  = 10.^(3 + 1.5*rand(D.Ncat, 1));
    D.SNc = 30 + 900*rand(D.Ncat, 1);
    [Spsf, Sa1] = localSurface(D.X, D.Y);
    Cat = localCat(D.F3, Spsf + 0.01*randn(D.Ncat,1), Sa1 + 0.01*randn(D.Ncat,1), D.X, D.Y, D.RA, D.Dec, D.SNc);
    PC = PhotCalibTrans();  PC.CCDSEC = [1 1716 1 1716];
    PC = PC.calcAperCorr(Cat, 'CalcCorrType', 'mag', 'MaxCorrChi2', []);
end

function SN = localHalfLow(D)
    SN = D.SNc;  SN(1:2:end) = 10;
end

function Cat = localEpoch(D, SN)
    % Same stars shifted by +5 px; the epoch's surface differs from the coadd's
    % by +7 mmag + 10 mmag*xn (PSF) and -4 mmag - 8 mmag*xn (APER_1); plus 300
    % unrelated bright stars 30 px away from any coadd position.
    Xe = D.X + 5;
    [Spsf, Sa1] = localSurface(Xe, D.Y);
    xn = (Xe - 858.5)/857.5;
    Spsf = Spsf + 0.010*xn;  Sa1 = Sa1 - 0.008*xn;
    No = 300;  Xo = 1 + 1715*rand(No, 1);  Yo = 1 + 1715*rand(No, 1);
    Cat = localCat([D.F3; 1e4*ones(No,1)], ...
        [Spsf + 0.007 + 0.01*randn(D.Ncat,1); 0.5*ones(No,1)], ...
        [Sa1 - 0.004 + 0.01*randn(D.Ncat,1); 0.5*ones(No,1)], ...
        [Xe; Xo], [D.Y; Yo], ...
        [D.RA; 100 + (Xo - 858.5)*D.Sc/cosd(30) + 30*D.Sc], [D.Dec; 30 + (Yo - 858.5)*D.Sc + 30*D.Sc], ...
        [SN; 100*ones(No,1)]);
end

function [Spsf, Sa1] = localSurface(X, Y)
    % Correction each star needs, MAG_APER_3 - MAG_x, bilinear in the crop.
    xn = (X - 858.5)/857.5;  yn = (Y - 858.5)/857.5;
    Spsf = 0.18 + 0.03*xn - 0.02*yn + 0.01*xn.*yn;
    Sa1  = -0.25 + 0.05*xn + 0.01*yn;
end

function Cat = localCat(F3, Npsf, Na1, X, Y, RA, Dec, SN)
    Fpsf = F3.*10.^(0.4*Npsf);  Fa1 = F3.*10.^(0.4*Na1);  Z = zeros(size(X));
    Cat = AstroCatalog({[X Y RA Dec F3 Fpsf Fa1 SN Z Z+1 25-2.5*log10(Fpsf) 25-2.5*log10(Fa1) 25-2.5*log10(F3)]}, ...
        'ColNames', {'X','Y','RA','Dec','FLUX_APER_3','FLUX_PSF','FLUX_APER_1','SN','FLAGS','PSF_CHI2DOF', ...
                     'MAG_AB_PSF','MAG_AB_APER_1','MAG_AB_APER_3'});
end
