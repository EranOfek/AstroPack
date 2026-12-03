function Result = unitTest()
    % unitTest for the lcUtil package
    % Example: lcUtil.unitTest

    findAstrometricFlare_unitTest();
    searchFastAst_unitTest();
    searchSatGlints_unitTest();
    searchTrends_unitTest();
    searchPeriod_unitTest();
    searchMS_unitTest();

    Result = true;
end

function findAstrometricFlare_unitTest()
    % On the meridian the zenith is due north, so a Dec shift is parallactic
    % and an RA shift is orthogonal (with a minus sign).
    JD = 2460000;
    Lon = 35;
    Lat = 30;
    LST = celestial.time.lst(JD, Lon.*pi./180, 'm');
    RAdeg = LST.*360;
    Dec0 = 10;
    Ddec = ((-5:1:5).').*0.05./3600;
    Dra  = ((-5:1:5).').*0.05./3600;
    Nepoch = numel(Ddec);

    RA  = [RAdeg.*ones(Nepoch,1), RAdeg + Dra];
    Dec = [Dec0 + Ddec,          Dec0.*ones(Nepoch,1)];
    % Source 1: magnitude tracks Dec. Source 2: magnitude tracks the east offset.
    CosDec = cosd(Dec0);
    Mag = [15 + 2.*(Ddec.*3600), 15 + 3.*(Dra.*CosDec.*3600)];

    MS = MatchedSources;
    MS.JD = JD.*ones(Nepoch,1);
    MS.addMatrix(RA, 'RA');
    MS.addMatrix(Dec, 'Dec');
    MS.addMatrix(Mag, 'MAG_PSF');

    R = lcUtil.findAstrometricFlare(MS, 'ObsCoo',[Lon, Lat], ...
        'RemoveCommonMode',false, 'MinNpt',5, 'ReturnOffset',true);

    if numel(R)~=2
        error('findAstrometricFlare must return one element per source');
    end

    Sky1 = abs(Ddec).*3600;
    if max(abs(hypot(R(1).ParOffset, R(1).OrthOffset) - Sky1))>1e-6
        error('Parallactic and orthogonal offsets must preserve the sky offset');
    end
    if max(abs(R(1).ParOffset - Ddec.*3600))>1e-4 || max(abs(R(1).OrthOffset))>1e-4
        error('On the meridian a Dec offset must lie along the parallactic axis');
    end
    if max(abs(R(2).OrthOffset + Dra.*CosDec.*3600))>1e-4 || max(abs(R(2).ParOffset))>1e-4
        error('On the meridian an east offset must lie along the orthogonal axis');
    end

    if abs(R(1).ParSlope - 2)>1e-6 || abs(R(1).CorrPar - 1)>1e-8 || ~R(1).FlagPar || R(1).FlagOrth
        error('A magnitude that tracks the parallactic shift was not detected');
    end
    if abs(R(2).OrthSlope + 3)>1e-6 || abs(R(2).CorrOrth + 1)>1e-8 || ~R(2).FlagOrth
        error('A magnitude that tracks the orthogonal shift was not detected');
    end
    if R(2).FlagPar || ~isnan(R(2).ParSlope)
        error('A pure east shift must not produce a parallactic slope');
    end
    % A floating-point line has a tiny residual, so F is finite and the
    % probability is a very small number rather than exact 0.
    if ~(isinf(R(1).ParF) || R(1).ParF>1e8) || ~(R(1).ParProb<1e-8) || ...
            abs(R(1).ParDeltaChi2 - (Nepoch-1))>1e-4
        error('A perfect line must have a huge F, a negligible probability, and DeltaChi2 near N-1');
    end
end

function searchFastAst_unitTest()
    % One detection per column, stepping 2 arcsec in RA every 20 s.
    % Three stationary sources occupy every epoch, so they are not orphans.
    Nepoch = 20;
    JD = 2460000 + (0:Nepoch-1).' .* (20./86400);
    Step = 2./3600;
    RA0 = 10;
    Dec0 = 20;
    Nsrc = Nepoch + 3;

    RA  = nan(Nepoch, Nsrc);
    Dec = nan(Nepoch, Nsrc);
    Mag = nan(Nepoch, Nsrc);
    SN  = nan(Nepoch, Nsrc);
    X   = nan(Nepoch, Nsrc);
    Y   = nan(Nepoch, Nsrc);
    X2  = nan(Nepoch, Nsrc);
    Y2  = nan(Nepoch, Nsrc);
    XY  = nan(Nepoch, Nsrc);
    Chi = nan(Nepoch, Nsrc);
    for Iep=1:Nepoch
        RA(Iep, Iep)  = RA0 + (Iep-1).*Step;
        Dec(Iep, Iep) = Dec0;
        Mag(Iep, Iep) = 18 + 0.01.*(Iep-1);
        SN(Iep, Iep)  = 10 + Iep;
        X(Iep, Iep)   = 100 + Iep;
        Y(Iep, Iep)   = 200 + Iep;
        X2(Iep, Iep)  = Iep;
        Y2(Iep, Iep)  = 10 + Iep;
        XY(Iep, Iep)  = 0.01.*Iep;
        Chi(Iep, Iep) = 1 + 0.1.*(Iep-1);
    end
    for Istar=1:3
        Col = Nepoch + Istar;
        RA(:, Col)  = 12;
        Dec(:, Col) = 25 + Istar;
        Mag(:, Col) = 16;
        SN(:, Col)  = 50;
        X(:, Col)   = 10;
        Y(:, Col)   = 10;
    end

    MS = MatchedSources;
    MS.JD = JD;
    MS.addMatrix(RA, 'RA');
    MS.addMatrix(Dec, 'Dec');
    MS.addMatrix(Mag, 'MAG_PSF');
    MS.addMatrix(SN, 'SN');
    MS.addMatrix(X, 'X');
    MS.addMatrix(Y, 'Y');
    MS.addMatrix(X2, 'X2');
    MS.addMatrix(Y2, 'Y2');
    MS.addMatrix(XY, 'XY');
    MS.addMatrix(Chi, 'PSF_CHI2DOF');

    T = lcUtil.searchFastAst(MS, 'SearchMP',false, 'SearchGaia',false);
    if height(T)~=1
        error('The moving chain must be returned as one track');
    end

    ExpectPM = 2.4.*cosd(Dec0);
    if abs(T.PM_RA - ExpectPM)>1e-6 || abs(T.PM_Dec)>1e-6 || abs(T.PM - abs(ExpectPM))>1e-6
        error('Proper motion must be the eastward rate, with the cos(Dec) factor');
    end
    if abs(T.PA - 90)>1e-4
        error('A pure eastward track must have position angle 90 deg');
    end
    if T.Ndet~=Nepoch || T.RMS>1e-3
        error('Every detection of the line must be an inlier');
    end
    if abs(T.MidJD - mean(JD))>1e-9 || abs(T.Epoch - (JD(1)+JD(end)).*0.5)>1e-9
        error('MidJD is the mean inlier time and Epoch is the middle of the visit');
    end
    ExpectRA = RA0 + 9.5.*Step;
    if abs(T.RA - ExpectRA)>1e-8 || abs(T.Dec - Dec0)>1e-8
        error('RA, Dec must be the fitted position at MidJD');
    end
    if any(diff(T.VectorJD{1})<=0) || max(abs(T.VectorJD{1} - JD))>0
        error('VectorJD must be the visit times in increasing order');
    end
    if max(abs(T.VectorRA{1} - (RA0 + (0:Nepoch-1).'.*Step)))>1e-10 || ...
            max(abs(T.VectorMAG_PSF{1} - (18 + 0.01.*(0:Nepoch-1).')))>1e-10 || ...
            max(abs(T.VectorSN{1} - (10 + (1:Nepoch).')))>0 || ...
            max(abs(T.VectorX{1} - (100 + (1:Nepoch).')))>0
        error('Vector columns must follow the inliers in time order');
    end
    if abs(T.X2 - median(1:Nepoch))>1e-10 || abs(T.Y2 - median(11:30))>1e-10 || ...
            abs(T.XY - median(0.01.*(1:Nepoch)))>1e-10 || ...
            abs(T.PSF_CHI2DOF - median(1 + 0.1.*(0:Nepoch-1)))>1e-10
        error('X2, Y2, XY, and PSF_CHI2DOF must be the median of the inliers');
    end
    Pix = int64(celestial.healpix.ang2pix(2.^16, T.RA, T.Dec, ...
        'Type','nested', 'CooUnits','deg', 'UniqueID',true));
    if ~isa(T.UPIX_HIGH, 'int64') || T.UPIX_HIGH~=Pix
        error('UPIX_HIGH must be the nested Nside=2^16 unique index');
    end
    if ~isnan(T.DistMP) || ~isempty(T.VectorDistGaia{1})
        error('Catalog searches that are switched off must leave empty results');
    end

    Quiet = MatchedSources;
    Quiet.JD = JD;
    Quiet.addMatrix(repmat(10, Nepoch, 4), 'RA');
    Quiet.addMatrix(repmat(20, Nepoch, 4), 'Dec');
    T0 = lcUtil.searchFastAst(Quiet, 'SearchMP',false, 'SearchGaia',false);
    if height(T0)~=0 || ~strcmp(T0.Properties.VariableNames{4}, 'UPIX_HIGH') || ...
            ~strcmp(class(T0.UPIX_HIGH), 'int64')
        error('A visit with no orphans must return an empty table with the column types');
    end
end

function searchSatGlints_unitTest()
    % One bright single, one faint single, a two-epoch star, a forced
    % column, and a position with no Dec. Only the bright single and a
    % second single above the cut survive, in time order.
    Nepoch = 6;
    JD = 2460000 + (0:Nepoch-1).';
    Nsrc = 6;
    RA = nan(Nepoch, Nsrc);
    Dec = nan(Nepoch, Nsrc);
    SN = nan(Nepoch, Nsrc);
    Mag = nan(Nepoch, Nsrc);
    MagA = nan(Nepoch, Nsrc);
    X = nan(Nepoch, Nsrc);
    Y = nan(Nepoch, Nsrc);
    X2 = nan(Nepoch, Nsrc);
    Y2 = nan(Nepoch, Nsrc);
    XY = nan(Nepoch, Nsrc);
    Chi = nan(Nepoch, Nsrc);
    Forced = zeros(Nepoch, Nsrc);
    Flags = zeros(Nepoch, Nsrc);

    RA(3,1) = 10;  Dec(3,1) = 20;  SN(3,1) = 25;
    Mag(3,1) = 14; MagA(3,1) = 14.2;
    X(3,1) = 100;  Y(3,1) = 200;
    X2(3,1) = 1.1; Y2(3,1) = 1.2; XY(3,1) = 0.05; Chi(3,1) = 0.9;

    RA(1,2) = 10.1; Dec(1,2) = 20.1; SN(1,2) = 9; Mag(1,2) = 18;

    RA([2,4],3) = 10.2; Dec([2,4],3) = 20.2; SN([2,4],3) = 50;

    RA(5,4) = 10.3; Dec(5,4) = 20.3; SN(5,4) = 40; Forced(:,4) = 1;

    RA(2,5) = 11;  Dec(2,5) = 21;  SN(2,5) = 15;
    Mag(2,5) = 15; MagA(2,5) = 15.5;
    X(2,5) = 30;   Y(2,5) = 40;
    X2(2,5) = 2;   Y2(2,5) = 2.5; XY(2,5) = -0.2; Chi(2,5) = 1.1;

    RA(6,6) = 12; SN(6,6) = 100;

    MS = MatchedSources;
    MS.JD = JD;
    MS.addMatrix(RA, 'RA');
    MS.addMatrix(Dec, 'Dec');
    MS.addMatrix(SN, 'SN');
    MS.addMatrix(Mag, 'MAG_PSF');
    MS.addMatrix(MagA, 'MAG_APER_3');
    MS.addMatrix(X, 'X');
    MS.addMatrix(Y, 'Y');
    MS.addMatrix(X2, 'X2');
    MS.addMatrix(Y2, 'Y2');
    MS.addMatrix(XY, 'XY');
    MS.addMatrix(Chi, 'PSF_CHI2DOF');
    MS.addMatrix(Forced, 'FORCED');
    MS.addMatrix(Flags, 'FLAGS');

    T = lcUtil.searchSatGlints(MS, 'FlagsList',{});
    if height(T)~=2
        error('Only the two single detections above the S/N cut are glints');
    end
    if max(abs(T.JD_Glint - JD([2,3])))>0 || max(abs(T.RA - [11; 10]))>0 || ...
            max(abs(T.Dec - [21; 20]))>0 || max(abs(T.SN - [15; 25]))>0
        error('Glints must be sorted by JD and carry the detection position and SN');
    end
    if T.MAG_PSF(1)~=15 || T.MAG_APER_3(2)~=14.2 || T.X(2)~=100 || ...
            T.X2(2)~=1.1 || T.Y2(1)~=2.5 || T.XY(2)~=0.05 || T.PSF_CHI2DOF(1)~=1.1
        error('Photometry and shape must come from the detection epoch');
    end
    Pix = int64(celestial.healpix.ang2pix(2.^16, T.RA, T.Dec, ...
        'Type','nested', 'CooUnits','deg', 'UniqueID',true));
    if ~isa(T.UPIX_HIGH, 'int64') || any(T.UPIX_HIGH~=Pix)
        error('UPIX_HIGH must be the nested Nside=2^16 unique index');
    end

    Tlow = lcUtil.searchSatGlints(MS, 'FlagsList',{}, 'MinSN',5);
    if height(Tlow)~=3 || Tlow.SN(1)~=9
        error('MinSN must admit the fainter single and still reject the star and the forced column');
    end

    BD = BitDictionary;
    [~, ~, BitDec] = BD.name2bit({'Saturated'});
    Flags(3,1) = BitDec;
    MS.addMatrix(Flags, 'FLAGS');
    Tflag = lcUtil.searchSatGlints(MS, 'BitDic',BD);
    if height(Tflag)~=1 || Tflag.RA~=11
        error('A saturated single detection must be removed');
    end

    Quiet = MatchedSources;
    Quiet.JD = JD;
    Quiet.addMatrix(repmat(10, Nepoch, 2), 'RA');
    Quiet.addMatrix(repmat(20, Nepoch, 2), 'Dec');
    Quiet.addMatrix(repmat(30, Nepoch, 2), 'SN');
    T0 = lcUtil.searchSatGlints(Quiet, 'FlagsList',{});
    if height(T0)~=0 || ~strcmp(T0.Properties.VariableNames{1}, 'JD_Glint') || ...
            ~strcmp(class(T0.UPIX_HIGH), 'int64')
        error('A visit with no single-epoch detections must return an empty table');
    end
end

function [MS, Col] = trendPeriodVisit(JD, Kind)
    % Bright stars are quieter in the aperture. Faint stars are quieter in
    % the PSF. Col.Bright and Col.Faint carry the injected signal.
    Nepoch = numel(JD);
    MidAll = mean(JD);
    Dt = JD - MidAll;
    Nfill = 20;
    Nsrc = 2.*Nfill + 5;
    Col.Bright = Nfill + 1;
    Col.Faint = 2.*Nfill + 2;
    Col.Gappy = Col.Faint + 1;
    Col.Short = Col.Gappy + 1;
    Col.Forced = Col.Short + 1;

    rng(1);
    MagP = nan(Nepoch, Nsrc);
    MagA = nan(Nepoch, Nsrc);
    MagP(:, 1:Nfill) = 12 + 0.25.*randn(Nepoch, Nfill);
    MagA(:, 1:Nfill) = 12 + 0.005.*randn(Nepoch, Nfill);
    MagP(:, Nfill+2:2*Nfill+1) = 17 + 0.005.*randn(Nepoch, Nfill);
    MagA(:, Nfill+2:2*Nfill+1) = 17 + 0.30.*randn(Nepoch, Nfill);

    if strcmp(Kind, 'trend')
        MagP(:, Col.Bright) = 12 + 0.25.*randn(Nepoch, 1);
        MagA(:, Col.Bright) = 12 + 40.*Dt;
        MagP(:, Col.Faint) = 17 + 25.*Dt;
        MagA(:, Col.Faint) = 17 + 0.30.*randn(Nepoch, 1);
        MagP(:, Col.Gappy) = 17.2 + 25.*Dt;
        MagP([5, 6], Col.Gappy) = NaN;
        MagA(:, Col.Gappy) = 17.2 + 0.30.*randn(Nepoch, 1);
    else
        Ftrue = 4./(JD(end) - JD(1));
        Sine = 0.08.*sin(2.*pi.*Ftrue.*(JD - JD(1)));
        MagP(:, Col.Bright) = 12 + 0.20.*randn(Nepoch, 1);
        MagA(:, Col.Bright) = 12 + Sine;
        MagP(:, Col.Faint) = 17 + Sine;
        MagA(:, Col.Faint) = 17 + 0.30.*randn(Nepoch, 1);
        MagP(:, Col.Gappy) = 17.2 + 0.005.*randn(Nepoch, 1);
        MagA(:, Col.Gappy) = 17.2 + 0.30.*randn(Nepoch, 1);
    end

    MagP(1:5, Col.Short) = 17;
    MagA(1:5, Col.Short) = 17;
    MagP(:, Col.Forced) = 17 + 0.01.*randn(Nepoch, 1);
    MagA(:, Col.Forced) = 17.4;

    RA = nan(Nepoch, Nsrc);
    Dec = nan(Nepoch, Nsrc);
    RA(:, 1:Nfill) = 10;
    Dec(:, 1:Nfill) = 20;
    RA(:, Nfill+2:2*Nfill+1) = 11;
    Dec(:, Nfill+2:2*Nfill+1) = 21;
    RA(:, Col.Bright) = 30;  Dec(:, Col.Bright) = 40;
    RA(:, Col.Faint) = 31;   Dec(:, Col.Faint) = 41;
    RA(:, Col.Gappy) = 32;   Dec(:, Col.Gappy) = 42;
    RA(:, Col.Short) = 33;   Dec(:, Col.Short) = 43;
    RA(:, Col.Forced) = 34;  Dec(:, Col.Forced) = 44;
    Forced = zeros(Nepoch, Nsrc);
    Forced(:, Col.Forced) = 1;

    MS = MatchedSources;
    MS.JD = JD;
    MS.addMatrix(RA, 'RA');
    MS.addMatrix(Dec, 'Dec');
    MS.addMatrix(MagP, 'MAG_PSF');
    MS.addMatrix(MagA, 'MAG_APER_3');
    MS.addMatrix(Forced, 'FORCED');
    MS.addMatrix(zeros(Nepoch, Nsrc), 'FLAGS');
end

function searchTrends_unitTest()
    % Aperture carries the bright line. PSF carries the faint line.
    Nepoch = 20;
    JD = 2460000 + (0:Nepoch-1).' .* (20./86400);
    MidAll = mean(JD);
    [MS, Col] = trendPeriodVisit(JD, 'trend');

    T = lcUtil.searchTrends(MS, 'FlagsList',{});
    Ib = T.RA==30;
    If = T.RA==31;
    Ig = T.RA==32;
    if height(T)~=43 || nnz(Ib)~=1 || nnz(If)~=1 || nnz(Ig)~=1 || any(T.RA==33) || any(T.RA==34)
        error('Trends must keep the unforced sources with at least 8 epochs');
    end
    if ~(T.MagCross(1)>12 && T.MagCross(1)<17) || T.UsePSF(Ib)~=0 || T.UsePSF(If)~=1
        error('Bright sources must use the aperture and faint sources the PSF');
    end
    if abs(T.SlopeMAG_BEST(Ib) - 40)>1e-4 || abs(T.MeanMAG_BEST(Ib) - 12)>1e-6 || ...
            abs(T.C1(Ib) - 40)>1e-4 || abs(T.C2(Ib))>1e-2
        error('The bright line must be read from MAG_APER_3, in mag/day about MidJD');
    end
    UseG = true(Nepoch, 1);
    UseG([5, 6]) = false;
    C0gap = 17.2 + 25.*(mean(JD(UseG)) - MidAll);
    if abs(T.SlopeMAG_BEST(If) - 25)>1e-4 || T.UsePSF(Ig)~=1 || ...
            abs(T.SlopeMAG_BEST(Ig) - 25)>1e-4 || abs(T.C0(Ig) - C0gap)>1e-4 || ...
            T.Ndet(Ig)~=Nepoch-2 || abs(T.MidJD(Ig) - mean(JD(UseG)))>0
        error('The faint and gappy lines must be read from MAG_PSF');
    end
    if ~(T.Prob1(Ib)==0 || T.Prob1(Ib)<1e-8)
        error('The aperture line must be significant');
    end
    Pix = int64(celestial.healpix.ang2pix(2.^16, T.RA, T.Dec, ...
        'Type','nested', 'CooUnits','deg', 'UniqueID',true));
    if ~isa(T.UPIX_HIGH, 'int64') || any(T.UPIX_HIGH~=Pix)
        error('UPIX_HIGH must be the nested Nside=2^16 unique index');
    end

    BD = BitDictionary;
    [~, ~, BitDec] = BD.name2bit({'Saturated'});
    Flags = MS.Data.FLAGS;
    Flags(10, Col.Faint) = BitDec;
    MS.addMatrix(Flags, 'FLAGS');
    Tflag = lcUtil.searchTrends(MS, 'BitDic',BD);
    If = Tflag.RA==31;
    if nnz(If)~=1 || Tflag.Ndet(If)~=Nepoch-1 || abs(Tflag.SlopeMAG_BEST(If) - 25)>1e-4
        error('A saturated epoch must leave the fit and the faint slope must remain');
    end

    Quiet = MatchedSources;
    Quiet.JD = JD;
    Quiet.addMatrix(repmat(10, Nepoch, 2), 'RA');
    Quiet.addMatrix(repmat(20, Nepoch, 2), 'Dec');
    Quiet.addMatrix(nan(Nepoch, 2), 'MAG_PSF');
    T0 = lcUtil.searchTrends(Quiet, 'FlagsList',{});
    if height(T0)~=0 || ~ismember('SlopeMAG_BEST', T0.Properties.VariableNames) || ...
            ~strcmp(class(T0.UPIX_HIGH), 'int64')
        error('A visit with no usable light curves must return an empty table');
    end
end

function searchPeriod_unitTest()
    % The bright sine is in the aperture. The faint sine is in the PSF.
    Nepoch = 20;
    JD = 2460000 + (0:Nepoch-1).' .* (20./86400);
    [MS, ~] = trendPeriodVisit(JD, 'period');
    Ftrue = 4./(JD(end) - JD(1));
    Span = JD(end) - JD(1);

    T = lcUtil.searchPeriod(MS, 'FlagsList',{});
    Ib = T.RA==30;
    If = T.RA==31;
    if height(T)~=43 || nnz(Ib)~=1 || nnz(If)~=1 || any(T.RA==33) || any(T.RA==34)
        error('The period search must keep sources with at least 10 epochs');
    end
    if T.UsePSF(Ib)~=0 || T.UsePSF(If)~=1 || ~(T.MagCross(1)>12 && T.MagCross(1)<17)
        error('The period search must use the same bright-aperture and faint-PSF cut');
    end
    if abs(T.Freq1(Ib) - Ftrue)>1./Span || abs(T.Freq1(If) - Ftrue)>1./Span || ...
            T.Power1(Ib)<8 || T.Power1(If)<8 || ~(T.Power1(Ib)>=T.Power2(Ib))
        error('The strongest peak must be the injected sine, with chi-square power');
    end
    if T.Ndet(Ib)~=Nepoch || abs(T.MeanMAG_BEST(If) - 17)>1e-8
        error('Ndet and the mean must describe the magnitudes that entered the spectrum');
    end

    Best = lcUtil.selectMagBest(MS, 'FlagsList',{});
    Tsame = lcUtil.searchTrends(MS, 'FlagsList',{}, 'MagBest',Best);
    Psame = lcUtil.searchPeriod(MS, 'FlagsList',{}, 'MagBest',Best);
    Tdirect = lcUtil.searchTrends(MS, 'FlagsList',{});
    if ~isstruct(Best) || ~isequaln(Tsame, Tdirect) || ~isequaln(Psame, T)
        error('One selectMagBest struct must reproduce the trend and period tables');
    end

    Quiet = MatchedSources;
    Quiet.JD = JD;
    Quiet.addMatrix(repmat(10, Nepoch, 2), 'RA');
    Quiet.addMatrix(repmat(20, Nepoch, 2), 'Dec');
    Quiet.addMatrix(nan(Nepoch, 2), 'MAG_PSF');
    T0 = lcUtil.searchPeriod(Quiet, 'FlagsList',{});
    if height(T0)~=0 || ~ismember('Freq1', T0.Properties.VariableNames) || ...
            ~strcmp(class(T0.UPIX_HIGH), 'int64')
        error('A visit with no usable light curves must return an empty period table');
    end
end

function searchMS_unitTest()
    % One steady source and one single detection. The header values are
    % repeated on every row of every table, including a table with no rows.
    Nepoch = 20;
    JD = 2460000 + (0:Nepoch-1).' .* (20./86400);
    RA = nan(Nepoch, 2);
    Dec = nan(Nepoch, 2);
    Mag = nan(Nepoch, 2);
    SN = nan(Nepoch, 2);
    RA(:,1) = 10;
    Dec(:,1) = 20;
    Mag(:,1) = 15;
    SN(:,1) = 40;
    RA(3,2) = 11;
    Dec(3,2) = 21;
    Mag(3,2) = 16;
    SN(3,2) = 25;

    MS = MatchedSources;
    MS.JD = JD;
    MS.addMatrix(RA, 'RA');
    MS.addMatrix(Dec, 'Dec');
    MS.addMatrix(Mag, 'MAG_PSF');
    MS.addMatrix(Mag, 'MAG_APER_3');
    MS.addMatrix(SN, 'SN');

    Plain = lcUtil.searchMS(MS, 'SearchMP',false, 'SearchGaia',false);
    if ~isstruct(Plain) || ~all(isfield(Plain, {'FastAsteroids','SatGlints','Trends','Period'}))
        error('searchMS must return the four search tables');
    end
    if height(Plain.SatGlints)~=1 || height(Plain.Trends)~=1 || height(Plain.Period)~=1 || ...
            height(Plain.FastAsteroids)~=0
        error('The steady source is a trend and a period, and the single detection is a glint');
    end
    if ~isequaln(Plain.Trends.MagCross, Plain.Period.MagCross) || ...
            Plain.Trends.UsePSF~=Plain.Period.UsePSF
        error('Trends and periods must share one selectMagBest result');
    end
    if ismember('NODE', Plain.Trends.Properties.VariableNames)
        error('Header columns are added only when a header is supplied');
    end

    H = AstroHeader;
    H.replaceVal('NODE', 2);
    H.replaceVal('MOUNT', 'LAST');
    H.replaceVal('CAMNUM', 3);
    H.replaceVal('ID_VISIT', 2460001);
    H.replaceVal('ID_RAW', 99);
    H.replaceVal('PIPEVER', '1.2');
    H.replaceVal('PT_ZP', 25.1);
    H.replaceVal('PT_ARMS', 0.2);

    R = lcUtil.searchMS(MS, 'Header',H, 'SearchMP',false, 'SearchGaia',false);
    Tables = {R.FastAsteroids, R.SatGlints, R.Trends, R.Period};
    for I=1:numel(Tables)
        T = Tables{I};
        if ~all(ismember({'NODE','MOUNT','CAMNUM','ID_VISIT','ID_RAW','PIPEVER','PT_ZP','PT_ARMS','AST_ARMS'}, ...
                T.Properties.VariableNames))
            error('Every table must carry the header keywords');
        end
        if height(T)==0
            continue
        end
        if any(T.NODE~=2) || any(T.MOUNT~="LAST") || any(T.CAMNUM~=3) || ...
                any(T.ID_VISIT~=2460001) || any(T.ID_RAW~=99) || any(T.PIPEVER~="1.2") || ...
                any(abs(T.PT_ZP-25.1)>1e-10) || any(abs(T.PT_ARMS-0.2)>1e-10) || ...
                any(~isnan(T.AST_ARMS))
            error('Header values must be repeated on every row, and a missing key must be NaN');
        end
    end
end
