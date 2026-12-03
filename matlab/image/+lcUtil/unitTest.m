function Result = unitTest()
    % unitTest for the lcUtil package
    % Example: lcUtil.unitTest

    findAstrometricFlare_unitTest();
    searchFastAst_unitTest();
    searchSatGlints_unitTest();
    searchTrends_unitTest();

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
    for Iep=1:Nepoch
        RA(Iep, Iep)  = RA0 + (Iep-1).*Step;
        Dec(Iep, Iep) = Dec0;
        Mag(Iep, Iep) = 18 + 0.01.*(Iep-1);
        SN(Iep, Iep)  = 10 + Iep;
        X(Iep, Iep)   = 100 + Iep;
        Y(Iep, Iep)   = 200 + Iep;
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
            T.Y2(1)~=2.5 || T.XY(2)~=0.05 || T.PSF_CHI2DOF(1)~=1.1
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

function searchTrends_unitTest()
    % A constant, a line, the same line with two epochs missing, a source
    % with too few epochs, and a forced column. The first three are returned.
    Nepoch = 20;
    JD = 2460000 + (0:Nepoch-1).' .* (20./86400);
    MidAll = mean(JD);
    Dt = JD - MidAll;
    Line = 15 + 50.*Dt;
    Nsrc = 5;

    Mag = nan(Nepoch, Nsrc);
    Mag(:,1) = 16;
    Mag(:,2) = Line;
    Mag(:,3) = Line;
    Mag([5,6],3) = NaN;
    Mag(1:5,4) = Line(1:5);
    Mag(:,5) = Line;
    Aper = Mag + 0.2;

    RA = ones(Nepoch,1) .* [10, 11, 12, 13, 14];
    Dec = ones(Nepoch,1) .* [20, 21, 22, 23, 24];
    Forced = zeros(Nepoch, Nsrc);
    Forced(:,5) = 1;
    Flags = zeros(Nepoch, Nsrc);

    MS = MatchedSources;
    MS.JD = JD;
    MS.addMatrix(RA, 'RA');
    MS.addMatrix(Dec, 'Dec');
    MS.addMatrix(Mag, 'MAG_PSF');
    MS.addMatrix(Aper, 'MAG_APER_3');
    MS.addMatrix(Forced, 'FORCED');
    MS.addMatrix(Flags, 'FLAGS');

    T = lcUtil.searchTrends(MS, 'FlagsList',{});
    if height(T)~=3 || max(abs(T.RA - [10;11;12]))>0 || max(abs(T.Dec - [20;21;22]))>0
        error('Trends must keep every unforced source with at least 8 epochs, in source order');
    end
    if T.Ndet(1)~=Nepoch || T.Ndet(3)~=Nepoch-2 || abs(T.MidJD(1) - MidAll)>0
        error('Ndet and MidJD must follow the epochs that entered the fit');
    end
    Use3 = true(Nepoch,1);
    Use3([5,6]) = false;
    C0gap = 15 + 50.*(mean(JD(Use3)) - MidAll);
    if abs(T.MeanMAG_PSF(1) - 16)>1e-10 || abs(T.SlopeMAG_PSF(1))>1e-8 || ...
            abs(T.C0_PSF(1) - 16)>1e-10
        error('A constant light curve must have a zero slope and that mean');
    end
    if abs(T.SlopeMAG_PSF(2) - 50)>1e-4 || abs(T.C0_PSF(2) - 15)>1e-6 || ...
            abs(T.C1_PSF(2) - 50)>1e-4 || abs(T.C2_PSF(2))>1e-2 || abs(T.C3_PSF(2))>1
        error('The line coefficients must be in magnitudes per day about MidJD');
    end
    if abs(T.SlopeMAG_PSF(3) - 50)>1e-4 || abs(T.C0_PSF(3) - C0gap)>1e-4 || ...
            abs(T.MidJD(3) - mean(JD(Use3)))>0
        error('A gappy line must be fitted on its own epochs');
    end
    if ~(T.Prob1_PSF(2)==0 || T.Prob1_PSF(2)<1e-8) || ...
            abs(T.SlopeMAG_APER_3(2) - 50)>1e-4 || abs(T.MeanMAG_APER_3(2) - 15.2)>1e-6
        error('The line must be significant in both PSF and aperture magnitudes');
    end
    Pix = int64(celestial.healpix.ang2pix(2.^16, T.RA, T.Dec, ...
        'Type','nested', 'CooUnits','deg', 'UniqueID',true));
    if ~isa(T.UPIX_HIGH, 'int64') || any(T.UPIX_HIGH~=Pix)
        error('UPIX_HIGH must be the nested Nside=2^16 unique index');
    end

    BD = BitDictionary;
    [~, ~, BitDec] = BD.name2bit({'Saturated'});
    Flags(10,2) = BitDec;
    MS.addMatrix(Flags, 'FLAGS');
    Tflag = lcUtil.searchTrends(MS, 'BitDic',BD);
    Iline = Tflag.RA==11;
    if nnz(Iline)~=1 || Tflag.Ndet(Iline)~=Nepoch-1 || abs(Tflag.SlopeMAG_PSF(Iline) - 50)>1e-4
        error('A saturated epoch must leave the fit and the line slope must remain');
    end

    Quiet = MatchedSources;
    Quiet.JD = JD;
    Quiet.addMatrix(repmat(10, Nepoch, 2), 'RA');
    Quiet.addMatrix(repmat(20, Nepoch, 2), 'Dec');
    Quiet.addMatrix(nan(Nepoch, 2), 'MAG_PSF');
    T0 = lcUtil.searchTrends(Quiet, 'FlagsList',{});
    if height(T0)~=0 || ~strcmp(T0.Properties.VariableNames{9}, 'SlopeMAG_PSF') || ...
            ~strcmp(class(T0.UPIX_HIGH), 'int64')
        error('A visit with no usable light curves must return an empty table');
    end
end
