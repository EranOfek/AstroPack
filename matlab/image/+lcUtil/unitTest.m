function Result = unitTest()
    % unitTest for the lcUtil package
    % Example: lcUtil.unitTest

    findAstrometricFlare_unitTest();
    searchFastAst_unitTest();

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
