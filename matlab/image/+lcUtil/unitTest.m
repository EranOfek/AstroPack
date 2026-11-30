function Result = unitTest()
    % unitTest for the lcUtil package
    % Example: lcUtil.unitTest

    findAstrometricFlare_unitTest();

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
