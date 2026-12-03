function Table = searchFastAst(Obj, Args)
    % Search one MatchedSources visit for fast-moving asteroids.
    %   Orphan detections are linked and fitted by imUtil.asteroids.fitFastMotion.
    %   Each returned track is one row. X2, Y2, XY, and PSF_CHI2DOF are the
    %   median of the inliers. Vector columns are cells sorted by
    %   increasing JD. The minor-planet match is one call for the whole
    %   visit. Gaia is one cone per track, covering the fitted segment.
    % Input  : - A single MatchedSources object.
    %          * ...,key,val,...
    %            'FlagsList' - Flag bits removed before the search.
    %                   Default is {'NearEdge','Saturated','NaN','Negative'}.
    %            'BitDic' - BitDictionary. Empty builds one only when FLAGS
    %                   is present. Default is [].
    %            'MaxNdet','MaxTimeDiff','MaxDist','MinNpt','NptFit',
    %            'ThresholdDist' - Passed to fitFastMotion. Defaults are
    %                   that function's defaults.
    %            'CooUnits' - Default is 'deg'.
    %            'SearchMP' - Match tracks to known minor planets.
    %                   Default is true.
    %            'DistMPRadius' - Match radius [arcsec]. Default is 10.
    %            'OrbEl' - celestial.OrbitalEl. Empty loads the default
    %                   file inside the match. Pass it in when calling
    %                   this function on many visits.
    %            'INPOP' - celestial.INPOP. Empty loads the default.
    %            'GeoPos' - [Lon(rad), Lat(rad), Height(m)]. Empty is
    %                   geocentric. Default is [].
    %            'SearchGaia' - Search Gaia DR3 near each track.
    %                   Default is true.
    %            'GaiaRadius' - Stars whose nearest point on the fitted
    %                   segment is within this radius [arcsec] are kept.
    %                   Default is 5.
    %            'GaiaCat' - catsHTM catalog name. Default is 'GAIADR3'.
    %            'GaiaUseIndex' - Use the HTM index inside the cone search.
    %                   Default is true.
    % Output : - A table, one row per track. See the column list in the
    %            body of emptyTable. Vector cells are empty when a column
    %            is missing or a search is switched off.
    % Author : Eran Ofek (Dec 2026)
    % Example: T = lcUtil.searchFastAst(MS, 'OrbEl',OrbEl, 'INPOP',INPOP);

    arguments
        Obj(1,1) MatchedSources
        Args.FlagsList cell            = {'NearEdge','Saturated','NaN','Negative'};
        Args.BitDic                     = [];
        Args.MaxNdet                    = 7;
        Args.MaxTimeDiff                = 7.*20./86400;
        Args.MaxDist                    = 0.03;
        Args.MinNpt                     = 8;
        Args.NptFit                     = 3;
        Args.ThresholdDist              = 3;
        Args.CooUnits                   = 'deg';
        Args.SearchMP(1,1) logical      = true;
        Args.DistMPRadius(1,1) double   = 10;
        Args.OrbEl                      = [];
        Args.INPOP                      = [];
        Args.GeoPos                     = [];
        Args.SearchGaia(1,1) logical    = true;
        Args.GaiaRadius(1,1) double     = 5;
        Args.GaiaCat char               = 'GAIADR3';
        Args.GaiaUseIndex(1,1) logical  = true;
    end

    Names = fastAstNames();
    FlagGood = detectionMask(Obj, Args.BitDic, Args.FlagsList);

    Tracks = imUtil.asteroids.fitFastMotion(Obj.JD, Obj.Data.RA, Obj.Data.Dec, ...
        'DimEpoch',Obj.DimEpoch, ...
        'FlagGood',FlagGood, ...
        'MaxNdet',Args.MaxNdet, ...
        'MaxTimeDiff',Args.MaxTimeDiff, ...
        'MaxDist',Args.MaxDist, ...
        'CooUnits',Args.CooUnits, ...
        'NptFit',Args.NptFit, ...
        'MinNpt',Args.MinNpt, ...
        'ThresholdDist',Args.ThresholdDist);

    N = numel(Tracks);
    if N==0
        Table = emptyTable(Names);
        return
    end

    Ang = convert.angular(Args.CooUnits, 'rad');
    MidJD  = zeros(N,1);
    RA     = zeros(N,1);
    Dec    = zeros(N,1);
    PM_RA  = zeros(N,1);
    PM_Dec = zeros(N,1);
    Ndet   = zeros(N,1);
    RMS    = zeros(N,1);
    Epoch  = zeros(N,1);
    VectorJD = cell(N,1);
    VectorRA = cell(N,1);
    VectorDec = cell(N,1);
    VectorFitRA = cell(N,1);
    VectorFitDec = cell(N,1);
    VectorMAG_PSF = cell(N,1);
    VectorMAG_APER_3 = cell(N,1);
    VectorMAGERR_PSF = cell(N,1);
    VectorMAGERR_APER_3 = cell(N,1);
    VectorSN = cell(N,1);
    VectorFLAGS = cell(N,1);
    X2 = nan(N,1);
    Y2 = nan(N,1);
    XY = nan(N,1);
    PSF_CHI2DOF = nan(N,1);
    VectorX = cell(N,1);
    VectorY = cell(N,1);
    VectorDistGaia = cell(N,1);
    VectorMagBpGaia = cell(N,1);

    for K=1:N
        JD = Tracks(K).JD(:);
        [JD, Ord] = sort(JD);
        Ind = Tracks(K).Ind(:);
        Ind = Ind(Ord);
        Px = Tracks(K).ParX(:);
        Py = Tracks(K).ParY(:);
        MidJD(K) = mean(JD);
        Epoch(K) = Tracks(K).Epoch;
        Ndet(K)  = numel(JD);
        RMS(K)   = Tracks(K).RMS;

        Rel = JD - Epoch(K);
        FitRA  = polyval(flipud(Px)./Ang, Rel);
        FitDec = polyval(flipud(Py)./Ang, Rel);
        RelMid = MidJD(K) - Epoch(K);
        RA(K)  = polyval(flipud(Px)./Ang, RelMid);
        Dec(K) = polyval(flipud(Py)./Ang, RelMid);

        DecMeas = Tracks(K).Dec(:);
        DecRad = median(DecMeas(Ord)).*Ang;
        PM_RA(K)  = Px(2).*cos(DecRad)./Ang;
        PM_Dec(K) = Py(2)./Ang;

        MeasRA = Tracks(K).RA(:);
        VectorJD{K}     = JD;
        VectorRA{K}     = MeasRA(Ord);
        VectorDec{K}    = DecMeas(Ord);
        VectorFitRA{K}  = FitRA(:);
        VectorFitDec{K} = FitDec(:);
        VectorMAG_PSF{K}       = takeCol(Obj, 'MAG_PSF', Ind);
        VectorMAG_APER_3{K}    = takeCol(Obj, 'MAG_APER_3', Ind);
        VectorMAGERR_PSF{K}    = takeCol(Obj, 'MAGERR_PSF', Ind);
        VectorMAGERR_APER_3{K} = takeCol(Obj, 'MAGERR_APER_3', Ind);
        VectorSN{K}     = takeCol(Obj, 'SN', Ind);
        VectorFLAGS{K}  = takeCol(Obj, 'FLAGS', Ind);
        VectorX{K}      = takeCol(Obj, 'X', Ind);
        VectorY{K}      = takeCol(Obj, 'Y', Ind);
        X2(K)          = median(takeCol(Obj, 'X2', Ind), 'omitnan');
        Y2(K)          = median(takeCol(Obj, 'Y2', Ind), 'omitnan');
        XY(K)          = median(takeCol(Obj, 'XY', Ind), 'omitnan');
        PSF_CHI2DOF(K) = median(takeCol(Obj, 'PSF_CHI2DOF', Ind), 'omitnan');

        if Args.SearchGaia
            [VectorDistGaia{K}, VectorMagBpGaia{K}] = gaiaNearTrack( ...
                FitRA, FitDec, MidJD(K), Args.GaiaRadius, Args.GaiaCat, Args.GaiaUseIndex);
        else
            VectorDistGaia{K}  = zeros(0,1);
            VectorMagBpGaia{K} = zeros(0,1);
        end
    end

    PM = hypot(PM_RA, PM_Dec);
    PA = atan2d(PM_RA, PM_Dec);
    UPIX_HIGH = int64(celestial.healpix.ang2pix(2.^16, RA, Dec, ...
        'Type','nested', 'CooUnits','deg', 'UniqueID',true));

    if Args.SearchMP
        DistMP = minorPlanetDist(RA, Dec, MidJD, Args);
    else
        DistMP = nan(N,1);
    end

    Table = table(MidJD, RA, Dec, UPIX_HIGH, PM_RA, PM_Dec, PM, PA, Ndet, RMS, Epoch, DistMP, ...
        X2, Y2, XY, PSF_CHI2DOF, ...
        VectorJD, VectorRA, VectorDec, VectorFitRA, VectorFitDec, ...
        VectorMAG_PSF, VectorMAG_APER_3, VectorMAGERR_PSF, VectorMAGERR_APER_3, ...
        VectorSN, VectorFLAGS, VectorX, VectorY, VectorDistGaia, VectorMagBpGaia);
    Table.Properties.VariableNames = Names;
end

function Names = fastAstNames()
    Names = {'MidJD','RA','Dec','UPIX_HIGH','PM_RA','PM_Dec','PM','PA', ...
             'Ndet','RMS','Epoch','DistMP', ...
             'X2','Y2','XY','PSF_CHI2DOF', ...
             'VectorJD','VectorRA','VectorDec','VectorFitRA','VectorFitDec', ...
             'VectorMAG_PSF','VectorMAG_APER_3','VectorMAGERR_PSF','VectorMAGERR_APER_3', ...
             'VectorSN','VectorFLAGS','VectorX','VectorY', ...
             'VectorDistGaia','VectorMagBpGaia'};
end

function Table = emptyTable(Names)
    Types = repmat({'double'}, 1, numel(Names));
    Types{4} = 'int64';
    for I=1:numel(Names)
        if startsWith(Names{I}, 'Vector')
            Types{I} = 'cell';
        end
    end
    Table = table('Size',[0, numel(Names)], 'VariableTypes',Types, 'VariableNames',Names);
end

function FlagGood = detectionMask(Obj, BitDic, FlagsList)
    % Per-epoch mask. Empty means fitFastMotion keeps every finite detection.
    if ~isfield(Obj.Data, 'FLAGS') || isempty(FlagsList)
        FlagGood = [];
        return
    end
    if isempty(BitDic)
        BitDic = BitDictionary;
    end
    FlagGood = ~BitDic.findBit(Obj.Data.FLAGS, FlagsList);
end

function Values = takeCol(Obj, Name, Ind)
    if isfield(Obj.Data, Name)
        Values = Obj.Data.(Name)(Ind);
        Values = Values(:);
    else
        Values = nan(numel(Ind), 1);
    end
end

function Dist = minorPlanetDist(RA, Dec, MidJD, Args)
    % One match2solarSystem call for the visit. Each track keeps its own
    % MidJD, so a fast object is not compared to an ephemeris from another
    % time. OrbEl and INPOP are loaded once inside that call.
    N = numel(RA);
    CenRA  = mean(RA);
    CenDec = mean(Dec);
    SepDeg = hypot((RA - CenRA).*cosd(CenDec), Dec - CenDec);
    FovDeg = max(SepDeg) + Args.DistMPRadius./3600 + 0.02;

    for K=1:N
        Cat(K) = AstroCatalog({[RA(K), Dec(K)]}, 'ColNames',{'RA','Dec'});
        Cat(K).JD = MidJD(K);
    end
    [~, ~, Cat] = imProc.match.match2solarSystem(Cat, ...
        'GeoPos',Args.GeoPos, ...
        'OrbEl',Args.OrbEl, ...
        'INPOP',Args.INPOP, ...
        'SearchRadius',Args.DistMPRadius, ...
        'SearchRadiusUnits','arcsec', ...
        'RA',CenRA, ...
        'Dec',CenDec, ...
        'FOV_Radius',FovDeg, ...
        'InCooUnits','deg');
    Dist = nan(N,1);
    for K=1:N
        One = getCol(Cat(K), 'DistMP');
        Dist(K) = One(1);
    end
end

function [Dist, MagBp] = gaiaNearTrack(FitRA, FitDec, MidJD, RadiusArcsec, CatName, UseIndex)
    % Gaia stars whose closest approach to the fitted segment is within RadiusArcsec.
    Dist  = zeros(0,1);
    MagBp = zeros(0,1);

    FitRA = FitRA(:);
    FitDec = FitDec(:);
    RA0 = (FitRA(1) + FitRA(end)).*0.5;
    Dec0 = (FitDec(1) + FitDec(end)).*0.5;
    East = (FitRA([1, end]) - RA0).*cosd(Dec0).*3600;
    North = (FitDec([1, end]) - Dec0).*3600;
    A = [East(1); North(1)];
    B = [East(2); North(2)];
    Len = hypot(B(1)-A(1), B(2)-A(2));
    ConeRadius = 0.5.*Len + RadiusArcsec + 1;

    ColsWanted = {'RA','Dec','PMRA','PMDec','Epoch','phot_bp_mean_mag'};
    [Cat, Cols, Units] = catsHTM.cone_search(CatName, RA0.*pi./180, Dec0.*pi./180, ConeRadius, ...
        'Columns',ColsWanted, 'OutType','mat', 'UseIndex',UseIndex);
    if isempty(Cat)
        return
    end

    RA  = convert.angular(unitOr(Units, Cols, 'RA', 'rad'), 'deg', colOf(Cat, Cols, 'RA'));
    Dec = convert.angular(unitOr(Units, Cols, 'Dec', 'rad'), 'deg', colOf(Cat, Cols, 'Dec'));
    [RA, Dec] = propGaia(RA, Dec, ...
        colOf(Cat, Cols, 'PMRA'), colOf(Cat, Cols, 'PMDec'), ...
        colOf(Cat, Cols, 'Epoch'), unitOr(Units, Cols, 'PMRA', 'mas/yr'), ...
        unitOr(Units, Cols, 'Epoch', ''), MidJD);

    StarEast = (RA - RA0).*cosd(Dec0).*3600;
    StarNorth = (Dec - Dec0).*3600;
    Dist = distToSegment([StarEast.'; StarNorth.'], A, B);
    MagBp = colOf(Cat, Cols, 'phot_bp_mean_mag');
    Keep = Dist<=RadiusArcsec & isfinite(Dist);
    Dist = Dist(Keep);
    MagBp = MagBp(Keep);
    [Dist, Ord] = sort(Dist);
    MagBp = MagBp(Ord);
    Dist = Dist(:);
    MagBp = MagBp(:);
end

function [RA, Dec] = propGaia(RA, Dec, PMRA, PMDec, Epoch, PmUnit, EpochUnit, MidJD)
    % PMRA includes cos(Dec). A missing epoch leaves the catalog position.
    if isempty(Epoch) || all(~isfinite(Epoch))
        return
    end
    PMRA(~isfinite(PMRA)) = 0;
    PMDec(~isfinite(PMDec)) = 0;
    if contains(PmUnit, '/')
        PMRA = convert.proper_motion(PmUnit, 'mas/yr', PMRA);
        PMDec = convert.proper_motion(PmUnit, 'mas/yr', PMDec);
    end
    if isempty(EpochUnit)
        if median(Epoch, 'omitnan') < 10000
            EpochUnit = 'J';
        else
            EpochUnit = 'JD';
        end
    elseif any(strcmpi(EpochUnit, {'yr','year','years'}))
        EpochUnit = 'J';
    end
    EpochJD = convert.time(Epoch, EpochUnit, 'JD');
    EpochJD = EpochJD(:);
    DT = (MidJD - EpochJD)./365.25;
    RA  = RA  + DT.*(PMRA./3.6e6)./cosd(Dec);
    Dec = Dec + DT.*(PMDec./3.6e6);
end

function U = unitOr(Units, Cols, Name, Default)
    U = Default;
    if ~iscell(Units)
        return
    end
    I = find(strcmp(Cols, Name), 1);
    if ~isempty(I) && I<=numel(Units) && (ischar(Units{I}) || isstring(Units{I})) && strlength(Units{I})>0
        U = char(Units{I});
    end
end

function Values = colOf(Cat, Cols, Name)
    I = find(strcmp(Cols, Name), 1);
    if isempty(I)
        Values = nan(size(Cat,1), 1);
    else
        Values = Cat(:, I);
        Values = Values(:);
    end
end

function Dist = distToSegment(P, A, B)
    % P is 2 x N in arcsec. A and B are the segment ends.
    AB = B - A;
    L2 = AB(1).^2 + AB(2).^2;
    if L2==0
        Dist = hypot(P(1,:) - A(1), P(2,:) - A(2));
    else
        T = ((P(1,:) - A(1)).*AB(1) + (P(2,:) - A(2)).*AB(2))./L2;
        T = min(max(T, 0), 1);
        Dist = hypot(P(1,:) - (A(1) + T.*AB(1)), P(2,:) - (A(2) + T.*AB(2)));
    end
    Dist = Dist(:);
end
