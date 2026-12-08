function Result = searchMS(Obj, Args)
    % Run the visit searches on one MatchedSources object.
    %   selectMagBest is called once and passed to the trend and period
    %   searches. When Header is an AstroHeader, the keywords in HeadKeys
    %   are read once and added to every table. Each keyword is one value,
    %   repeated for every row.
    % Input  : - A single MatchedSources object.
    %          * ...,key,val,...
    %            'Header' - An AstroHeader. Empty skips the metadata
    %                   columns. Default is [].
    %            'HeadKeys' - Header keywords copied onto every table.
    %                   Default is {'NODE','MOUNT','CAMNUM','ID_VISIT',
    %                   'ID_RAW','PIPEVER','PT_ZP','PT_ARMS','AST_ARMS'}.
    %            'FlagsList' - Flag bits removed before each search.
    %                   Default is {'NearEdge','Saturated','NaN','Negative'}.
    %            'BitDic' - BitDictionary. Empty builds one only when FLAGS
    %                   is present, and that dictionary is shared. Default is [].
    %            'CooUnits' - Units of RA and Dec. Default is 'deg'.
    %            'FieldPSF' - Default is 'MAG_PSF'.
    %            'FieldAper' - Default is 'MAG_APER_3'.
    %            'MagBest' - Struct from lcUtil.selectMagBest. Empty runs
    %                   that choice once here. Default is [].
    %            'MinNpt' - Minimum epochs for the trend fit. Default is 8.
    %            'MinNdet' - Minimum epochs for the periodogram. Default is 10.
    %            'MinSN' - Minimum SN of a glint. Default is 10.
    %            'SNField' - Glint S/N column. Default is 'SN'.
    %            'MaxNdet','MaxTimeDiff','MaxDist','TrackMinNpt','NptFit',
    %            'ThresholdDist' - Passed to searchFastAst. TrackMinNpt is
    %                   that function's MinNpt. Defaults match searchFastAst.
    %            'SearchMP','DistMPRadius','OrbEl','INPOP','GeoPos' -
    %                   Minor-planet match, forwarded to searchFastAst.
    %            'SearchGaia','GaiaRadius','GaiaCat','GaiaUseIndex' -
    %                   Gaia cone search, forwarded to searchFastAst.
    %            'SearchAstFlare' - Also run lcUtil.searchAstrometricFlare and
    %                   left-join its columns onto Merged. Default is true.
    %            'ObsCoo' - [Lon, Lat] of the observatory [deg] for the flare
    %                   search. Empty takes the position from the Header
    %                   (OBSLON/OBSLAT). Default is [].
    %            'LSTType' - Sidereal-time type for the flare search. Default 'm'.
    %            'RemoveCommonMode' - Flare-search common-mode subtraction.
    %                   Default is true.
    %            'MinSrcCommon' - Minimum sources for that subtraction. Default 20.
    %            'AstFlareMaxProb' - Maximum correlation probability (p-value)
    %                   for FlagFlare in the flare search (its FlagMaxProb).
    %                   Default is 1e-3.
    % Output : - A struct with tables FastAsteroids, SatGlints, and Merged.
    %            Merged is the trend and period searches merged per source on
    %            SrcIndex (row set = union of sources; a source absent from one
    %            search gets NaN in that search's columns). When SearchAstFlare
    %            is true the astrometric-flare columns are left-joined onto
    %            Merged on SrcIndex, with its Ndet/FLAGS kept as Ndet_Astrom /
    %            FLAGS_Astrom (different epoch set). Header keywords are columns
    %            of each table.
    % Author : Eran Ofek (Dec 2026)
    % Example: R = lcUtil.searchMS(MS, 'Header',H, 'OrbEl',OrbEl, 'INPOP',INPOP);
    %          % Identify astrometric (colour-refraction) flare candidates in
    %          % R.Merged: the source brightens, becomes bluer, and is refracted
    %          % toward the zenith (along +DparaQ) with no orthogonal shift.
    %          T = R.Merged;
    %          % 1. quality: enough astrometric epochs and clean flags
    %          Q = T.Ndet_Astrom>=10 & T.FLAGS==0 & T.FLAGS_Astrom==0;
    %          % 2. DCR astrometric signature (the core discriminant): a
    %          %    significant, correctly signed (negative) parallactic
    %          %    correlation; no significant orthogonal correlation; and
    %          %    scatter larger along the parallactic axis
    %          A = T.Pval_DparaQ<1e-3 & T.Corr_DparaQ<-0.5 & ...
    %              T.Pval_DperpQ>0.05 & T.Std_DparaQ>T.Std_DperpQ;
    %          % 3. photometric corroboration: a real, non-white brightening
    %          P = T.RangeMAG_BEST>0.15 & T.VN<-1;
    %          Flares = sortrows(T(Q&A&P,:), 'Pval_DparaQ');

    arguments
        Obj(1,1) MatchedSources
        Args.Header                     = [];
        Args.HeadKeys cell             = {'NODE','MOUNT','CAMNUM','ID_VISIT','ID_RAW','PIPEVER','PT_ZP','PT_ARMS','AST_ARMS'};
        Args.FlagsList cell            = {'NearEdge','Saturated','NaN','Negative'};
        Args.BitDic                     = [];
        Args.CooUnits                   = 'deg';
        Args.FieldPSF char              = 'MAG_PSF';
        Args.FieldAper char             = 'MAG_APER_3';
        Args.MagBest                    = [];
        Args.MinNpt(1,1) double         = 8;
        Args.MinNdet(1,1) double        = 10;
        Args.MinSN(1,1) double          = 10;
        Args.SNField char               = 'SN';
        Args.MaxNdet                    = 7;
        Args.MaxTimeDiff                = 7.*20./86400;
        Args.MaxDist                    = 0.03;
        Args.TrackMinNpt                = 8;
        Args.NptFit                     = 3;
        Args.ThresholdDist              = 3;
        Args.SearchMP(1,1) logical      = true;
        Args.DistMPRadius(1,1) double   = 10;
        Args.OrbEl                      = [];
        Args.INPOP                      = [];
        Args.GeoPos                     = [];
        Args.SearchGaia(1,1) logical    = true;
        Args.GaiaRadius(1,1) double     = 5;
        Args.GaiaCat char               = 'GAIADR3';
        Args.GaiaUseIndex(1,1) logical  = true;
        Args.SearchAstFlare(1,1) logical   = true;
        Args.ObsCoo                        = [];
        Args.LSTType char                  = 'm';
        Args.RemoveCommonMode(1,1) logical = true;
        Args.MinSrcCommon(1,1) double      = 20;
        Args.AstFlareMaxProb(1,1) double   = 1e-3;
    end

    if ~isempty(Args.Header) && ~(isa(Args.Header,'AstroHeader') && numel(Args.Header)==1)
        error('searchMS:BadHeader', 'Header must be one AstroHeader');
    end
    if isempty(Args.BitDic) && isfield(Obj.Data, 'FLAGS') && ~isempty(Args.FlagsList)
        Args.BitDic = BitDictionary;
    end
    if isempty(Args.MagBest)
        Args.MagBest = lcUtil.selectMagBest(Obj, ...
            'FieldPSF',Args.FieldPSF, 'FieldAper',Args.FieldAper, ...
            'FlagsList',Args.FlagsList, 'BitDic',Args.BitDic);
    end

    Result.FastAsteroids = lcUtil.searchFastAst(Obj, ...
        'FlagsList',Args.FlagsList, 'BitDic',Args.BitDic, ...
        'MaxNdet',Args.MaxNdet, 'MaxTimeDiff',Args.MaxTimeDiff, ...
        'MaxDist',Args.MaxDist, 'MinNpt',Args.TrackMinNpt, ...
        'NptFit',Args.NptFit, 'ThresholdDist',Args.ThresholdDist, ...
        'CooUnits',Args.CooUnits, ...
        'SearchMP',Args.SearchMP, 'DistMPRadius',Args.DistMPRadius, ...
        'OrbEl',Args.OrbEl, 'INPOP',Args.INPOP, 'GeoPos',Args.GeoPos, ...
        'SearchGaia',Args.SearchGaia, 'GaiaRadius',Args.GaiaRadius, ...
        'GaiaCat',Args.GaiaCat, 'GaiaUseIndex',Args.GaiaUseIndex);
    Result.SatGlints = lcUtil.searchSatGlints(Obj, ...
        'MinSN',Args.MinSN, 'SNField',Args.SNField, ...
        'FlagsList',Args.FlagsList, 'BitDic',Args.BitDic, ...
        'CooUnits',Args.CooUnits);
    Trends = lcUtil.searchTrends(Obj, ...
        'MinNpt',Args.MinNpt, 'MagBest',Args.MagBest, ...
        'FieldPSF',Args.FieldPSF, 'FieldAper',Args.FieldAper, ...
        'FlagsList',Args.FlagsList, 'BitDic',Args.BitDic, ...
        'CooUnits',Args.CooUnits);
    Period = lcUtil.searchPeriod(Obj, ...
        'MinNdet',Args.MinNdet, 'MagBest',Args.MagBest, ...
        'FieldPSF',Args.FieldPSF, 'FieldAper',Args.FieldAper, ...
        'FlagsList',Args.FlagsList, 'BitDic',Args.BitDic, ...
        'CooUnits',Args.CooUnits);
    % Merge the trend and period catalogs on SrcIndex (the MatchedSources
    % column index). The row set is the union of the two source lists: columns
    % shared by both searches are taken from whichever table has the source
    % (they are computed identically, so common sources agree), and each
    % search's own columns are NaN for sources absent from that search.
    Result.Merged = mergeTrendsPeriod(Trends, Period);

    % Add the astrometric chromatic-refraction flare columns, left-joined on
    % SrcIndex. Ndet and FLAGS come from a different epoch set there (they also
    % require a finite, non-zenith position), so they are kept as Ndet_Astrom
    % and FLAGS_Astrom rather than coalesced with the trend/period values.
    % The flare search needs the observatory position (ObsCoo, or OBSLON/OBSLAT
    % from the header). Skip it - rather than losing the whole visit - when
    % neither is available.
    if Args.SearchAstFlare
        if isempty(Args.ObsCoo) && isempty(Args.Header)
            warning('searchMS:NoObsForFlare', ...
                'SearchAstFlare skipped: no ObsCoo and no Header for the observatory position');
        else
            Flare = lcUtil.searchAstrometricFlare(Obj, ...
                'MinNpt',Args.MinNpt, 'MagBest',Args.MagBest, ...
                'FieldPSF',Args.FieldPSF, 'FieldAper',Args.FieldAper, ...
                'FlagsList',Args.FlagsList, 'BitDic',Args.BitDic, ...
                'CooUnits',Args.CooUnits, ...
                'ObsCoo',Args.ObsCoo, 'Header',Args.Header, 'LSTType',Args.LSTType, ...
                'RemoveCommonMode',Args.RemoveCommonMode, 'MinSrcCommon',Args.MinSrcCommon, ...
                'FlagMaxProb',Args.AstFlareMaxProb);
            Result.Merged = addFlareCols(Result.Merged, Flare);
        end
    end

    if ~isempty(Args.Header)
        Meta = Args.Header.getStructKey(Args.HeadKeys, ...
            'UseDict',false, 'CaseSens',false, 'Val2Num',false);
        Result.FastAsteroids = stampHeader(Result.FastAsteroids, Meta, Args.HeadKeys);
        Result.SatGlints     = stampHeader(Result.SatGlints, Meta, Args.HeadKeys);
        Result.Merged        = stampHeader(Result.Merged, Meta, Args.HeadKeys);
    end
end

function M = mergeTrendsPeriod(T, P)
    % Union of the trend and period tables on SrcIndex. Shared columns are
    % coalesced; each table's own columns are filled with the "missing" value
    % (NaN for doubles) for sources that search did not return.
    kT = keyCol(T);
    kP = keyCol(P);
    AllK = union(kT, kP);
    N    = numel(AllK);
    [InT, LocT] = ismember(AllK, kT);
    [InP, LocP] = ismember(AllK, kP);

    M = table();
    M.SrcIndex = AllK(:);
    Vt = T.Properties.VariableNames;
    Vp = P.Properties.VariableNames;

    % trend columns (shared + trend-specific); shared columns also take values
    % from sources that appear only in the period table
    for Iv=1:numel(Vt)
        V = Vt{Iv};
        if strcmp(V, 'SrcIndex'); continue; end
        Col = missingCol(T.(V), N);
        Col(InT) = T.(V)(LocT(InT));
        if any(strcmp(V, Vp))
            OnlyP = InP & ~InT;
            Col(OnlyP) = P.(V)(LocP(OnlyP));
        end
        M.(V) = Col;
    end
    % period-specific columns (those not already taken from the trend table)
    for Iv=1:numel(Vp)
        V = Vp{Iv};
        if strcmp(V, 'SrcIndex') || any(strcmp(V, Vt)); continue; end
        Col = missingCol(P.(V), N);
        Col(InP) = P.(V)(LocP(InP));
        M.(V) = Col;
    end
end

function M = addFlareCols(M, F)
    % Left-join the astrometric-flare table F onto the merged trend/period
    % table M, matching on SrcIndex. Columns of F that already exist in M and
    % mean the same thing (UPIX_HIGH, UsePSF, MagCross) are dropped; a column
    % whose name collides but differs in meaning gets an '_Astrom' suffix
    % (Ndet -> Ndet_Astrom, FLAGS -> FLAGS_Astrom); the rest are added. Sources
    % in M but not in F get the typed-missing value (NaN; false for FlagFlare).
    Drop = {'UPIX_HIGH','UsePSF','MagCross'};
    kM = keyCol(M);
    kF = keyCol(F);
    [In, Loc] = ismember(kM, kF);
    Vf = F.Properties.VariableNames;
    for Iv=1:numel(Vf)
        V = Vf{Iv};
        if strcmp(V, 'SrcIndex') || any(strcmp(V, Drop))
            continue
        end
        Name = V;
        if any(strcmp(V, M.Properties.VariableNames))
            Name = [V, '_Astrom'];   %#ok<AGROW>
        end
        Col = missingCol(F.(V), height(M));
        Col(In) = F.(V)(Loc(In));
        M.(Name) = Col;
    end
end

function K = keyCol(T)
    % SrcIndex column of a search table as a double column ([] if absent).
    if isempty(T) || ~any(strcmp(T.Properties.VariableNames, 'SrcIndex'))
        K = zeros(0,1);
    else
        K = double(T.SrcIndex(:));
    end
end

function Col = missingCol(Proto, N)
    % An N-by-1 column matching Proto's type, filled with its "missing" value.
    if isinteger(Proto)
        Col = zeros(N, 1, 'like', Proto);
    elseif islogical(Proto)
        Col = false(N, 1);
    elseif isstring(Proto)
        Col = strings(N, 1);
    elseif iscell(Proto)
        Col = repmat({''}, N, 1);
    else
        Col = nan(N, 1);
    end
end

function Table = stampHeader(Table, Meta, Keys)
    % Repeat each header value down the table. A missing keyword is NaN.
    N = height(Table);
    Have = fieldnames(Meta);
    for K=1:numel(Keys)
        Val = NaN;
        Hit = strcmpi(Have, Keys{K});
        if any(Hit)
            Val = Meta.(Have{find(Hit,1)});
        end
        Table.(Keys{K}) = columnOf(Val, N);
    end
end

function Col = columnOf(Val, N)
    if iscell(Val)
        if isempty(Val)
            Val = NaN;
        else
            Val = Val{1};
        end
    end
    if isstring(Val)
        if isempty(Val)
            Val = "";
        end
        Col = repmat(Val(1), N, 1);
    elseif isnumeric(Val) || islogical(Val)
        if isempty(Val)
            Val = NaN;
        else
            Val = double(Val(1));
        end
        Col = repmat(Val, N, 1);
    elseif isempty(Val)
        Col = repmat("", N, 1);
    else
        Col = repmat(string(Val), N, 1);
    end
end
