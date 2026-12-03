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
    % Output : - A struct with tables FastAsteroids, SatGlints, Trends, and
    %            Period. Header keywords are columns of each table.
    % Author : Eran Ofek (Dec 2026)
    % Example: R = lcUtil.searchMS(MS, 'Header',H, 'OrbEl',OrbEl, 'INPOP',INPOP);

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
    Result.Trends = lcUtil.searchTrends(Obj, ...
        'MinNpt',Args.MinNpt, 'MagBest',Args.MagBest, ...
        'FieldPSF',Args.FieldPSF, 'FieldAper',Args.FieldAper, ...
        'FlagsList',Args.FlagsList, 'BitDic',Args.BitDic, ...
        'CooUnits',Args.CooUnits);
    Result.Period = lcUtil.searchPeriod(Obj, ...
        'MinNdet',Args.MinNdet, 'MagBest',Args.MagBest, ...
        'FieldPSF',Args.FieldPSF, 'FieldAper',Args.FieldAper, ...
        'FlagsList',Args.FlagsList, 'BitDic',Args.BitDic, ...
        'CooUnits',Args.CooUnits);

    if ~isempty(Args.Header)
        Meta = Args.Header.getStructKey(Args.HeadKeys, ...
            'UseDict',false, 'CaseSens',false, 'Val2Num',false);
        Result.FastAsteroids = stampHeader(Result.FastAsteroids, Meta, Args.HeadKeys);
        Result.SatGlints     = stampHeader(Result.SatGlints, Meta, Args.HeadKeys);
        Result.Trends        = stampHeader(Result.Trends, Meta, Args.HeadKeys);
        Result.Period        = stampHeader(Result.Period, Meta, Args.HeadKeys);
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
