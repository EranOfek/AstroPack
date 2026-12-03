    function Table = searchSatGlints(Obj, Args)
    % Single-epoch detections in one MatchedSources visit.
    %   A glint is a column with exactly one finite position. A flash that
    %   falls inside the match radius of a star is part of that star and is
    %   left for the flare search. A column of forced photometry is skipped.
    %   Detections are not removed when they also lie on an asteroid track,
    %   and detections on a straight line are not grouped here.
    % Input  : - A single MatchedSources object. Epoch is the first dimension.
    %          * ...,key,val,...
    %            'MinSN' - Minimum SN of the detection. Default is 10.
    %            'SNField' - Data column used for the cut and the SN output.
    %                   Default is 'SN'.
    %            'FlagsList' - Flag bits that remove a detection. Default is
    %                   {'NearEdge','Saturated','NaN','Negative'}.
    %            'BitDic' - BitDictionary. Empty builds one only when FLAGS
    %                   is present. Default is [].
    %            'CooUnits' - Units of RA and Dec in the object. The output
    %                   positions are degrees. Default is 'deg'.
    % Output : - A table, one row per glint, sorted by JD_Glint. Columns are
    %            listed in glintNames. An empty visit returns the same columns.
    % Author : Eran Ofek (Dec 2026)
    % Example: T = lcUtil.searchSatGlints(MS);

    arguments
        Obj(1,1) MatchedSources
        Args.MinSN(1,1) double          = 10;
        Args.SNField char               = 'SN';
        Args.FlagsList cell             = {'NearEdge','Saturated','NaN','Negative'};
        Args.BitDic                     = [];
        Args.CooUnits                   = 'deg';
    end

    Names = glintNames();
    if ~isfield(Obj.Data, 'RA') || ~isfield(Obj.Data, 'Dec')
        error('searchSatGlints:NoCoo', 'RA and Dec are required');
    end
    if ~isfield(Obj.Data, Args.SNField)
        error('searchSatGlints:NoSN', 'Data.%s is required for the S/N cut', Args.SNField);
    end

    RA = Obj.Data.RA;
    [Nepoch, Nsrc] = size(RA);
    JD = Obj.JD(:);
    if numel(JD)~=Nepoch || max(JD)<2400000
        error('searchSatGlints:BadJD', 'JD must be a Julian date per epoch');
    end

    Finite = isfinite(RA) & isfinite(Obj.Data.Dec);
    Isrc = find(sum(Finite, 1)==1);
    if isempty(Isrc)
        Table = emptyTable(Names);
        return
    end

    [Iepoch, ~] = find(Finite(:, Isrc));
    Ind = Iepoch + (Isrc(:)-1).*Nepoch;

    SN = Obj.Data.(Args.SNField)(Ind);
    Use = SN>=Args.MinSN;

    if isfield(Obj.Data, 'FORCED')
        Use = Use & forcedIsDetection(Obj.Data.FORCED, Ind, Isrc, Nsrc);
    end
    if isfield(Obj.Data, 'FLAGS') && ~isempty(Args.FlagsList)
        if isempty(Args.BitDic)
            Args.BitDic = BitDictionary;
        end
        Bad = Args.BitDic.findBit(Obj.Data.FLAGS, Args.FlagsList);
        Use = Use & ~Bad(Ind);
    end

    Ind = Ind(Use);
    Iepoch = Iepoch(Use);
    if isempty(Ind)
        Table = emptyTable(Names);
        return
    end

    JD_Glint = JD(Iepoch);
    [JD_Glint, Ord] = sort(JD_Glint);
    Ind = Ind(Ord);

    RA = takeCol(Obj, 'RA', Ind);
    Dec = takeCol(Obj, 'Dec', Ind);
    if ~strcmp(Args.CooUnits, 'deg')
        Factor = convert.angular(Args.CooUnits, 'deg');
        RA = RA.*Factor;
        Dec = Dec.*Factor;
    end
    UPIX_HIGH = int64(celestial.healpix.ang2pix(2.^16, RA, Dec, ...
        'Type','nested', 'CooUnits','deg', 'UniqueID',true));

    X  = takeCol(Obj, 'X', Ind);
    Y  = takeCol(Obj, 'Y', Ind);
    X2 = takeCol(Obj, 'X2', Ind);
    Y2 = takeCol(Obj, 'Y2', Ind);
    XY = takeCol(Obj, 'XY', Ind);
    FLAGS = takeCol(Obj, 'FLAGS', Ind);
    MAG_PSF = takeCol(Obj, 'MAG_PSF', Ind);
    MAGERR_PSF = takeCol(Obj, 'MAGERR_PSF', Ind);
    MAG_APER_3 = takeCol(Obj, 'MAG_APER_3', Ind);
    MAGERR_APER_3 = takeCol(Obj, 'MAGERR_APER_3', Ind);
    SN = takeCol(Obj, Args.SNField, Ind);
    PSF_CHI2DOF = takeCol(Obj, 'PSF_CHI2DOF', Ind);

    Table = table(JD_Glint, RA, Dec, UPIX_HIGH, X, Y, X2, Y2, XY, FLAGS, ...
        MAG_PSF, MAGERR_PSF, MAG_APER_3, MAGERR_APER_3, SN, PSF_CHI2DOF);
    Table.Properties.VariableNames = Names;
end

function Names = glintNames()
    Names = {'JD_Glint','RA','Dec','UPIX_HIGH','X','Y','X2','Y2','XY','FLAGS', ...
             'MAG_PSF','MAGERR_PSF','MAG_APER_3','MAGERR_APER_3','SN','PSF_CHI2DOF'};
end

function Table = emptyTable(Names)
    Types = repmat({'double'}, 1, numel(Names));
    Types{4} = 'int64';
    Table = table('Size',[0, numel(Names)], 'VariableTypes',Types, 'VariableNames',Names);
end

function Use = forcedIsDetection(Forced, Ind, Isrc, Nsrc)
    % FORCED=0 is a real detection. A per-source row is accepted too.
    if isvector(Forced) && numel(Forced)==Nsrc
        Value = Forced(Isrc);
    else
        Value = Forced(Ind);
    end
    Use = isnan(Value) | Value==0;
    Use = Use(:);
end

function Values = takeCol(Obj, Name, Ind)
    if isfield(Obj.Data, Name)
        Values = double(Obj.Data.(Name)(Ind));
        Values = Values(:);
    else
        Values = nan(numel(Ind), 1);
    end
end
