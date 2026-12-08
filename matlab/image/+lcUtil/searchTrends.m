function Table = searchTrends(Obj, Args)
    % Polynomial trends for the sources in one MatchedSources visit.
    %   The light curve is MAG_BEST: MAG_APER_3 brighter than the scatter
    %   crossing, MAG_PSF fainter than it. Each source is tested with a line,
    %   a quadratic, and a cubic against a constant. The statistic is the
    %   nested F test. Stars that share an epoch mask are fitted together.
    %   Every source with enough good epochs is returned, in source order.
    % Input  : - A single MatchedSources object. Epoch is the first dimension.
    %          * ...,key,val,...
    %            'MinNpt' - Minimum number of epochs in the fit. Default is 8.
    %            'MagBest' - Struct from lcUtil.selectMagBest. Empty runs
    %                   that choice here. Default is [].
    %            'FieldPSF' - PSF magnitude column. Default is 'MAG_PSF'.
    %            'FieldAper' - Aperture magnitude column. Default is 'MAG_APER_3'.
    %            'FlagsList' - Flag bits removed before the fit. Default is
    %                   {'NearEdge','Saturated','NaN','Negative'}.
    %            'BitDic' - BitDictionary. Empty builds one only when FLAGS
    %                   is present. Default is [].
    %            'CooUnits' - Units of RA and Dec in the object. The output
    %                   positions are degrees. Default is 'deg'.
    % Output : - A table, one row per source. UsePSF is 1 for MAG_PSF and 0
    %            for MAG_APER_3. Slopes are magnitudes per day about MidJD.
    %            VN is the normalized von Neumann statistic of the MAG_BEST
    %            light curve (timeSeries.stat.vonNeumannStat): ~0 for white
    %            noise, negative for a correlated / variable source.
    %            An empty visit returns the same columns.
    % Author : Eran Ofek (Dec 2026)
    % Example: Best = lcUtil.selectMagBest(MS);
    %          T = lcUtil.searchTrends(MS, 'MagBest',Best);

    arguments
        Obj(1,1) MatchedSources
        Args.MinNpt(1,1) double         = 8;
        Args.MagBest                    = [];
        Args.FieldPSF char              = 'MAG_PSF';
        Args.FieldAper char             = 'MAG_APER_3';
        Args.FlagsList cell             = {'NearEdge','Saturated','NaN','Negative'};
        Args.BitDic                     = [];
        Args.CooUnits                   = 'deg';
    end

    Names = trendNames();
    if ~isfield(Obj.Data, 'RA') || ~isfield(Obj.Data, 'Dec')
        error('searchTrends:NoCoo', 'RA and Dec are required');
    end

    JD = Obj.JD(:);
    if isfield(Obj.Data, 'FLAGS') && ~isempty(Args.FlagsList) && isempty(Args.BitDic)
        Args.BitDic = BitDictionary;
    end
    if isempty(Args.MagBest)
        [Mag, UseAll, MagCrossVal] = lcUtil.selectMagBest(Obj, ...
            'FieldPSF',Args.FieldPSF, 'FieldAper',Args.FieldAper, ...
            'FlagsList',Args.FlagsList, 'BitDic',Args.BitDic);
    else
        [Mag, UseAll, MagCrossVal] = lcUtil.selectMagBest(Obj, 'MagBest',Args.MagBest);
    end
    [Nepoch, Nsrc] = size(Mag);
    if numel(JD)~=Nepoch || max(JD)<2400000
        error('searchTrends:BadJD', 'JD must be a Julian date per epoch');
    end

    Good = isfinite(Mag);
    if isfield(Obj.Data, 'FLAGS') && ~isempty(Args.FlagsList)
        Good = Good & ~Args.BitDic.findBit(Obj.Data.FLAGS, Args.FlagsList);
    end
    if isfield(Obj.Data, 'FORCED')
        Good(:, sourceIsForced(Obj.Data.FORCED, Nepoch, Nsrc)) = false;
    end

    Isrc = find(sum(Good, 1) >= Args.MinNpt);
    N = numel(Isrc);
    if N==0
        Table = emptyTable(Names);
        return
    end

    [~, ~, Grp] = unique(Good(:, Isrc).', 'rows');
    MidJD = nan(N,1);
    RA = nan(N,1);
    Dec = nan(N,1);
    Ndet = zeros(N,1);
    FLAGS = nan(N,1);
    MeanB = nan(N,1);
    RmsB = nan(N,1);
    SlopeB = nan(N,1);
    F1 = nan(N,1);  Prob1 = nan(N,1);
    F2 = nan(N,1);  Prob2 = nan(N,1);
    F3 = nan(N,1);  Prob3 = nan(N,1);
    C0 = nan(N,1);  C1 = nan(N,1);  C2 = nan(N,1);  C3 = nan(N,1);

    Ngrp = max(Grp);
    for Ig=1:Ngrp
        Sel = find(Grp==Ig);
        Col = Isrc(Sel);
        Epoch = find(Good(:, Col(1)));
        JdE = JD(Epoch);
        Ndet(Sel) = numel(Epoch);
        MidJD(Sel) = mean(JdE);
        RA(Sel) = median(Obj.Data.RA(Epoch, Col), 1, 'omitnan').';
        Dec(Sel) = median(Obj.Data.Dec(Epoch, Col), 1, 'omitnan').';
        FLAGS(Sel) = orFlags(Obj, Epoch, Col);

        S = polyStats(JdE, Mag(Epoch, Col));
        MeanB(Sel) = S.Mean;
        RmsB(Sel) = S.RMS;
        SlopeB(Sel) = S.Slope;
        F1(Sel) = S.F1;  Prob1(Sel) = S.Prob1;
        F2(Sel) = S.F2;  Prob2(Sel) = S.Prob2;
        F3(Sel) = S.F3;  Prob3(Sel) = S.Prob3;
        C0(Sel) = S.C0;  C1(Sel) = S.C1;
        C2(Sel) = S.C2;  C3(Sel) = S.C3;
    end

    if ~strcmp(Args.CooUnits, 'deg')
        Factor = convert.angular(Args.CooUnits, 'deg');
        RA = RA.*Factor;
        Dec = Dec.*Factor;
    end
    UPIX_HIGH = zeros(N, 1, 'int64');
    Ok = isfinite(RA) & isfinite(Dec);
    if any(Ok)
        Pix = int64(celestial.healpix.ang2pix(2.^16, RA(Ok), Dec(Ok), ...
            'Type','nested', 'CooUnits','deg', 'UniqueID',true));
        UPIX_HIGH(Ok) = Pix(:);
    end

    % von Neumann statistic (normalized; << 0 flags a correlated / variable
    % light curve), per source on the masked MAG_BEST series - the same good
    % epochs the trend fit uses. timeSeries.stat.vonNeumannStat omits NaN.
    MagVN = Mag(:, Isrc);
    MagVN(~Good(:, Isrc)) = NaN;
    VN = timeSeries.stat.vonNeumannStat(MagVN, 1, true).';

    SrcIndex = Isrc(:);   % MatchedSources column index of each source (merge key)
    UsePSF = UseAll(Isrc).';
    MagCross = repmat(MagCrossVal, N, 1);
    MeanMAG_BEST = MeanB;
    RMS_MAG_BEST = RmsB;
    SlopeMAG_BEST = SlopeB;
    ProbMin = min([Prob1, Prob2, Prob3], [], 2, 'omitnan');

    Table = table(SrcIndex, MidJD, RA, Dec, UPIX_HIGH, Ndet, FLAGS, UsePSF, MagCross, ...
        MeanMAG_BEST, RMS_MAG_BEST, SlopeMAG_BEST, VN, ...
        F1, Prob1, F2, Prob2, F3, Prob3, ...
        C0, C1, C2, C3, ProbMin);
    Table.Properties.VariableNames = Names;
end

function Names = trendNames()
    Names = {'SrcIndex','MidJD','RA','Dec','UPIX_HIGH','Ndet','FLAGS','UsePSF','MagCross', ...
             'MeanMAG_BEST','RMS_MAG_BEST','SlopeMAG_BEST','VN', ...
             'F1','Prob1','F2','Prob2','F3','Prob3', ...
             'C0','C1','C2','C3','ProbMin'};
end

function Table = emptyTable(Names)
    Types = repmat({'double'}, 1, numel(Names));
    Types{strcmp(Names,'UPIX_HIGH')} = 'int64';   % by name, so column order can change
    Table = table('Size',[0, numel(Names)], 'VariableTypes',Types, 'VariableNames',Names);
end

function IsF = sourceIsForced(F, Nepoch, Nsrc)
    % A source is forced when its first finite FORCED value is 1.
    if isvector(F) && numel(F)==Nsrc
        IsF = F(:).'==1;
        return
    end
    if ~isequal(size(F), [Nepoch, Nsrc])
        error('searchTrends:BadForced', 'FORCED must match the magnitude matrix or be one value per source');
    end
    Finite = isfinite(F);
    Has = any(Finite, 1);
    [~, Row] = max(Finite, [], 1);
    Ind = Row + (0:Nsrc-1).*Nepoch;
    Val = nan(1, Nsrc);
    Val(Has) = F(Ind(Has));
    IsF = Val==1;
end

function Values = orFlags(Obj, Epoch, Col)
    if ~isfield(Obj.Data, 'FLAGS')
        Values = nan(numel(Col), 1);
        return
    end
    Acc = zeros(1, numel(Col), 'uint64');
    for Ie=1:numel(Epoch)
        Row = uint64(Obj.Data.FLAGS(Epoch(Ie), Col));
        Acc = bitor(Acc, reshape(Row, 1, []));
    end
    Values = double(Acc(:));
end

function S = polyStats(JD, Mag)
    % F tests of orders 1, 2, and 3 against a constant, and the cubic
    % coefficients in magnitudes per day about the mean epoch.
    N = size(Mag, 2);
    JD = JD(:);
    Mid = mean(JD);
    Scale = max(abs(JD - Mid));
    S.Mean = nan(N,1);
    S.RMS = nan(N,1);
    S.Slope = nan(N,1);
    S.F1 = nan(N,1);  S.Prob1 = nan(N,1);
    S.F2 = nan(N,1);  S.Prob2 = nan(N,1);
    S.F3 = nan(N,1);  S.Prob3 = nan(N,1);
    S.C0 = nan(N,1);  S.C1 = nan(N,1);
    S.C2 = nan(N,1);  S.C3 = nan(N,1);
    if Scale==0
        S.Mean = mean(Mag, 1).';
        S.RMS = std(Mag, 0, 1).';
        S.C0 = S.Mean;
        return
    end

    R = timeSeries.fit.fitPolyHyp(JD, Mag, ...
        'PolyDeg',{[0], [0 1], [0 1 2], [0 1 2 3]}, ...
        'SubtractMeanT',true, 'NormT',true, ...
        'CalcProb',true, 'HypMethod','f');
    S.Mean = R(1).Par(1,:).';
    S.RMS = R(1).ResidStd(:);
    S.Slope = R(2).Par(2,:).' ./ Scale;
    S.F1 = R(2).F(:);  S.Prob1 = R(2).Prob(:);
    S.F2 = R(3).F(:);  S.Prob2 = R(3).Prob(:);
    S.F3 = R(4).F(:);  S.Prob3 = R(4).Prob(:);
    S.C0 = R(4).Par(1,:).';
    S.C1 = R(4).Par(2,:).' ./ Scale;
    S.C2 = R(4).Par(3,:).' ./ Scale.^2;
    S.C3 = R(4).Par(4,:).' ./ Scale.^3;
end
