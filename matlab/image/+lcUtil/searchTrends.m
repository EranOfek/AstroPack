function Table = searchTrends(Obj, Args)
    % Polynomial trends for the sources in one MatchedSources visit.
    %   Each source is tested with a line, a quadratic, and a cubic against
    %   a constant. The statistic is the nested F test. Stars that share an
    %   epoch mask are fitted together. Every source with enough good epochs
    %   is returned, in source order.
    % Input  : - A single MatchedSources object. Epoch is the first dimension.
    %          * ...,key,val,...
    %            'MinNpt' - Minimum number of epochs in the fit. Default is 8.
    %            'FieldPSF' - PSF magnitude column. Default is 'MAG_PSF'.
    %            'FieldAper' - Aperture magnitude column. Default is 'MAG_APER_3'.
    %                   When the column is absent the aperture entries are NaN.
    %            'FlagsList' - Flag bits removed before the fit. Default is
    %                   {'NearEdge','Saturated','NaN','Negative'}.
    %            'BitDic' - BitDictionary. Empty builds one only when FLAGS
    %                   is present. Default is [].
    %            'CooUnits' - Units of RA and Dec in the object. The output
    %                   positions are degrees. Default is 'deg'.
    % Output : - A table, one row per source. Columns are listed in trendNames.
    %            Slopes are magnitudes per day about MidJD. An empty visit
    %            returns the same columns.
    % Author : Eran Ofek (Dec 2026)
    % Example: T = lcUtil.searchTrends(MS);

    arguments
        Obj(1,1) MatchedSources
        Args.MinNpt(1,1) double         = 8;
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
    if ~isfield(Obj.Data, Args.FieldPSF)
        error('searchTrends:NoMag', 'Data.%s is required', Args.FieldPSF);
    end

    MagP = Obj.Data.(Args.FieldPSF);
    [Nepoch, Nsrc] = size(MagP);
    JD = Obj.JD(:);
    if numel(JD)~=Nepoch || max(JD)<2400000
        error('searchTrends:BadJD', 'JD must be a Julian date per epoch');
    end

    HasAper = isfield(Obj.Data, Args.FieldAper);
    Good = isfinite(MagP);
    if HasAper
        Good = Good & isfinite(Obj.Data.(Args.FieldAper));
    end
    if isfield(Obj.Data, 'FLAGS') && ~isempty(Args.FlagsList)
        if isempty(Args.BitDic)
            Args.BitDic = BitDictionary;
        end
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
    MeanP = nan(N,1);  RmsP = nan(N,1);  SlopeP = nan(N,1);
    F1P = nan(N,1);    P1P = nan(N,1);
    F2P = nan(N,1);    P2P = nan(N,1);
    F3P = nan(N,1);    P3P = nan(N,1);
    C0 = nan(N,1);     C1 = nan(N,1);     C2 = nan(N,1);  C3 = nan(N,1);
    MeanA = nan(N,1);  RmsA = nan(N,1);   SlopeA = nan(N,1);
    F1A = nan(N,1);    P1A = nan(N,1);
    F2A = nan(N,1);    P2A = nan(N,1);
    F3A = nan(N,1);    P3A = nan(N,1);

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

        Sp = polyStats(JdE, MagP(Epoch, Col));
        MeanP(Sel) = Sp.Mean;
        RmsP(Sel) = Sp.RMS;
        SlopeP(Sel) = Sp.Slope;
        F1P(Sel) = Sp.F1;  P1P(Sel) = Sp.Prob1;
        F2P(Sel) = Sp.F2;  P2P(Sel) = Sp.Prob2;
        F3P(Sel) = Sp.F3;  P3P(Sel) = Sp.Prob3;
        C0(Sel) = Sp.C0;   C1(Sel) = Sp.C1;
        C2(Sel) = Sp.C2;   C3(Sel) = Sp.C3;

        if HasAper
            Sa = polyStats(JdE, Obj.Data.(Args.FieldAper)(Epoch, Col));
            MeanA(Sel) = Sa.Mean;
            RmsA(Sel) = Sa.RMS;
            SlopeA(Sel) = Sa.Slope;
            F1A(Sel) = Sa.F1;  P1A(Sel) = Sa.Prob1;
            F2A(Sel) = Sa.F2;  P2A(Sel) = Sa.Prob2;
            F3A(Sel) = Sa.F3;  P3A(Sel) = Sa.Prob3;
        end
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

    MeanMAG_PSF = MeanP;
    RMS_PSF = RmsP;
    SlopeMAG_PSF = SlopeP;
    F1_PSF = F1P;  Prob1_PSF = P1P;
    F2_PSF = F2P;  Prob2_PSF = P2P;
    F3_PSF = F3P;  Prob3_PSF = P3P;
    C0_PSF = C0;   C1_PSF = C1;  C2_PSF = C2;  C3_PSF = C3;
    MeanMAG_APER_3 = MeanA;
    RMS_APER_3 = RmsA;
    SlopeMAG_APER_3 = SlopeA;
    F1_APER_3 = F1A;  Prob1_APER_3 = P1A;
    F2_APER_3 = F2A;  Prob2_APER_3 = P2A;
    F3_APER_3 = F3A;  Prob3_APER_3 = P3A;
    ProbMin_PSF = min([P1P, P2P, P3P], [], 2, 'omitnan');
    ProbMin_APER_3 = min([P1A, P2A, P3A], [], 2, 'omitnan');

    Table = table(MidJD, RA, Dec, UPIX_HIGH, Ndet, FLAGS, ...
        MeanMAG_PSF, RMS_PSF, SlopeMAG_PSF, ...
        F1_PSF, Prob1_PSF, F2_PSF, Prob2_PSF, F3_PSF, Prob3_PSF, ...
        C0_PSF, C1_PSF, C2_PSF, C3_PSF, ...
        MeanMAG_APER_3, RMS_APER_3, SlopeMAG_APER_3, ...
        F1_APER_3, Prob1_APER_3, F2_APER_3, Prob2_APER_3, F3_APER_3, Prob3_APER_3, ...
        ProbMin_PSF, ProbMin_APER_3);
    Table.Properties.VariableNames = Names;
end

function Names = trendNames()
    Names = {'MidJD','RA','Dec','UPIX_HIGH','Ndet','FLAGS', ...
             'MeanMAG_PSF','RMS_PSF','SlopeMAG_PSF', ...
             'F1_PSF','Prob1_PSF','F2_PSF','Prob2_PSF','F3_PSF','Prob3_PSF', ...
             'C0_PSF','C1_PSF','C2_PSF','C3_PSF', ...
             'MeanMAG_APER_3','RMS_APER_3','SlopeMAG_APER_3', ...
             'F1_APER_3','Prob1_APER_3','F2_APER_3','Prob2_APER_3','F3_APER_3','Prob3_APER_3', ...
             'ProbMin_PSF','ProbMin_APER_3'};
end

function Table = emptyTable(Names)
    Types = repmat({'double'}, 1, numel(Names));
    Types{4} = 'int64';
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
