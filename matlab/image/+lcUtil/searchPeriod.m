function Table = searchPeriod(Obj, Args)
    % Periodogram of MAG_BEST for one MatchedSources visit.
    %   Brighter than the PSF/aperture scatter crossing, the light curve is
    %   MAG_APER_3. Fainter than the crossing, it is MAG_PSF. The spectrum
    %   is timeSeries.period.periodmulti_norm, scaled so the power is a
    %   chi-square with 2 degrees of freedom. The frequency grid runs from
    %   0 to the Nyquist frequency 1/(2*DT), in steps of 1/(5*TimeSpan).
    %   DT is the median spacing of the visit.
    % Input  : - A single MatchedSources object. Epoch is the first dimension.
    %          * ...,key,val,...
    %            'MinNdet' - Minimum epochs in the spectrum. Default is 10.
    %            'MagBest' - Struct from lcUtil.selectMagBest. Empty runs
    %                   that choice here. Default is [].
    %            'FieldPSF' - Default is 'MAG_PSF'.
    %            'FieldAper' - Default is 'MAG_APER_3'.
    %            'FlagsList' - Flag bits removed before the spectrum.
    %                   Default is {'NearEdge','Saturated','NaN','Negative'}.
    %            'BitDic' - BitDictionary. Empty builds one only when FLAGS
    %                   is present. Default is [].
    %            'CooUnits' - Units of RA and Dec. Output positions are
    %                   degrees. Default is 'deg'.
    % Output : - A table, one row per source with at least MinNdet epochs,
    %            in source order. UsePSF is 1 for MAG_PSF and 0 for
    %            MAG_APER_3. Frequencies are cycles per day. Power1 is the
    %            strongest peak. An empty visit returns the same columns.
    % Author : Eran Ofek (Dec 2026)
    % Example: Best = lcUtil.selectMagBest(MS);
    %          P = lcUtil.searchPeriod(MS, 'MagBest',Best);

    arguments
        Obj(1,1) MatchedSources
        Args.MinNdet(1,1) double        = 10;
        Args.MagBest                    = [];
        Args.FieldPSF char              = 'MAG_PSF';
        Args.FieldAper char             = 'MAG_APER_3';
        Args.FlagsList cell             = {'NearEdge','Saturated','NaN','Negative'};
        Args.BitDic                     = [];
        Args.CooUnits                   = 'deg';
    end

    Names = periodNames();
    if ~isfield(Obj.Data, 'RA') || ~isfield(Obj.Data, 'Dec')
        error('searchPeriod:NoCoo', 'RA and Dec are required');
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
        error('searchPeriod:BadJD', 'JD must be a Julian date per epoch');
    end

    Good = isfinite(Mag);
    if isfield(Obj.Data, 'FLAGS') && ~isempty(Args.FlagsList)
        Good = Good & ~Args.BitDic.findBit(Obj.Data.FLAGS, Args.FlagsList);
    end
    if isfield(Obj.Data, 'FORCED')
        Good(:, sourceIsForced(Obj.Data.FORCED, Nepoch, Nsrc)) = false;
    end

    Isrc = find(sum(Good, 1) >= Args.MinNdet);
    N = numel(Isrc);
    if N==0
        Table = emptyTable(Names);
        return
    end

    MagK = Mag(:, Isrc);
    MagK(~Good(:, Isrc)) = NaN;
    Ndet = sum(isfinite(MagK), 1).';
    W = double(isfinite(MagK));
    MidJD = (sum(JD.*W, 1).' ./ Ndet);
    RA = median(nanIf(Obj.Data.RA(:, Isrc), ~Good(:, Isrc)), 1, 'omitnan').';
    Dec = median(nanIf(Obj.Data.Dec(:, Isrc), ~Good(:, Isrc)), 1, 'omitnan').';
    FLAGS = orFlags(Obj, Good(:, Isrc), Isrc);
    MeanMAG_BEST = mean(MagK, 1, 'omitnan').';
    RMS_MAG_BEST = std(MagK, 0, 1, 'omitnan').';

    TimeSpan = max(JD) - min(JD);
    DT = median(diff(sort(JD)));
    Freq1 = nan(N,1); Power1 = nan(N,1);
    Freq2 = nan(N,1); Power2 = nan(N,1);
    Freq3 = nan(N,1); Power3 = nan(N,1);
    if DT>0 && TimeSpan>0
        FreqVec = (0 : 1./(5.*TimeSpan) : 1./(2.*DT)).';
        [~, PS] = timeSeries.period.periodmulti_norm(JD, MagK, FreqVec, 'Var');
        Nnn = sum(isfinite(MagK), 1);
        Scale = 2.*Nnn./(Nnn-1);
        Power = PS .* Scale;
        Power(~isfinite(Power)) = NaN;
        Peaks = topPeaks(FreqVec, Power, 1./TimeSpan, 3);
        Freq1 = Peaks.Freq(1,:).';  Power1 = Peaks.Power(1,:).';
        Freq2 = Peaks.Freq(2,:).';  Power2 = Peaks.Power(2,:).';
        Freq3 = Peaks.Freq(3,:).';  Power3 = Peaks.Power(3,:).';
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

    SrcIndex = Isrc(:);   % MatchedSources column index of each source (merge key)
    UsePSF = UseAll(Isrc).';
    MagCross = repmat(MagCrossVal, N, 1);

    Table = table(SrcIndex, MidJD, RA, Dec, UPIX_HIGH, Ndet, FLAGS, UsePSF, MagCross, ...
        MeanMAG_BEST, RMS_MAG_BEST, ...
        Freq1, Power1, Freq2, Power2, Freq3, Power3);
    Table.Properties.VariableNames = Names;
end

function Names = periodNames()
    Names = {'SrcIndex','MidJD','RA','Dec','UPIX_HIGH','Ndet','FLAGS','UsePSF','MagCross', ...
             'MeanMAG_BEST','RMS_MAG_BEST', ...
             'Freq1','Power1','Freq2','Power2','Freq3','Power3'};
end

function Table = emptyTable(Names)
    Types = repmat({'double'}, 1, numel(Names));
    Types{strcmp(Names,'UPIX_HIGH')} = 'int64';   % by name, so column order can change
    Table = table('Size',[0, numel(Names)], 'VariableTypes',Types, 'VariableNames',Names);
end

function Values = nanIf(Values, Bad)
    Values(Bad) = NaN;
end

function IsF = sourceIsForced(F, Nepoch, Nsrc)
    if isvector(F) && numel(F)==Nsrc
        IsF = F(:).'==1;
        return
    end
    if ~isequal(size(F), [Nepoch, Nsrc])
        error('searchPeriod:BadForced', 'FORCED must match the magnitude matrix or be one value per source');
    end
    Finite = isfinite(F);
    Has = any(Finite, 1);
    [~, Row] = max(Finite, [], 1);
    Ind = Row + (0:Nsrc-1).*Nepoch;
    Val = nan(1, Nsrc);
    Val(Has) = F(Ind(Has));
    IsF = Val==1;
end

function Values = orFlags(Obj, Good, Isrc)
    % Good is Nepoch x Nkeep for the kept sources. Isrc indexes the object.
    N = numel(Isrc);
    if ~isfield(Obj.Data, 'FLAGS')
        Values = nan(N, 1);
        return
    end
    Acc = zeros(1, N, 'uint64');
    for Ie=1:size(Good, 1)
        Use = Good(Ie, :);
        if ~any(Use)
            continue
        end
        Row = zeros(1, N, 'uint64');
        Bits = uint64(Obj.Data.FLAGS(Ie, Isrc(Use)));
        Row(Use) = reshape(Bits, 1, []);
        Acc = bitor(Acc, Row);
    end
    Values = double(Acc(:));
end

function Peaks = topPeaks(Freq, Power, MinSep, Npeak)
    % Local maxima, at least MinSep apart, strongest first. f=0 is omitted.
    Nsrc = size(Power, 2);
    Peaks.Freq = nan(Npeak, Nsrc);
    Peaks.Power = nan(Npeak, Nsrc);
    Nf = numel(Freq);
    if Nf<3
        return
    end
    for Is=1:Nsrc
        P = Power(:, Is);
        IsPeak = false(Nf, 1);
        IsPeak(2:Nf-1) = P(2:Nf-1)>P(1:Nf-2) & P(2:Nf-1)>=P(3:Nf) & Freq(2:Nf-1)>0 & isfinite(P(2:Nf-1));
        Idx = find(IsPeak);
        Taken = zeros(0, 1);
        Ngot = 0;
        while Ngot<Npeak && ~isempty(Idx)
            [~, Im] = max(P(Idx));
            K = Idx(Im);
            Idx(Im) = [];
            if isempty(Taken) || all(abs(Freq(K)-Taken) >= MinSep)
                Ngot = Ngot + 1;
                Peaks.Freq(Ngot, Is) = Freq(K);
                Peaks.Power(Ngot, Is) = P(K);
                Taken(end+1, 1) = Freq(K); %#ok<AGROW>
            end
        end
    end
end
