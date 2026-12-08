function Table = searchAstrometricFlare(Obj, Args)
    % Astrometric chromatic-refraction flare search in one MatchedSources visit.
    %   An M-dwarf flare makes the source bluer, so differential colour
    %   refraction shifts its apparent position toward the zenith - along the
    %   parallactic direction - and not along the perpendicular direction. For
    %   every source the per-epoch position is taken relative to the median
    %   position, projected on the parallactic axis (DparaQ, toward the zenith)
    %   and the orthogonal axis (DperpQ), and correlated with the MAG_BEST light
    %   curve. A real event correlates with DparaQ, with the physical sign
    %   (brighter = smaller magnitude = larger DparaQ, hence a NEGATIVE
    %   correlation), and does not correlate with DperpQ, the built-in control.
    %   The light curve is MAG_BEST (MAG_APER_3 brighter than the scatter
    %   crossing, MAG_PSF fainter), the same choice as lcUtil.searchTrends, and
    %   the first column is SrcIndex, so this table merges with the trend table.
    % Input  : - A single MatchedSources object with RA, Dec, a magnitude, and
    %            JD. Epoch is the first dimension.
    %          * ...,key,val,...
    %            'MinNpt' - Minimum epochs with both a magnitude and a position.
    %                   Default is 8.
    %            'MagBest' - Struct from lcUtil.selectMagBest. Empty runs that
    %                   choice here. Default is [].
    %            'FieldPSF' - PSF magnitude column. Default is 'MAG_PSF'.
    %            'FieldAper' - Aperture magnitude column. Default is 'MAG_APER_3'.
    %            'FlagsList' - Flag bits removed before the test. Default is
    %                   {'NearEdge','Saturated','NaN','Negative'}.
    %            'BitDic' - BitDictionary. Empty builds one only when FLAGS is
    %                   present. Default is [].
    %            'CooUnits' - Units of RA and Dec in the object. The output
    %                   positions are degrees. Default is 'deg'.
    %            'ObsCoo' - [Lon, Lat] of the observatory [deg]. If given it is
    %                   used directly; otherwise the position is read from the
    %                   header. Default is [].
    %            'Header' - An AstroHeader of the visit image, used for the
    %                   observatory position (OBSLON/OBSLAT via getObsCoo) when
    %                   ObsCoo is empty. Default is [].
    %            'LSTType' - Sidereal-time type for celestial.time.lst. Default
    %                   is 'm'.
    %            'RemoveCommonMode' - Subtract the per-epoch median east/north
    %                   offset of the crop before projecting (removes plate
    %                   wander). Applied only when the crop has at least
    %                   MinSrcCommon sources. Default is true.
    %            'MinSrcCommon' - Minimum sources for the common-mode
    %                   subtraction. Default is 20.
    %            'FlagMaxProb' - Maximum correlation probability (p-value) at
    %                   which FlagFlare is raised: a source is flagged when its
    %                   parallactic-axis correlation probability Pval_DparaQ is
    %                   below this value (together with the sign and orthogonal
    %                   conditions below). Default is 1e-3.
    % Output : - A table, one row per source. SrcIndex is the MatchedSources
    %            column index (merge key, as in lcUtil.searchTrends /
    %            searchPeriod). Positions are degrees, shifts arcsec, slopes
    %            mag/arcsec, angles degrees. Corr_DparaQ / Corr_DperpQ are
    %            Pearson correlations of the magnitude with the shift, with
    %            two-sided probabilities Pval_DparaQ / Pval_DperpQ and slopes
    %            Slope_DparaQ / Slope_DperpQ. Std_DparaQ / Std_DperpQ are the
    %            astrometric scatter along each axis. FlagFlare is true when the
    %            DparaQ correlation is significant (Pval_DparaQ<FlagMaxProb) with
    %            the physical sign (Corr_DparaQ<0), the DperpQ correlation is not
    %            (Pval_DperpQ>=FlagMaxProb), and Ndet>=MinNpt. An empty visit
    %            returns the same columns.
    % Author : Eran Ofek (Dec 2026)
    % Example: Best = lcUtil.selectMagBest(MS);
    %          T = lcUtil.searchAstrometricFlare(MS, 'MagBest',Best);

    arguments
        Obj(1,1) MatchedSources
        Args.MinNpt(1,1) double             = 8;
        Args.MagBest                        = [];
        Args.FieldPSF char                  = 'MAG_PSF';
        Args.FieldAper char                 = 'MAG_APER_3';
        Args.FlagsList cell                 = {'NearEdge','Saturated','NaN','Negative'};
        Args.BitDic                         = [];
        Args.CooUnits                       = 'deg';
        Args.ObsCoo                         = [];
        Args.Header                         = [];
        Args.LSTType char                   = 'm';
        Args.RemoveCommonMode(1,1) logical  = true;
        Args.MinSrcCommon(1,1) double       = 20;
        Args.FlagMaxProb(1,1) double        = 1e-3;
    end

    Names = flareNames();
    if ~isfield(Obj.Data, 'RA') || ~isfield(Obj.Data, 'Dec')
        error('searchAstrometricFlare:NoCoo', 'RA and Dec are required');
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
        error('searchAstrometricFlare:BadJD', 'JD must be a Julian date per epoch');
    end
    if ~isequal(size(Obj.Data.RA), [Nepoch, Nsrc]) || ~isequal(size(Obj.Data.Dec), [Nepoch, Nsrc])
        error('searchAstrometricFlare:BadCoo', 'RA and Dec must be [Nepoch x Nsrc]');
    end

    % Observatory geodetic position [deg]: use ObsCoo if given, otherwise read
    % OBSLON/OBSLAT from the header (the authoritative per-telescope value).
    if ~isempty(Args.ObsCoo)
        LonDeg = Args.ObsCoo(1);
        LatDeg = Args.ObsCoo(2);
    elseif ~isempty(Args.Header) && isa(Args.Header, 'AstroHeader')
        [LonDeg, LatDeg] = Args.Header.getObsCoo;
        if ~(isfinite(LonDeg) && isfinite(LatDeg))
            error('searchAstrometricFlare:BadObsHeader', ...
                'OBSLON/OBSLAT are missing from the header; supply ObsCoo');
        end
    else
        error('searchAstrometricFlare:NoObs', ...
            'Supply ObsCoo or a Header with OBSLON/OBSLAT');
    end

    % good epoch/source cells: finite magnitude, not flagged, not forced
    Good = isfinite(Mag);
    if isfield(Obj.Data, 'FLAGS') && ~isempty(Args.FlagsList)
        Good = Good & ~Args.BitDic.findBit(Obj.Data.FLAGS, Args.FlagsList);
    end
    if isfield(Obj.Data, 'FORCED')
        Good(:, sourceIsForced(Obj.Data.FORCED, Nepoch, Nsrc)) = false;
    end

    ToRad = convert.angular(Args.CooUnits, 'rad');
    RA   = Obj.Data.RA .*ToRad;
    Dec  = Obj.Data.Dec.*ToRad;
    Good = Good & isfinite(RA) & isfinite(Dec);

    % Median reference position. RA is unwrapped about its circular mean so a
    % source near RA = 0 / 2*pi is handled correctly before the median.
    SinRA = sin(RA);  SinRA(~Good) = 0;
    CosRA = cos(RA);  CosRA(~Good) = 0;
    RA0  = atan2(sum(SinRA, 1), sum(CosRA, 1));         % 1 x Nsrc anchor
    RAun = RA0 + mod(RA - RA0 + pi, 2.*pi) - pi;        % RA unwrapped near RA0
    RAun(~Good) = NaN;
    DecG = Dec;  DecG(~Good) = NaN;

    RAref  = median(RAun, 1, 'omitnan');                % 1 x Nsrc [rad]
    Decref = median(DecG, 1, 'omitnan');

    % East and north offsets from the median [rad]
    dEast  = (RAun - RAref).*cos(Decref);
    dNorth = DecG - Decref;
    if Args.RemoveCommonMode && Nsrc>=Args.MinSrcCommon
        dEast  = dEast  - median(dEast, 2, 'omitnan');
        dNorth = dNorth - median(dNorth, 2, 'omitnan');
    end

    % Parallactic angle per epoch at each median position. atan2 keeps the
    % quadrant (the built-in parallactic_angle uses atan); q = 0 puts the
    % zenith due north.
    LatRad = LatDeg.*pi./180;
    LST    = celestial.time.lst(JD, LonDeg.*pi./180, Args.LSTType);   % frac day, Nepoch x 1
    HA     = 2.*pi.*LST - RAref;                        % Nepoch x Nsrc
    Den    = tan(LatRad).*cos(Decref) - sin(Decref).*cos(HA);
    q      = atan2(sin(HA), Den);
    q(hypot(sin(HA), Den) < 1e-8) = NaN;

    % Airmass (Hardie) from the zenith distance at each epoch.
    CosZ = sin(LatRad).*sin(Decref) + cos(LatRad).*cos(Decref).*cos(HA);
    CosZ = min(max(CosZ, -1), 1);
    Airmass = celestial.coo.hardie(acos(CosZ));
    Airmass(CosZ<=0) = NaN;                             % below the horizon

    % Project onto the parallactic (toward zenith) and orthogonal axes [arcsec].
    ToArcsec = (180./pi).*3600;
    DparaQ = ( dEast.*sin(q) + dNorth.*cos(q)).*ToArcsec;
    DperpQ = (-dEast.*cos(q) + dNorth.*sin(q)).*ToArcsec;

    % Epochs used: good magnitude and finite projected shifts (q is NaN at the
    % zenith). Mask magnitude and shifts to the same epochs for every statistic.
    Use   = Good & isfinite(DparaQ) & isfinite(DperpQ);
    MagU  = Mag;     MagU(~Use)  = NaN;
    ParU  = DparaQ;  ParU(~Use)  = NaN;
    PerpU = DperpQ;  PerpU(~Use) = NaN;

    Ndet = sum(Use, 1);                                 % 1 x Nsrc
    Isrc = find(Ndet >= Args.MinNpt);
    N    = numel(Isrc);
    if N==0
        Table = emptyTable(Names);
        return
    end

    % Per-source regression of magnitude on each shift (math shared with
    % lcUtil.findAstrometricFlare); all outputs are 1 x Nsrc.
    Par  = regressMag(ParU,  MagU, Args.MinNpt);
    Perp = regressMag(PerpU, MagU, Args.MinNpt);

    % Magnitude and astrometric statistics on the used epochs.
    MedMag   = median(MagU, 1, 'omitnan');
    RangeMag = max(MagU, [], 1, 'omitnan') - min(MagU, [], 1, 'omitnan');
    StdMag   = nanStd(MagU,  Use, Ndet);
    StdPar   = nanStd(ParU,  Use, Ndet);
    StdPerp  = nanStd(PerpU, Use, Ndet);

    % Mean parallactic angle (circular) and airmass on the used epochs.
    Qu = q;        Qu(~Use) = NaN;
    MeanParAng = atan2(mean(sin(Qu), 1, 'omitnan'), mean(cos(Qu), 1, 'omitnan')).*180./pi;
    Au = Airmass;  Au(~Use) = NaN;
    MeanAir = mean(Au, 1, 'omitnan');

    FLAGSall = orFlags(Obj, Use);                       % 1 x Nsrc
    ToDeg    = convert.angular('rad', 'deg');
    RAdeg    = mod(RAref.*ToDeg, 360);                  % 1 x Nsrc
    Decdeg   = Decref.*ToDeg;

    % Keep the selected sources (column vectors).
    SrcIndex       = Isrc(:);
    Ndet           = Ndet(Isrc).';
    MedianRA       = RAdeg(Isrc).';
    MedianDec      = Decdeg(Isrc).';
    MedianMAG_BEST = MedMag(Isrc).';
    StdMAG_BEST    = StdMag(Isrc).';
    RangeMAG_BEST  = RangeMag(Isrc).';
    UsePSF         = logical(UseAll(Isrc)).';
    MagCross       = repmat(MagCrossVal, N, 1);
    FLAGS          = FLAGSall(Isrc).';
    MeanParAng     = MeanParAng(Isrc).';
    MeanAirmass    = MeanAir(Isrc).';
    Corr_DparaQ    = Par.Corr(Isrc).';
    Pval_DparaQ    = Par.CorrProb(Isrc).';
    Slope_DparaQ   = Par.Slope(Isrc).';
    Std_DparaQ     = StdPar(Isrc).';
    Corr_DperpQ    = Perp.Corr(Isrc).';
    Pval_DperpQ    = Perp.CorrProb(Isrc).';
    Slope_DperpQ   = Perp.Slope(Isrc).';
    Std_DperpQ     = StdPerp(Isrc).';

    UPIX_HIGH = zeros(N, 1, 'int64');
    Ok = isfinite(MedianRA) & isfinite(MedianDec);
    if any(Ok)
        Pix = int64(celestial.healpix.ang2pix(2.^16, MedianRA(Ok), MedianDec(Ok), ...
            'Type','nested', 'CooUnits','deg', 'UniqueID',true));
        UPIX_HIGH(Ok) = Pix(:);
    end

    % Physical DCR signature: a significant, correctly signed parallactic
    % correlation with no significant orthogonal correlation.
    FlagFlare = Pval_DparaQ < Args.FlagMaxProb & Corr_DparaQ < 0 & ...
                ~(Pval_DperpQ < Args.FlagMaxProb) & Ndet >= Args.MinNpt;
    FlagFlare(isnan(Pval_DparaQ)) = false;

    Table = table(SrcIndex, Ndet, MedianRA, MedianDec, UPIX_HIGH, ...
        MedianMAG_BEST, StdMAG_BEST, RangeMAG_BEST, UsePSF, MagCross, FLAGS, ...
        MeanParAng, MeanAirmass, ...
        Corr_DparaQ, Pval_DparaQ, Slope_DparaQ, Std_DparaQ, ...
        Corr_DperpQ, Pval_DperpQ, Slope_DperpQ, Std_DperpQ, FlagFlare);
    Table.Properties.VariableNames = Names;
end

function Names = flareNames()
    Names = {'SrcIndex','Ndet','MedianRA','MedianDec','UPIX_HIGH', ...
             'MedianMAG_BEST','StdMAG_BEST','RangeMAG_BEST','UsePSF','MagCross','FLAGS', ...
             'MeanParAng','MeanAirmass', ...
             'Corr_DparaQ','Pval_DparaQ','Slope_DparaQ','Std_DparaQ', ...
             'Corr_DperpQ','Pval_DperpQ','Slope_DperpQ','Std_DperpQ','FlagFlare'};
end

function Table = emptyTable(Names)
    Types = repmat({'double'}, 1, numel(Names));
    Types{strcmp(Names,'UPIX_HIGH')} = 'int64';     % by name, so column order can change
    Types{strcmp(Names,'UsePSF')}    = 'logical';
    Types{strcmp(Names,'FlagFlare')} = 'logical';
    Table = table('Size',[0, numel(Names)], 'VariableTypes',Types, 'VariableNames',Names);
end

function IsF = sourceIsForced(F, Nepoch, Nsrc)
    % A source is forced when its first finite FORCED value is 1.
    if isvector(F) && numel(F)==Nsrc
        IsF = F(:).'==1;
        return
    end
    if ~isequal(size(F), [Nepoch, Nsrc])
        error('searchAstrometricFlare:BadForced', 'FORCED must match the magnitude matrix or be one value per source');
    end
    Finite = isfinite(F);
    Has = any(Finite, 1);
    [~, Row] = max(Finite, [], 1);
    Ind = Row + (0:Nsrc-1).*Nepoch;
    Val = nan(1, Nsrc);
    Val(Has) = F(Ind(Has));
    IsF = Val==1;
end

function Sd = nanStd(X, Use, Ndet)
    % Column standard deviation over the used epochs (1 x Nsrc), without the
    % std 'omitnan' option. NaN where fewer than two epochs are used.
    Xz = X;  Xz(~Use) = 0;
    Sx  = sum(Xz, 1);
    Sxx = sum(Xz.^2, 1);
    Var = (Sxx - Sx.^2./max(Ndet,1))./max(Ndet-1,1);
    Sd  = sqrt(max(Var, 0));
    Sd(Ndet<2) = NaN;
end

function Values = orFlags(Obj, Use)
    % Bitwise OR of FLAGS over the used epochs, per source (1 x Nsrc).
    Nsrc = size(Use, 2);
    if ~isfield(Obj.Data, 'FLAGS')
        Values = nan(1, Nsrc);
        return
    end
    F   = Obj.Data.FLAGS;
    Acc = zeros(1, Nsrc, 'uint64');
    for Ie=1:1:size(Use, 1)
        Row = F(Ie, :);
        Row(~Use(Ie, :)) = 0;
        Row(~isfinite(Row)) = 0;
        Acc = bitor(Acc, uint64(Row));
    end
    Values = double(Acc);
end

function S = regressMag(Shift, Mag, MinNpt)
    % Mag = a + b*Shift, column by column. NaNs are omitted. Returns the
    % correlation and its two-sided probability, the slope, and the F test of
    % the line against a constant. Same math as lcUtil.findAstrometricFlare.
    Good = isfinite(Shift) & isfinite(Mag);
    Shift(~Good) = NaN;
    Mag(~Good)   = NaN;

    N   = sum(Good, 1);
    Sx  = sum(Shift, 1, 'omitnan');
    Sy  = sum(Mag, 1, 'omitnan');
    Sxx = sum(Shift.^2, 1, 'omitnan');
    Syy = sum(Mag.^2, 1, 'omitnan');
    Sxy = sum(Shift.*Mag, 1, 'omitnan');

    Det = N.*Sxx - Sx.^2;
    Vx  = Det;
    Vy  = N.*Syy - Sy.^2;
    Slope = (N.*Sxy - Sx.*Sy) ./ Det;
    Inter = (Sy - Slope.*Sx) ./ N;

    Resid1 = Mag - Inter - Slope.*Shift;
    RSS1   = sum(Resid1.^2, 1, 'omitnan');
    Resid0 = Mag - Sy./N;
    RSS0   = sum(Resid0.^2, 1, 'omitnan');

    Fstat = ((RSS0 - RSS1)./1) ./ (RSS1./(N - 2));

    Corr = (N.*Sxy - Sx.*Sy) ./ sqrt(Vx.*Vy);
    Dof = max(N - 2, 1);
    Tcorr = Corr .* sqrt((N - 2)./(1 - Corr.^2));
    CorrProb = 2.*tcdf(-abs(Tcorr), Dof);
    Prob = fcdf(max(0, Fstat), 1, Dof, 'upper');
    Prob(isinf(Fstat)) = 0;     % a perfect line has RSS1 = 0, F = Inf

    StdShift = sqrt(max(0, (Sxx - Sx.^2./max(N,1))./max(N-1,1)));
    Bad = N<MinNpt | Det<=0 | StdShift<1e-6 | ~isfinite(Det);
    Slope(Bad) = NaN;
    Corr(Vx<=0 | Vy<=0 | Bad) = NaN;
    CorrProb(Bad | ~isfinite(Corr)) = NaN;
    Prob(Bad) = NaN;

    S.Corr     = Corr;
    S.CorrProb = CorrProb;
    S.Slope    = Slope;
    S.F        = Fstat;
    S.Prob     = Prob;
end
