function Result = findAstrometricFlare(Obj, Args)
    % Search for flares whose centroid shifts along the parallactic direction.
    %   A flare that becomes bluer is refracted differently by the
    %   atmosphere. The extra shift lies toward the zenith (the parallactic
    %   direction) and not along the direction at right angles to it.
    %   For every source, the visit positions are measured relative to the
    %   median position, projected on those two axes, and compared with the
    %   magnitude. The comparison is a Pearson correlation and a straight
    %   line Mag = a + b*Shift against a constant magnitude. The line is
    %   tested with an F statistic, which is the exact test when the
    %   magnitude errors are unknown. DeltaChi2 is the same difference
    %   scaled by the constant-model residual variance.
    % Input  : - A single MatchedSources object with RA, Dec, magnitude,
    %            and JD.
    %          * ...,key,val,...
    %            'FieldMag' - Magnitude field. Default is 'MAG_PSF'.
    %            'CooUnits' - Units of RA and Dec. Default is 'deg'.
    %            'ObsCoo' - [Lon, Lat] of the observatory [deg]. If empty,
    %                   taken from ObsName. Default is [].
    %            'ObsName' - Name passed to celestial.earth.observatoryCoo
    %                   when ObsCoo is empty. Default is 'LAST.01'.
    %            'LSTType' - Sidereal-time type for celestial.time.lst.
    %                   Default is 'm'.
    %            'RemoveCommonMode' - Subtract the per-epoch median
    %                   east/north residual of the crop before projecting.
    %                   Applied only when the crop has at least
    %                   MinSrcCommon sources. Default is true.
    %            'MinSrcCommon' - Minimum number of sources for the
    %                   common-mode subtraction. Default is 20.
    %            'MinNpt' - Minimum number of epochs with a magnitude and a
    %                   position. Fewer epochs leave the statistics NaN.
    %                   Default is 8.
    %            'Alpha' - A source is flagged when the F-test probability
    %                   is below this value. Default is 1e-3.
    %            'ReturnOffset' - Add the per-epoch parallactic and
    %                   orthogonal offsets [arcsec] to each element.
    %                   Default is false.
    % Output : - A structure array, one element per source, with fields:
    %            .Ndet - Epochs used in the correlation and the fit.
    %            .RA, .Dec - Median coordinates, in CooUnits.
    %            .MeanMag - Mean magnitude of the epochs used.
    %            .CorrPar, .CorrOrth - Correlation of magnitude with the
    %                   parallactic and the orthogonal offset.
    %            .CorrParProb, .CorrOrthProb - Two-sided probability of the
    %                   correlation.
    %            .ParDeltaChi2, .OrthDeltaChi2 - (Ndet-1)*(1-RSS1/RSS0).
    %            .ParF, .OrthF - F statistic of the line against a constant.
    %            .ParProb, .OrthProb - Upper-tail F probability.
    %            .ParT, .OrthT - t statistic of the slope.
    %            .ParSlope, .OrthSlope - Slope [mag/arcsec].
    %                   Positive parallactic offset is toward the zenith.
    %            .FlagPar, .FlagOrth - Prob < Alpha and Ndet >= MinNpt.
    %            .ParOffset, .OrthOffset - [arcsec], only if ReturnOffset.
    % Author : Eran Ofek (Nov 2026)
    % Example: R = lcUtil.findAstrometricFlare(MS);

    arguments
        Obj(1,1) MatchedSources
        Args.FieldMag                      = 'MAG_PSF';
        Args.CooUnits                       = 'deg';
        Args.ObsCoo                         = [];
        Args.ObsName char                   = 'LAST.01';
        Args.LSTType char                   = 'm';
        Args.RemoveCommonMode(1,1) logical  = true;
        Args.MinSrcCommon(1,1) double       = 20;
        Args.MinNpt(1,1) double             = 8;
        Args.Alpha(1,1) double              = 1e-3;
        Args.ReturnOffset(1,1) logical      = false;
    end

    JD = Obj.JD(:);
    if isempty(JD) || max(JD) < 2400000
        error('MatchedSources.JD must contain Julian dates');
    end

    [RA, Dec] = getLonLat(Obj);
    if isempty(RA) || isempty(Dec)
        error('MatchedSources has no RA/Dec columns');
    end
    if size(RA,1)~=numel(JD) && size(RA,2)==numel(JD)
        RA  = RA.';
        Dec = Dec.';
    end

    FieldMag = getFieldNameDic(Obj, Args.FieldMag);
    if isempty(FieldMag)
        error('Magnitude field %s was not found', string(Args.FieldMag));
    end
    Mag = getMatrix(Obj, FieldMag);
    if size(Mag,1)~=numel(JD) && size(Mag,2)==numel(JD)
        Mag = Mag.';
    end

    ToRad = convert.angular(Args.CooUnits, 'rad');
    RA    = RA.*ToRad;
    Dec   = Dec.*ToRad;

    if isempty(Args.ObsCoo)
        Obs = celestial.earth.observatoryCoo('Name', Args.ObsName);
        if numel(Obs)~=1
            error('ObsName "%s" must match one observatory', Args.ObsName);
        end
        LonDeg = Obs.Lon;
        LatDeg = Obs.Lat;
    else
        LonDeg = Args.ObsCoo(1);
        LatDeg = Args.ObsCoo(2);
    end

    [Nepoch, Nsrc] = size(RA);
    RAref  = median(RA, 1, 'omitnan');
    Decref = median(Dec, 1, 'omitnan');

    % East and north offsets from the median position [rad].
    dEast  = (RA - RAref).*cos(Decref);
    dNorth = Dec - Decref;
    if Args.RemoveCommonMode && Nsrc>=Args.MinSrcCommon
        dEast  = dEast  - median(dEast, 2, 'omitnan');
        dNorth = dNorth - median(dNorth, 2, 'omitnan');
    end

    % Parallactic angle at the median position of each source.
    % q is atan2 of the same ratio as celestial.coo.parallactic_angle,
    % so the quadrant is retained. q = 0 places the zenith due north.
    LatRad = LatDeg.*pi./180;
    LST    = celestial.time.lst(JD, LonDeg.*pi./180, Args.LSTType);
    HA     = 2.*pi.*LST - RAref;
    Den    = tan(LatRad).*cos(Decref) - sin(Decref).*cos(HA);
    q      = atan2(sin(HA), Den);
    q(hypot(sin(HA), Den) < 1e-8) = NaN;

    % Toward the zenith, and that direction rotated 90 deg from east toward north.
    dPar  =  dEast.*sin(q) + dNorth.*cos(q);
    dOrth = -dEast.*cos(q) + dNorth.*sin(q);

    ToArcsec = (180./pi).*3600;
    dPar     = dPar.*ToArcsec;
    dOrth    = dOrth.*ToArcsec;

    Use = isfinite(Mag) & isfinite(dPar) & isfinite(dOrth);
    MagFit = Mag;
    ParFit = dPar;
    OrthFit = dOrth;
    MagFit(~Use)  = NaN;
    ParFit(~Use)  = NaN;
    OrthFit(~Use) = NaN;

    Ndet    = sum(Use, 1);
    MeanMag = mean(MagFit, 1, 'omitnan');
    Par     = regressMag(ParFit, MagFit, Args.MinNpt);
    Orth    = regressMag(OrthFit, MagFit, Args.MinNpt);

    FlagPar  = Par.Prob  < Args.Alpha & Ndet>=Args.MinNpt;
    FlagOrth = Orth.Prob < Args.Alpha & Ndet>=Args.MinNpt;
    FlagPar(isnan(Par.Prob))   = false;
    FlagOrth(isnan(Orth.Prob)) = false;

    ToCoo = convert.angular('rad', Args.CooUnits);
    Result = struct(...
        'Ndet',         num2cell(Ndet(:)), ...
        'RA',           num2cell(RAref(:).*ToCoo), ...
        'Dec',          num2cell(Decref(:).*ToCoo), ...
        'MeanMag',      num2cell(MeanMag(:)), ...
        'CorrPar',      num2cell(Par.Corr(:)), ...
        'CorrParProb',  num2cell(Par.CorrProb(:)), ...
        'ParDeltaChi2', num2cell(Par.DeltaChi2(:)), ...
        'ParF',         num2cell(Par.F(:)), ...
        'ParProb',      num2cell(Par.Prob(:)), ...
        'ParT',         num2cell(Par.T(:)), ...
        'ParSlope',     num2cell(Par.Slope(:)), ...
        'CorrOrth',     num2cell(Orth.Corr(:)), ...
        'CorrOrthProb', num2cell(Orth.CorrProb(:)), ...
        'OrthDeltaChi2',num2cell(Orth.DeltaChi2(:)), ...
        'OrthF',        num2cell(Orth.F(:)), ...
        'OrthProb',     num2cell(Orth.Prob(:)), ...
        'OrthT',        num2cell(Orth.T(:)), ...
        'OrthSlope',    num2cell(Orth.Slope(:)), ...
        'FlagPar',      num2cell(FlagPar(:)), ...
        'FlagOrth',     num2cell(FlagOrth(:)));

    if Args.ReturnOffset
        Cpar  = num2cell(dPar, 1);
        Corth = num2cell(dOrth, 1);
        [Result.ParOffset]  = Cpar{:};
        [Result.OrthOffset] = Corth{:};
    end
end

function S = regressMag(Shift, Mag, MinNpt)
    % Mag = a + b*Shift, column by column. NaNs are omitted.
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

    DeltaChi2 = (N - 1).*(RSS0 - RSS1)./RSS0;
    Fstat = ((RSS0 - RSS1)./1) ./ (RSS1./(N - 2));
    Sigma2 = RSS1./(N - 2);
    Tstat = Slope ./ sqrt(Sigma2 .* N ./ Det);

    Corr = (N.*Sxy - Sx.*Sy) ./ sqrt(Vx.*Vy);
    Dof = max(N - 2, 1);
    Tcorr = Corr .* sqrt((N - 2)./(1 - Corr.^2));
    CorrProb = 2.*tcdf(-abs(Tcorr), Dof);
    Prob = fcdf(max(0, Fstat), 1, Dof, 'upper');
    % A perfect line has RSS1 = 0 and F = Inf.
    Prob(isinf(Fstat)) = 0;

    StdShift = sqrt(max(0, (Sxx - Sx.^2./max(N,1))./max(N-1,1)));
    Bad = N<MinNpt | Det<=0 | StdShift<1e-6 | ~isfinite(Det);
    Slope(Bad) = NaN;
    Inter(Bad) = NaN;
    DeltaChi2(Bad) = NaN;
    Fstat(Bad) = NaN;
    Tstat(Bad) = NaN;
    Corr(Vx<=0 | Vy<=0 | Bad) = NaN;
    CorrProb(Bad | ~isfinite(Corr)) = NaN;
    Prob(Bad) = NaN;

    S.Corr = Corr;
    S.CorrProb = CorrProb;
    S.DeltaChi2 = DeltaChi2;
    S.F = Fstat;
    S.Prob = Prob;
    S.T = Tstat;
    S.Slope = Slope;
    S.Intercept = Inter;
end
