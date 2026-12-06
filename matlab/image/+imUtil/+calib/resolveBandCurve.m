function Curve = resolveBandCurve(Band, Args)
    % Resolve a band specification into a transmission curve and a magnitude definition
    %   A band is described by two things on a common wavelength grid:
    %     T(lambda)      - the relative photon throughput, and
    %     RefFnu(lambda) - the F_nu reference spectrum whose magnitude is 0
    %                      in this band (it defines the magnitude system).
    %   The synthetic magnitude of a spectrum F_nu in this band is then
    %     m = -2.5*log10( int F_nu*T/lambda dlambda / int RefFnu*T/lambda dlambda )
    %   (photon counting), see imUtil.calib.bandSynMag. The absolute scale of
    %   T cancels, so the curve carries no Norm and no Tran2D (both gray).
    %
    %   Accepted band specifications:
    %     - PhotCalibTrans object: its fitted transmission model (Norm and
    %       Tran2D dropped), with its own magnitude definition, the power-law
    %       reference spectrum AB*(lambda/RefSpecPivot)^RefSpecSlope used by
    %       PhotCalibTrans.evaluateZP. This is what the (uncorrected) catalog
    %       magnitudes of that image are defined against.
    %     - {Family, Band} cell, e.g. {'SDSS','g'}: a named filter from the
    %       AstroPack filter catalogue (AstroTransmission.getFilt).
    %     - [lambda, T] numeric matrix, lambda in Angstrom (e.g. a custom or
    %       not-yet-final instrument filter).
    %     - AstroTransmission object (its Wave/Tran).
    %     - A curve structure already returned by this function (it is
    %       re-sampled onto Lambda if needed).
    % Input  : - Band specification (see above).
    %          * ...,key,val,...
    %            'Lambda'       - Wavelength grid [Angstrom]. Default is
    %                             (1150:5:25000)' (the Pickles library range).
    %            'Atmosphere'   - Atmosphere folded into the curve:
    %                             'auto' (default) = 'fitted' for a
    %                                 PhotCalibTrans band, 'none' otherwise;
    %                             'fitted' = the atmosphere of the
    %                                 PhotCalibTrans fit (PhotCalibTrans only);
    %                             'none'   = above the atmosphere (for a
    %                                 PhotCalibTrans band the fitted
    %                                 atmosphere is divided out);
    %                             struct   = a reference atmosphere. Fields
    %                                 (any subset): ZenithAngle_deg,
    %                                 Pressure_mbar, DobsonUnits, TauAod500,
    %                                 AngstromExponent, PWV_cm, Temperature_C,
    %                                 Co2_ppm. Missing fields take the
    %                                 PhotCalibTrans fitted value (PhotCalibTrans
    %                                 band) or the predefSeqCompositeFun
    %                                 default (other bands).
    %            'AtmMinWave'   - Below this wavelength [Angstrom] the
    %                             atmosphere is taken as opaque (T=0); the
    %                             atmospheric models are not valid there.
    %                             Default is 2900.
    %            'MagSystem'    - 'auto' (default) = 'RefSlope' for a
    %                             PhotCalibTrans band, 'AB' otherwise;
    %                             'AB'       = flat F_nu of 3631 Jy;
    %                             'Vega'     = Vega spectrum
    %                                          (astro.mag.specVega);
    %                             'RefSlope' = AB*(lambda/RefSpecPivot)^RefSpecSlope.
    %            'RefSpecSlope' - alpha of the 'RefSlope' reference spectrum.
    %                             Default is [] = PhotCalibTrans.RefSpecSlope
    %                             for a PhotCalibTrans band, 0 otherwise.
    %            'RefSpecPivot' - Pivot [Angstrom] of the 'RefSlope' reference.
    %                             Default is [] = PhotCalibTrans.RefSpecPivot,
    %                             or 5500.
    %            'FilterSource' - Filter store for {Family,Band}:
    %                             'AstroTransmission' (default) or 'AstFilter'.
    %            'Name'         - Label for the curve. Default is '' (derived
    %                             from the specification).
    % Output : - Curve structure:
    %            .Lambda     - [N x 1] wavelength [Angstrom].
    %            .T          - [N x 1] throughput (peak-normalized to 1).
    %            .RefFnu     - [N x 1] reference F_nu [W/m^2/Hz].
    %            .MagSystem  - 'AB' | 'Vega' | 'RefSlope'.
    %            .RefSpecSlope, .RefSpecPivot - the 'RefSlope' parameters
    %                          (NaN when not used).
    %            .Atmosphere - 'fitted' | 'none' | the reference struct.
    %            .Kind       - 'PhotCalibTrans' | 'filter' | 'table' | 'curve'.
    %            .Name       - label.
    %            .IsBandCurve - true (marks a resolved curve).
    % Author : D. Kovaleva (Dec 2026)
    % Example: C = imUtil.calib.resolveBandCurve({'SDSS','g'});
    %          C = imUtil.calib.resolveBandCurve({'SDSS','g'}, 'MagSystem','Vega');
    %          C = imUtil.calib.resolveBandCurve([Wave, Tran]);          % custom filter
    %          C = imUtil.calib.resolveBandCurve(PC);                    % fitted image band
    %          C = imUtil.calib.resolveBandCurve(PC, 'Atmosphere','none');
    %          C = imUtil.calib.resolveBandCurve({'SDSS','r'}, ...
    %                  'Atmosphere', struct('ZenithAngle_deg',30));

    arguments
        Band
        Args.Lambda                = (1150:5:25000)'
        Args.Atmosphere            = 'auto'
        Args.AtmMinWave            = 2900
        Args.MagSystem (1,:) char  = 'auto'
        Args.RefSpecSlope          = []
        Args.RefSpecPivot          = []
        Args.FilterSource (1,:) char {mustBeMember(Args.FilterSource, {'AstroTransmission','AstFilter'})} = 'AstroTransmission'
        Args.Name                  = ''
    end

    Lambda  = Args.Lambda(:);
    IsPC    = isa(Band, 'PhotCalibTrans');
    IsCurve = isstruct(Band) && isfield(Band, 'IsBandCurve') && Band.IsBandCurve;

    % ---- resolve the 'auto' choices ----------------------------------
    Atm = Args.Atmosphere;
    if ischar(Atm) || isstring(Atm)
        Atm = lower(char(Atm));
        if strcmp(Atm, 'auto')
            if IsCurve
                Atm = 'none';                % already folded into the curve
            elseif IsPC
                Atm = 'fitted';
            else
                Atm = 'none';
            end
        end
        if ~any(strcmp(Atm, {'fitted','none'}))
            error('imUtil:calib:resolveBandCurve:BadAtmosphere', ...
                  'Atmosphere must be ''auto'', ''fitted'', ''none'' or a struct; got ''%s''.', Atm);
        end
        if strcmp(Atm, 'fitted') && ~IsPC
            error('imUtil:calib:resolveBandCurve:FittedNeedsPC', ...
                  'Atmosphere=''fitted'' needs a PhotCalibTrans band; use ''none'' or a struct.');
        end
    elseif ~isstruct(Atm)
        error('imUtil:calib:resolveBandCurve:BadAtmosphere', ...
              'Atmosphere must be ''auto'', ''fitted'', ''none'' or a struct.');
    end

    MagSystem = Args.MagSystem;
    if strcmpi(MagSystem, 'auto')
        if IsCurve
            MagSystem = Band.MagSystem;
            if isempty(Args.RefSpecSlope),  Args.RefSpecSlope = Band.RefSpecSlope;  end
            if isempty(Args.RefSpecPivot),  Args.RefSpecPivot = Band.RefSpecPivot;  end
        elseif IsPC
            MagSystem = 'RefSlope';
        else
            MagSystem = 'AB';
        end
    end
    switch lower(MagSystem)
        case 'ab'
            MagSystem = 'AB';
        case 'vega'
            MagSystem = 'Vega';
        case 'refslope'
            MagSystem = 'RefSlope';
        otherwise
            error('imUtil:calib:resolveBandCurve:BadMagSystem', ...
                  'MagSystem must be ''auto'', ''AB'', ''Vega'' or ''RefSlope''; got ''%s''.', MagSystem);
    end

    RefSlope = Args.RefSpecSlope;
    RefPivot = Args.RefSpecPivot;
    if isempty(RefSlope)
        if IsPC
            RefSlope = Band.RefSpecSlope;
        else
            RefSlope = 0;
        end
    end
    if isempty(RefPivot)
        if IsPC
            RefPivot = Band.RefSpecPivot;
        else
            RefPivot = 5500;
        end
    end

    % ---- throughput --------------------------------------------------
    if IsPC
        [T, Name] = pcThroughput(Band, Lambda, Atm, Args.AtmMinWave);
        Kind = 'PhotCalibTrans';
    else
        if IsCurve
            T    = interp1(Band.Lambda(:), Band.T(:), Lambda, 'linear', 0);
            Name = Band.Name;
            Kind = 'curve';
        elseif iscell(Band)
            if numel(Band) ~= 2
                error('imUtil:calib:resolveBandCurve:BadCell', ...
                      'A named band is given as {Family, Band}, e.g. {''SDSS'',''g''}.');
            end
            T = astro.transmission.filterTransmission(Lambda, 1, ...
                    'Family', char(Band{1}), 'Band', char(Band{2}), ...
                    'Source', Args.FilterSource, 'Normalization', 'none');
            Name = sprintf('%s/%s', char(Band{1}), char(Band{2}));
            Kind = 'filter';
        elseif isa(Band, 'AstroTransmission')
            if numel(Band) ~= 1
                error('imUtil:calib:resolveBandCurve:NotScalar', ...
                      'Pass a single AstroTransmission element.');
            end
            Wave = Band.Wave(:);
            if ~strcmpi(Band.WaveUnits, 'A')
                Wave = convert.length(Band.WaveUnits, 'A', Wave);
            end
            T    = tableThroughput([Wave, Band.Tran(:)], Lambda);
            Name = sprintf('%s/%s', Band.Family, Band.Band);
            Kind = 'filter';
        elseif isnumeric(Band) && size(Band, 2) == 2 && size(Band, 1) >= 2
            T    = tableThroughput(Band, Lambda);
            Name = 'table';
            Kind = 'table';
        else
            error('imUtil:calib:resolveBandCurve:UnknownBand', ...
                  ['Band must be a PhotCalibTrans, {Family,Band}, a [lambda,T] ', ...
                   'matrix, an AstroTransmission, or a resolved curve.']);
        end
        T = T(:);
        T(~isfinite(T) | T < 0) = 0;

        if isstruct(Atm)
            T = T .* atmTransmission(Lambda, fillAtmDefaults(Atm, []), Args.AtmMinWave);
        end
    end

    PeakT = max(T);
    if ~(PeakT > 0)
        error('imUtil:calib:resolveBandCurve:ZeroThroughput', ...
              'Band %s has no throughput on the wavelength grid [%g, %g] A.', ...
              Name, Lambda(1), Lambda(end));
    end
    T = T ./ PeakT;

    % ---- reference spectrum (magnitude system) -----------------------
    FnuAB = constant.Fnu('SI');      % 3631 Jy in W/m^2/Hz
    switch MagSystem
        case 'AB'
            RefFnu = FnuAB .* ones(size(Lambda));
        case 'RefSlope'
            RefFnu = FnuAB .* (Lambda ./ RefPivot) .^ RefSlope;
        case 'Vega'
            V = astro.mag.specVega;                          % [A, erg/s/cm^2/A]
            FlamSI = V(:,2) .* 1e7;                          % W/m^2/m
            FnuV   = FlamSI .* (V(:,1) .* 1e-10).^2 ./ constant.c('SI');   % W/m^2/Hz
            RefFnu = interp1(V(:,1), FnuV, Lambda, 'linear', 0);
    end
    if ~strcmp(MagSystem, 'RefSlope')
        RefSlope = NaN;
        RefPivot = NaN;
    end

    if ~isempty(Args.Name)
        Name = char(Args.Name);
    end

    Curve = struct('Lambda', Lambda, 'T', T, 'RefFnu', RefFnu(:), ...
                   'MagSystem', MagSystem, 'RefSpecSlope', RefSlope, ...
                   'RefSpecPivot', RefPivot, 'Atmosphere', {Atm}, ...
                   'Kind', Kind, 'Name', Name, 'IsBandCurve', true);
end

% =====================================================================
function T = tableThroughput(Mat, Lambda)
    % Interpolate a [lambda T] table onto Lambda, zero outside its range.
    [W, Iu] = unique(Mat(:,1));
    T = interp1(W, Mat(Iu,2), Lambda, 'linear', 0);
end

function [T, Name] = pcThroughput(PC, Lambda, Atm, AtmMinWave)
    % Throughput of a PhotCalibTrans model, without Norm, on Lambda.
    %   The model components are evaluated on PC.TransWvl only (they are not
    %   valid far outside it) and interpolated, zero outside.
    if isempty(PC.TransModel)
        error('imUtil:calib:resolveBandCurve:NoModel', ...
              'The PhotCalibTrans object has no TransModel (not calibrated?).');
    end
    W     = PC.TransWvl(:);
    Funs  = PC.TransModel.Funs;
    IsAtm = arrayfun(@(F) isAtmFun(F.Handle), Funs);
    IsNrm = arrayfun(@(F) contains(handleName(F.Handle), 'normalization'), Funs);

    TInstr = evalFuns(Funs(~IsAtm & ~IsNrm), W);
    if ischar(Atm) && strcmp(Atm, 'fitted')
        TAtm = evalFuns(Funs(IsAtm), W);
        TAtm(W < AtmMinWave) = 0;
    elseif ischar(Atm)                       % 'none'
        TAtm = ones(size(W));
    else                                     % reference atmosphere
        AllPar = PC.TransModel.getAllFunPar();
        Fitted = struct();
        Names  = fieldnames(fillAtmDefaults(struct(), []));
        for In = 1:numel(Names)
            Idx = find(strcmp(AllPar.Name, Names{In}), 1);
            if ~isempty(Idx)
                Fitted.(Names{In}) = AllPar.Val(Idx);
            end
        end
        TAtm = atmTransmission(W, fillAtmDefaults(Atm, Fitted), AtmMinWave);
    end
    T = interp1(W, TInstr(:) .* TAtm(:), Lambda, 'linear', 0);
    T(~isfinite(T) | T < 0) = 0;
    Name = 'PhotCalibTrans';
end

function Y = evalFuns(Funs, X)
    % Product of CompositeFun component functions at their stored parameters.
    Y = ones(numel(X), 1);
    for If = 1:numel(Funs)
        H = Funs(If).Handle;
        if ischar(H) || isstring(H)
            H = str2func(char(H));
        end
        Opt = Funs(If).OptionalArgs;
        if isempty(Opt)
            Opt = {};
        end
        Yi = H(X(:), Funs(If).Par(:).', Opt{:});
        Y  = Y .* Yi(:);
    end
end

function Name = handleName(H)
    if isa(H, 'function_handle')
        Name = lower(func2str(H));
    else
        Name = lower(char(H));
    end
end

function Flag = isAtmFun(H)
    Name = handleName(H);
    Flag = any(contains(Name, {'rayleightransmission','ozonetransmission', ...
                               'aerosoltransmission','watertransmission','umgtransmission'}));
end

function S = fillAtmDefaults(S, Fallback)
    % Fill missing reference-atmosphere fields from Fallback, then from the
    % imUtil.calib.predefSeqCompositeFun defaults. Unknown fields are an error.
    Def = struct('ZenithAngle_deg', 45, 'Pressure_mbar', 965, 'DobsonUnits', 300, ...
                 'TauAod500', 0.084, 'AngstromExponent', 0.6, 'PWV_cm', 1.4, ...
                 'Temperature_C', 15, 'Co2_ppm', 395);
    Known = fieldnames(Def);
    Given = fieldnames(S);
    Bad   = setdiff(Given, Known);
    if ~isempty(Bad)
        error('imUtil:calib:resolveBandCurve:UnknownAtmField', ...
              'Unknown reference-atmosphere field(s): %s. Known: %s.', ...
              strjoin(Bad, ', '), strjoin(Known, ', '));
    end
    for Ik = 1:numel(Known)
        K = Known{Ik};
        if ~isfield(S, K)
            if isstruct(Fallback) && isfield(Fallback, K)
                S.(K) = Fallback.(K);
            else
                S.(K) = Def.(K);
            end
        end
    end
end

function T = atmTransmission(Lambda, P, AtmMinWave)
    % Product of the five atmospheric components used by PhotCalibTrans.
    L  = Lambda(:);
    Za = P.ZenithAngle_deg;
    T  = astro.transmission.rayleighTransmission(L, [Za, P.Pressure_mbar]);
    T  = T(:) .* reshape(astro.transmission.aerosolTransmission(L, [Za, P.TauAod500, P.AngstromExponent]), [], 1);
    T  = T    .* reshape(astro.transmission.ozoneTransmission(L, [Za, P.DobsonUnits]), [], 1);
    T  = T    .* reshape(astro.transmission.waterTransmission(L, [Za, P.PWV_cm, P.Pressure_mbar]), [], 1);
    T  = T    .* reshape(astro.transmission.umgTransmission(L, [Za, P.Temperature_C, P.Pressure_mbar, P.Co2_ppm]), [], 1);
    T(L < AtmMinWave) = 0;
    T(~isfinite(T) | T < 0) = 0;
    T = min(T, 1);
end
