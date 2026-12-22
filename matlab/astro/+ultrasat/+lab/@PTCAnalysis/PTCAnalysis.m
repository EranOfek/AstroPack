classdef PTCAnalysis < Component
    % Reproduce the DESY PTC / dark-current / threshold analysis of a lab device.
    %   Works on the frames of one device directory (see ultrasat.lab.readPTC):
    %   ZE (zero exposure), D (dark, exposure ladder) and B (bright,
    %   intensity ladder) TIFF frames plus the PTC_Config.xlsx sidecar.
    %   Pipeline (run):
    %     read          - inventory of frames and sidecars
    %     subtractZero  - bias frame from the ZE frames (Combiner); bias level
    %                     and read noise (temporal / frame-difference / spatial)
    %     combineSteps  - per step: combined signal, temporal / frame-difference /
    %                     spatial variance
    %     fitResponse   - per-pixel linear fit of signal vs exposure (D) or
    %                     vs intensity (B), using only the steps whose signal
    %                     lies inside FitRange (as in DESY UC-3400-TN175-05),
    %                     or the steps listed in FitSteps
    %     fitGain       - PTC gain [ADU/e-] from variance vs mean (B ladder)
    %     threshold     - dark method: -Intercept; light method:
    %                     DC*ExpSen - Intercept; ADU and e-
    %   Frames are read with ultrasat.lab.readPTC: by default the high-gain
    %   half in the DESY orientation (see its Gain / Orient arguments).
    %   Two modes: 'region' (CCDSEC read into memory, default the DESY
    %   100x100 region) and 'full' (whole die, streamed step by step; only
    %   the fit maps and the running sums are kept). perPixelFits and
    %   stepFixedPattern work in both: in full mode they stream the ladder
    %   themselves from the frame inventory, so combineSteps is not needed
    %   and every frame is read exactly once (see accumulateFit / solveFit).
    %   The conversion gain for ADU->e- is the measured PTC gain unless the
    %   GainADU property is set (override, e.g. the DESY 1.05 ADU/e-).
    %   With Parity='rawcol' every statistic is also computed separately for
    %   the pixels in even and odd columns of the stored TIFF (the readout
    %   columns; rows in the DESY orientation) and compared in summary.
    %   For the individual-pixel regime (comparison of setups rather than
    %   reproduction of the deck) the pipeline above is followed by
    %     badColumns        - flag / mask the bad readout columns
    %     zeroNoiseStats    - bias common mode, fixed pattern, read noise
    %                         and its intrinsic pixel-to-pixel spread
    %     perPixelFits      - weighted per-pixel ladder fits below the
    %                         linearity limit, with the analytic fit noise
    %     stepFixedPattern  - per-step fixed pattern (PRNU, DSNU)
    %     localSpread       - pixel-to-pixel spread of a map, with the
    %                         structure above the block scale removed
    %     perPixelThreshold - per-pixel thresholds, dark current, PRNU
    %     noiseBudget       - sigma_eff and SNR versus signal in electrons
    % Author : A.M. Krassilchtchikov (Sep 2026)
    % Example: P = ultrasat.lab.PTCAnalysis('/data/LOT_TH02954_W04_D07');
    %          P.run;  S = P.summary;
    %          P.plotResponse('D'); P.plotHistograms('D'); P.plotPTC;
    %          F = ultrasat.lab.PTCAnalysis('/data/LOT_TH02954_W04_D07', 'CCDSEC',[]);
    %          F.run;  F.plotMaps('D');

    properties
        % input
        DeviceDir  = '';                      % device directory
        Test       = 'PTC_int_hr';            % test sub-directory / frame tag
        CCDSEC     = [1361 1460 1861 1960];   % [Xmin Xmax Ymin Ymax] in the returned orientation; [] = full die (DESY rows 1860:1960, cols 1360:1460, 0-based)
        Gain       = 'high';                  % readPTC 'Gain': 'high' | 'low' | 'raw'
        Orient     = 'desy';                  % readPTC 'Orient': 'desy' | 'tiff'
        % options
        Combiner   = 'mean';                  % 'mean' | 'median' for ZE frames and step repeats
        MedianMaxFrames = 0;                  % combine a step of at most this many frames by their MEDIAN, whatever Combiner says (0 = never). A step averaged from a handful of frames is moved by a third of a particle's deposit when one frame catches one, and at the end of a ladder that tilts the per-pixel fit; the median of three drops such a frame. Defaults to the environment variable ULTRASAT_PTC_MEDIAN_MAXFRAMES when it is set, so a campaign can ask for it without every caller passing it
        FitRange   = [1000 2500];             % [ADU] signal window of the response fits; 1x2 for both types or 2x2 (row 1 = D, row 2 = B)
        FitSteps   = struct('D',[], 'B',[]);  % explicit step numbers to fit (overrides FitRange when non-empty); 'auto' = steps whose median signal is inside FitRange, topped up to AutoMinSteps with the nearest steps; an empty window falls back to the steps above AutoMinFrac of the top median (region mode only)
        AutoMinSteps = 3;                     % 'auto' selection: minimum number of steps
        AutoMinFrac  = 0.15;                  % 'auto' selection: fallback lower limit as a fraction of the highest step median
        IntensityScale = 1000;                % bright X = Bright_Intensity * IntensityScale ("int" of the DESY plots = config value x 1000)
        GainRange  = [300 2500];              % [ADU] mean-signal window of the PTC gain fit (below the 3-5 kADU variance dip; validated against the deck)
        SatLevel   = 15000;                   % [ADU] steps with a mean above this are excluded from the gain fit (ADC 16383 - zero ~400 saturates at ~15985)
        GainADU    = [];                      % [ADU/e-] conversion override for ADU->e-; [] = measured PTC gain
        GainEstimator = 'temporal';           % PTC variance estimator used for GainUsed: 'temporal' | 'diff' | 'spatial'
        ExpSen     = [];                      % [s] sensor exposure of the bright frames; [] = PTC_ExpTime - ExpTimeOffset
        ExpTimeOffset = 0;                    % [s] subtracted from the B and D exposure times. The commanded exposure of this tester is t_exp = RO_time + Reset_delay, RO_time being the full-die readout (config zDUT_ExpTimeOffset, 12.3292 s on a 4742-row device), so the CHARGE-COLLECTING interval is t_exp - RO_time. 0 reproduces every result before October 2026. With the ucfits source it may also be 'ro': subtract the readout time MEASURED in that run's telemetry.
        DropFrames = {};                      % ucfits source: file-name fragments of frames to leave out (acquisition faults)
        Parity     = 'none';                  % 'none' | 'rawcol': also split all statistics by raw-TIFF column parity
        Verbosity  = 0;
    end

    properties (SetAccess = protected)
        Mode       = '';                      % 'region' | 'full'
        Frames                                % table from readPTC (inventory)
        Sidecar                               % Result, Log, Config, Calib
        Info       = struct;                  % Lot, Wafer, Device, Base
        ParityMap                             % logical map, true = odd raw-TIFF column (Parity='rawcol')
        AI                                    % AstroImage array (region mode only)
        Zero                                  % bias frame (single); with a run PAIR this is the frame of the run named by ZeroRoles{1}
        ZeroByRole = struct;                  % bias frame per run role ('dark','bright') when the ZE frames come from more than one run
        ZeroNoiseByRole = struct;             % per-role read-noise map, same split as ZeroByRole
        ZeroRoles  = {};                      % the roles present, in the order they were combined
        ZeroOffset = struct;                  % [ADU] mean level of each role's bias frame minus that of ZeroRoles{1}
        ZeroNoise                             % per-pixel std of the ZE frames (read-noise map)
        NZero      = 0;
        ZeroStats  = struct;                  % bias level and read noise (see zeroStats)
        Dark       = struct;                  % ladder of the D frames (see combineSteps)
        Bright     = struct;                  % ladder of the B frames
        DarkFit    = struct;                  % fitResponse('D')
        BrightFit  = struct;                  % fitResponse('B')
        PTC        = struct;                  % fitGain
        Threshold  = struct;                  % threshold
    end

    methods % constructor
        function Obj = PTCAnalysis(DeviceDir, Args)
            % Construct a PTCAnalysis object.
            % Input  : - Device directory. Default is ''.
            %          * ...,key,val,... any public property, e.g.
            %            'Test', 'CCDSEC', 'Gain', 'Orient', 'Combiner',
            %            'FitRange', 'FitSteps', 'IntensityScale', 'GainRange',
            %            'SatLevel', 'GainADU', 'GainEstimator', 'ExpSen',
            %            'ExpTimeOffset', 'Parity',
            %            'Verbosity'.
            % Output : - A PTCAnalysis object (nothing read yet).
            % Example: P = ultrasat.lab.PTCAnalysis(Dir, 'CCDSEC',[1 200 1 200]);
            arguments
                DeviceDir           = '';
                Args.Test           = 'PTC_int_hr';
                Args.CCDSEC         = [1361 1460 1861 1960];
                Args.Gain           = 'high';
                Args.Orient         = 'desy';
                Args.Combiner       = 'mean';
                Args.MedianMaxFrames = [];      % [] = the ULTRASAT_PTC_MEDIAN_MAXFRAMES default
                Args.FitRange       = [1000 2500];
                Args.FitSteps       = struct('D',[], 'B',[]);
                Args.AutoMinSteps   = 3;
                Args.AutoMinFrac    = 0.15;
                Args.IntensityScale = 1000;
                Args.GainRange      = [300 2500];
                Args.SatLevel       = 15000;
                Args.GainADU        = [];
                Args.GainEstimator  = 'temporal';
                Args.ExpSen         = [];
                Args.ExpTimeOffset  = 0;
                Args.DropFrames     = {};
                Args.Parity         = 'none';
                Args.Verbosity      = 0;
            end
            Obj.DeviceDir = DeviceDir;
            Fn = fieldnames(Args);
            for If=1:1:numel(Fn)
                if isempty(Args.(Fn{If})) && strcmp(Fn{If}, 'MedianMaxFrames')
                    continue      % left to the environment default below
                end
                Obj.(Fn{If}) = Args.(Fn{If});
            end
            if isempty(Args.MedianMaxFrames)
                Ev = getenv('ULTRASAT_PTC_MEDIAN_MAXFRAMES');
                if ~isempty(Ev)
                    Obj.MedianMaxFrames = str2double(Ev);
                end
            end
        end
    end

    methods % pipeline
        function Obj = run(Obj)
            % Run the whole analysis: read, subtractZero, combineSteps,
            % fitResponse (D and B), fitGain, threshold.
            % Example: P.run
            Obj.read;
            Obj.subtractZero;
            Obj.combineSteps;
            Obj.fitResponse('D');
            Obj.fitResponse('B');
            Obj.fitGain;
            Obj.threshold;
        end

        function Obj = read(Obj)
            % Read the frame inventory and sidecars; in region mode also the pixels.
            % Sets Mode ('region' if CCDSEC is given, 'full' otherwise).
            % Example: P.read
            if isempty(Obj.CCDSEC)
                Obj.Mode = 'full';
                [~, Obj.Frames, Obj.Sidecar] = ultrasat.lab.readPTC(Obj.DeviceDir, 'Test',Obj.Test, 'ReadImage',false, ...
                                                       'Gain',Obj.Gain, 'Orient',Obj.Orient, ...
                                                       'ExpTimeOffset',Obj.ExpTimeOffset, 'DropFrames',Obj.DropFrames);
                Obj.AI = [];
            else
                Obj.Mode = 'region';
                [Obj.AI, Obj.Frames, Obj.Sidecar] = ultrasat.lab.readPTC(Obj.DeviceDir, 'Test',Obj.Test, ...
                                                       'CCDSEC',Obj.CCDSEC, 'Gain',Obj.Gain, 'Orient',Obj.Orient, ...
                                                       'ExpTimeOffset',Obj.ExpTimeOffset, 'DropFrames',Obj.DropFrames, 'Verbosity',Obj.Verbosity);
            end
            R = Obj.Sidecar.Result.Info;
            if isfield(R, 'Base')
                % the DESY FITS reader names the unit itself: there is no
                % common file-name stem to strip the test tag from
                Base = R.Base;
            else
                Base = regexprep(Obj.Frames.FileName{1}, ['_', Obj.Test, '_#.*$'], '');
            end
            Obj.Info = struct('Lot',R.LOTID, 'Wafer',R.WaferID, 'Device',R.DeviceNo, ...
                              'Base',Base, 'Test',Obj.Test);
            if isempty(Obj.ExpSen) && ~isempty(Obj.Sidecar.Config) && isfield(Obj.Sidecar.Config, 'PTC_ExpTime')
                % the sensor exposure of the bright frames is a COLLECTING time
                % like any other, so the offset applies to it too
                Obj.ExpSen = Obj.Sidecar.Config.PTC_ExpTime(1) - Obj.offsetValue('bright');
            end
            Obj.ParityMap = [];
            if strcmpi(Obj.Parity, 'rawcol')
                Obj.ParityMap = Obj.parityMap;
            end
        end

        function Map = parityMap(Obj)
            % Logical map of the pixels read (true = odd raw-TIFF column,
            % counting from 1 at the first column of the selected half),
            % derived from the RAWSEC / RAWXOFF / ORIENT header keys.
            % Example: Map = P.parityMap
            if strcmp(Obj.Mode, 'region')
                H = Obj.AI(1).HeaderData;
            else
                A0 = ultrasat.lab.readPTC(Obj.DeviceDir, 'Test',Obj.Test, 'ReadImage',false, 'Gain',Obj.Gain, 'Orient',Obj.Orient);
                H  = A0(1).HeaderData;
            end
            RawSec = sscanf(H.getVal('RAWSEC'), '[%d:%d,%d:%d]').';
            Xoff   = H.getVal('RAWXOFF');
            Ny     = H.getVal('NAXIS2');
            Nx     = H.getVal('NAXIS1');
            switch lower(H.getVal('ORIENT'))
                case 'tiff'
                    RawCol = RawSec(1) - Xoff + (0:Nx-1);            % per output column
                    Map    = repmat(mod(RawCol, 2)==1, Ny, 1);
                case 'desy'
                    RawCol = RawSec(2) - Xoff - (0:Ny-1).';         % per output row (descending)
                    Map    = repmat(mod(RawCol, 2)==1, 1, Nx);
                case 'ucfits'
                    % the FITS array is stored with the readout columns along
                    % its rows already, so the index simply ascends
                    RawCol = RawSec(3) + (0:Ny-1).';                % per output row (ascending)
                    Map    = repmat(mod(RawCol, 2)==1, 1, Nx);
                otherwise
                    error('ultrasat:lab:PTCAnalysis:orient', 'Unknown ORIENT %s', H.getVal('ORIENT'));
            end
        end

        function Ind = zeroRoleIndex(Obj, Role)
            % Planes of the ZE cube that come from the run playing Role.
            %   The cube returned by loadFrames follows the ZE rows of the
            %   frame inventory in order, in both modes, so the file names
            %   identify the planes.
            Flag  = strcmp(Obj.Frames.FrameType, 'ZE');
            Files = Obj.Frames.FileName(Flag);
            C     = Obj.Sidecar.Config;
            Field = [upper(Role(1)), lower(Role(2:end)), 'Run'];
            if isempty(C) || ~isfield(C, Field) || isempty(C.(Field))
                Ind = 1:numel(Files);
            else
                Ind = find(contains(Files, C.(Field))).';
            end
        end

        function Obj = splitZero(Obj, Cube)
            % One bias frame per run role, when the ZE frames come from a pair
            % of runs. ZeroOffset records how far each role's bias level sits
            % from the first one: that difference is a property of the run, it
            % is not a threshold, and it must not end up in a ladder intercept.
            Obj.ZeroByRole = struct;
            Obj.ZeroNoiseByRole = struct;
            Obj.ZeroRoles  = {};
            Obj.ZeroOffset = struct;
            C = Obj.Sidecar.Config;
            if isempty(C) || ~isfield(C, 'DarkRun') || ~isfield(C, 'BrightRun')
                return;                       % not a run pair: nothing to split
            end
            Roles = {};
            for Rn = {'dark', 'bright'}
                Ind = Obj.zeroRoleIndex(Rn{1});
                Field = [upper(Rn{1}(1)), lower(Rn{1}(2:end)), 'Run'];
                if isempty(Ind) || isempty(C.(Field))
                    continue;
                end
                Obj.ZeroByRole.(Rn{1}) = Obj.combine(Cube(:,:,Ind));
                % the read noise of that role's own frames. The primary role's
                % noise map is ZeroNoise; this is what the OTHER ladder's frames
                % measure, which is a different readout and need not agree.
                if numel(Ind) > 1
                    Obj.ZeroNoiseByRole.(Rn{1}) = std(double(Cube(:,:,Ind)), 0, 3);
                end
                Roles{end+1} = Rn{1};                                      %#ok<AGROW>
            end
            if numel(Roles)<2
                Obj.ZeroByRole = struct;      % one run only: the plain path
                Obj.ZeroNoiseByRole = struct;
                return;
            end
            Obj.ZeroRoles = Roles;
            Ref = mean(Obj.ZeroByRole.(Roles{1})(:));
            for Ir=1:1:numel(Roles)
                Obj.ZeroOffset.(Roles{Ir}) = mean(Obj.ZeroByRole.(Roles{Ir})(:)) - Ref;
            end
        end

        function Z = zeroFor(Obj, Type)
            % The bias frame a given ladder is referenced to.
            Z = Obj.Zero;
            if isempty(Obj.ZeroRoles)
                return;
            end
            switch Type
                case 'B'
                    Role = 'bright';
                otherwise
                    Role = 'dark';
            end
            if isfield(Obj.ZeroByRole, Role)
                Z = Obj.ZeroByRole.(Role);
            end
        end

        function Off = offsetValue(Obj, Role)
            % ExpTimeOffset as a number [s]. 'ro' means the readout time
            % MEASURED in the telemetry of the run playing Role.
            if isnumeric(Obj.ExpTimeOffset)
                Off = Obj.ExpTimeOffset;
                return;
            end
            if nargin<2 || isempty(Role)
                Role = 'dark';
            end
            C = Obj.Sidecar.Config;
            Field = ['RO_Time', upper(Role(1)), lower(Role(2:end))];
            if ~isempty(C) && isfield(C, Field) && isfinite(C.(Field))
                Off = C.(Field);
            else
                error('ultrasat:lab:PTCAnalysis:offset', ...
                      'ExpTimeOffset=''%s'' needs a measured readout time for the %s run', ...
                      char(Obj.ExpTimeOffset), Role);
            end
        end

        function Obj = subtractZero(Obj)
            % Build the bias frame from the ZE frames (Combiner), its per-pixel
            % noise, and the bias-level / read-noise statistics (ZeroStats,
            % see zeroStats; also per column parity when Parity is set).
            % The subtraction itself is applied when steps are loaded.
            % Example: P.subtractZero
            Cube = Obj.loadFrames('ZE', []);
            if isempty(Cube)
                error('ultrasat:lab:PTCAnalysis:noZero', 'No ZE frames in %s', Obj.DeviceDir);
            end
            Obj.splitZero(Cube);
            if ~isempty(Obj.ZeroRoles)
                % A run pair: the bias level is a property of the run, so each
                % ladder is referenced to the zero frames of its OWN run and
                % the read noise is measured within one run, not across two.
                Cube = Cube(:,:,Obj.zeroRoleIndex(Obj.ZeroRoles{1}));
            end
            Obj.NZero     = size(Cube, 3);
            Obj.Zero      = Obj.combine(Cube);
            Obj.ZeroNoise = std(Cube, 0, 3);
            Obj.ZeroStats = ultrasat.lab.PTCAnalysis.zeroStats(Cube, Obj.Zero, Obj.ZeroNoise, true(size(Obj.Zero)));
            if ~isempty(Obj.ParityMap)
                Obj.ZeroStats.Parity.Even = ultrasat.lab.PTCAnalysis.zeroStats(Cube, Obj.Zero, Obj.ZeroNoise, ~Obj.ParityMap);
                Obj.ZeroStats.Parity.Odd  = ultrasat.lab.PTCAnalysis.zeroStats(Cube, Obj.Zero, Obj.ZeroNoise,  Obj.ParityMap);
            end
        end

        function Obj = combineSteps(Obj)
            % Per step (D and B): combined bias-subtracted signal and the three
            % variance estimators. Fills Dark and Bright with fields:
            %   X       - exposure time [s] (D) or intensity (B, Bright_Intensity*IntensityScale) per step
            %   Step    - step numbers
            %   Nframes - repeats per step
            %   Mean    - [Ny Nx Nstep] combined signal (region mode only)
            %   VarTemporal - [Ny Nx Nstep] per-pixel variance over repeats (region mode only)
            %   RegionMean, RegionVarTemporal, RegionVarDiff, RegionVarSpatial
            %           - per-step scalars over all pixels read: mean signal,
            %             mean per-pixel variance over the repeats, variance of
            %             (frame1-frame2)/sqrt(2), mean over repeats of the
            %             spatial variance of a single frame (includes PRNU/FPN)
            % In full mode the per-pixel cubes are not kept; the response
            % fit sums are accumulated instead (see fitResponse).
            % Example: P.combineSteps
            Obj.Dark   = Obj.ladder('D');
            Obj.Bright = Obj.ladder('B');
        end

        function Obj = fitResponse(Obj, Type)
            % Per-pixel linear fit of signal vs X inside FitRange (per type),
            % or of the steps listed in FitSteps.(Type) when non-empty, or of
            % the steps chosen by the 'auto' rule (see FitSteps) from the
            % median ladder of the region.
            % Input  : - 'D' (signal vs exposure time) or 'B' (vs intensity).
            % Output : - Obj with DarkFit / BrightFit: Slope, Intercept,
            %            ResidRMS, Nused maps; Used [Ny Nx Nstep] (region
            %            mode); Median*/Std* summaries; FitRange, FitSteps, X.
            % Example: P.fitResponse('D')
            L = Obj.ladderOf(Type);
            if strcmp(Obj.Mode, 'region')
                if ~isfield(L, 'Mean')
                    error('ultrasat:lab:PTCAnalysis:order', 'Run combineSteps before fitResponse');
                end
                [Range, Steps] = Obj.fitSelection(Type, L.Step, L);
                Fit = Obj.fitMasked(L.Mean(:,:,Steps), L.X(Steps), Range);
                if ~all(Steps)
                    Used = false(size(L.Mean));
                    Used(:,:,Steps) = Fit.Used;
                    Fit.Used = Used;
                end
            else
                Fit = L.Fit;   % accumulated while streaming
            end
            [Fit.FitRange, ~, Fit.FitSteps] = Obj.fitSelection(Type, L.Step, L);
            Fit.X        = L.X;
            Fit.Type     = Type;
            Fit = Obj.fitSummary(Fit);
            if ~isempty(Obj.ParityMap)
                Fit.Parity.Even = Obj.fitSummary(Fit, ~Obj.ParityMap);
                Fit.Parity.Odd  = Obj.fitSummary(Fit,  Obj.ParityMap);
            end
            if strcmp(Type, 'D')
                Obj.DarkFit = Fit;
            else
                Obj.BrightFit = Fit;
            end
        end

        function Obj = fitGain(Obj)
            % PTC gain from variance vs mean of the bright ladder.
            % For each estimator ('temporal', 'diff', 'spatial') a straight
            % line Var = Gain*Mean + Offset is fitted to the steps whose
            % mean lies inside GainRange and below SatLevel. Gain is in
            % ADU/e-; the shot-noise reference is Var = Mean (Gain = 1).
            % Output : - Obj.PTC with Mean, VarTemporal, VarDiff, VarSpatial
            %            (per step), Fit.(estimator) = Gain, Offset, Npts,
            %            GainMeasured (GainEstimator), GainUsed, GainSource.
            % Example: P.fitGain
            P = Obj.gainOfLadder(Obj.Bright);
            P.ReadNoiseFromOffset = sqrt(max(P.Fit.temporal.Offset, 0));   % [ADU] Var = Gain*Mean + Offset
            if isfield(Obj.Bright, 'Parity')
                P.Parity.Even = Obj.gainOfLadder(Obj.Bright.Parity.Even);
                P.Parity.Odd  = Obj.gainOfLadder(Obj.Bright.Parity.Odd);
            end
            P.GainMeasured = P.Fit.(Obj.GainEstimator).Gain;
            if isempty(Obj.GainADU)
                P.GainUsed   = P.GainMeasured;
                P.GainSource = ['measured (', Obj.GainEstimator, ')'];
            else
                P.GainUsed   = Obj.GainADU;
                P.GainSource = 'override';
            end
            Obj.PTC = P;
        end

        function Obj = threshold(Obj)
            % Threshold maps from the response fits.
            %   Dark method : ThresholdADU = -DarkFit.Intercept
            %   Light method: ThresholdADU = DC*ExpSen - BrightFit.Intercept,
            %                 DC = DarkFit.Slope [ADU/s], ExpSen [s]: the dark
            %                 signal accumulated during the bright exposure
            %                 fills part of the threshold, so it is added back.
            %   Electrons   : ADU / PTC.GainUsed (measured, or GainADU override)
            % Threshold is positive = electrons lost. The DESY deck quotes the
            % corrected intercept, i.e. -ThresholdE (e.g. -2.3 - 6.1*15 = -92.3).
            % Summary values are medians over pixels; the light summary uses
            % the median DC (as in the deck).
            % Example: P.threshold
            G = Obj.PTC.GainUsed;
            T = struct('GainUsed',G, 'GainSource',Obj.PTC.GainSource, 'ExpSen',Obj.ExpSen);
            if ~isempty(fieldnames(Obj.DarkFit))
                T.DarkADU = -Obj.DarkFit.Intercept;
                T.DarkE   = T.DarkADU./G;
                T.MedianDarkADU = median(T.DarkADU(:), 'omitnan');
                T.StdDarkADU    = std(T.DarkADU(:), 'omitnan');
                T.MedianDarkE   = T.MedianDarkADU./G;
                T.StdDarkE      = T.StdDarkADU./G;
            end
            if ~isempty(fieldnames(Obj.BrightFit)) && ~isempty(fieldnames(Obj.DarkFit))
                DCterm = Obj.DarkFit.Slope.*Obj.ExpSen;
                T.LightADU = DCterm - Obj.BrightFit.Intercept;
                T.LightE   = T.LightADU./G;
                T.MedianDCtermADU = Obj.DarkFit.MedianSlope.*Obj.ExpSen;
                T.MedianLightADU  = T.MedianDCtermADU - Obj.BrightFit.MedianIntercept;
                T.StdLightADU     = Obj.BrightFit.StdIntercept;
                T.MedianLightE    = T.MedianLightADU./G;
                T.StdLightE       = T.StdLightADU./G;
            end
            if ~isempty(Obj.ParityMap)
                for Pn = {'Even','Odd'}
                    Q = struct;
                    Mask = Obj.parityMask(Pn{1});
                    if isfield(T, 'DarkADU')
                        Q.MedianDarkADU = median(T.DarkADU(Mask), 'omitnan');
                        Q.StdDarkADU    = std(T.DarkADU(Mask), 'omitnan');
                        Q.MedianDarkE   = Q.MedianDarkADU./G;
                    end
                    if isfield(T, 'LightADU')
                        Fd = Obj.DarkFit.Parity.(Pn{1});
                        Fb = Obj.BrightFit.Parity.(Pn{1});
                        Q.MedianLightADU = Fd.MedianSlope.*Obj.ExpSen - Fb.MedianIntercept;
                        Q.StdLightADU    = Fb.StdIntercept;
                        Q.MedianLightE   = Q.MedianLightADU./G;
                    end
                    T.Parity.(Pn{1}) = Q;
                end
            end
            Obj.Threshold = T;
        end

        function Files = writeFITS(Obj, OutDir, Args)
            % Export the frames of this device as FITS (see ultrasat.lab.writeFITS).
            % Input  : - Output directory ([] = <DeviceDir>/FITS).
            %          * ...,key,val,... passed to ultrasat.lab.writeFITS
            %            ('Gain', 'FrameType', 'Step', 'FrameIndex',
            %            'Saturate', 'OverWrite', 'Verbosity'); the Test and
            %            Orient of the object are used.
            % Output : - Cell array of FITS files.
            % Example: P.writeFITS('/data/fits', 'Gain','high')
            arguments
                Obj
                OutDir                    = [];
                Args.Gain                 = 'both';
                Args.FrameType            = 'all';
                Args.Step                 = [];
                Args.FrameIndex           = [];
                Args.Saturate             = 16383;
                Args.OverWrite            = false;
                Args.Verbosity            = Obj.Verbosity;
            end
            C = namedargs2cell(Args);
            Files = ultrasat.lab.writeFITS(Obj.DeviceDir, OutDir, 'Test',Obj.Test, 'Orient',Obj.Orient, C{:});
        end

        function S = summary(Obj)
            % Collect the deck-style numbers into one structure.
            % Output : - Structure with Info, Mode, Npix, Dark/Bright fit
            %            medians and stds, Nused mode, gains, thresholds.
            % Example: S = P.summary
            S = Obj.Info;
            S.Mode     = Obj.Mode;
            S.Combiner = Obj.Combiner;
            S.Gain     = Obj.Gain;
            S.Orient   = Obj.Orient;
            S.IntensityScale = Obj.IntensityScale;
            for T = {'D','DarkFit'; 'B','BrightFit'}.'
                F = Obj.(T{2});
                if ~isempty(fieldnames(F))
                    S.(T{2}) = struct('MedianSlope',F.MedianSlope, 'StdSlope',F.StdSlope, ...
                                      'MedianIntercept',F.MedianIntercept, 'StdIntercept',F.StdIntercept, ...
                                      'MedianResidRMS',F.MedianResidRMS, 'StdResidRMS',F.StdResidRMS, ...
                                      'NusedMode',F.NusedMode, 'Nsteps',numel(F.X), 'Npix',numel(F.Slope), ...
                                      'FitRange',F.FitRange, 'FitSteps',F.FitSteps);
                end
            end
            if ~isempty(fieldnames(Obj.ZeroStats))
                Z = Obj.ZeroStats;
                S.NZero               = Obj.NZero;
                S.BiasLevel           = Z.BiasLevel;
                S.BiasMean            = Z.BiasMean;
                S.BiasStd             = Z.BiasStd;
                S.ReadNoiseTemporal   = Z.ReadNoiseTemporal;
                S.ReadNoiseTemporalRMS = Z.ReadNoiseTemporalRMS;
                S.ReadNoiseDiff       = Z.ReadNoiseDiff;
                S.ReadNoiseSpatial    = Z.ReadNoiseSpatial;
                S.ReadNoiseTemporalStd = Z.ReadNoiseTemporalStd;
                if ~isempty(fieldnames(Obj.PTC))
                    S.ReadNoiseE          = Z.ReadNoiseTemporalRMS./Obj.PTC.GainUsed;
                    S.ReadNoiseFromOffset = Obj.PTC.ReadNoiseFromOffset;
                end
            end
            if ~isempty(fieldnames(Obj.PTC))
                S.GainTemporal = Obj.PTC.Fit.temporal.Gain;
                S.GainDiff     = Obj.PTC.Fit.diff.Gain;
                S.GainSpatial  = Obj.PTC.Fit.spatial.Gain;
                S.GainUsed     = Obj.PTC.GainUsed;
                S.GainSource   = Obj.PTC.GainSource;
            end
            if ~isempty(fieldnames(Obj.Threshold))
                T = Obj.Threshold;
                Fn = {'ExpSen','MedianDarkADU','StdDarkADU','MedianDarkE','StdDarkE', ...
                      'MedianDCtermADU','MedianLightADU','StdLightADU','MedianLightE','StdLightE'};
                for If=1:1:numel(Fn)
                    if isfield(T, Fn{If})
                        S.(Fn{If}) = T.(Fn{If});
                    end
                end
            end
            if ~isempty(Obj.ParityMap)
                S.Parity      = Obj.Parity;
                S.ParityTable = Obj.parityTable;
            end
        end

        function T = parityTable(Obj)
            % Table comparing the even and odd raw-column pixels: for each
            % quantity the median (or fitted value) in the two groups, their
            % difference, the difference over the standard error of the
            % median difference (1.25*std/sqrt(N) per group; NaN where no
            % per-pixel spread exists), and the relative difference.
            % Example: T = P.parityTable
            if isempty(Obj.ParityMap)
                error('ultrasat:lab:PTCAnalysis:parity', 'Run with Parity=''rawcol'' first');
            end
            Ne = nnz(~Obj.ParityMap);  No = nnz(Obj.ParityMap);
            Rows = cell(0,4);   % {Name, Even, Odd, SE}
            if isfield(Obj.ZeroStats, 'Parity')
                Ze = Obj.ZeroStats.Parity.Even;  Zo = Obj.ZeroStats.Parity.Odd;
                Rows(end+1,:) = {'BiasLevel', Ze.BiasLevel, Zo.BiasLevel, 1.25*sqrt(Ze.BiasStd.^2./Ne + Zo.BiasStd.^2./No)};
                Rows(end+1,:) = {'ReadNoiseTemporal', Ze.ReadNoiseTemporal, Zo.ReadNoiseTemporal, 1.25*sqrt(Ze.ReadNoiseTemporalStd.^2./Ne + Zo.ReadNoiseTemporalStd.^2./No)};
                Rows(end+1,:) = {'ReadNoiseDiff', Ze.ReadNoiseDiff, Zo.ReadNoiseDiff, NaN};
            end
            for Tp = {'DarkFit','Dark'; 'BrightFit','Bright'}.'
                F = Obj.(Tp{1});
                if ~isempty(fieldnames(F)) && isfield(F, 'Parity')
                    for Q = {'Slope','Intercept','ResidRMS'}
                        E  = F.Parity.Even.(['Median', Q{1}]);  O = F.Parity.Odd.(['Median', Q{1}]);
                        SE = 1.25*sqrt(F.Parity.Even.(['Std', Q{1}]).^2./Ne + F.Parity.Odd.(['Std', Q{1}]).^2./No);
                        Rows(end+1,:) = {[Tp{2}, Q{1}], E, O, SE};
                    end
                end
            end
            if isfield(Obj.PTC, 'Parity')
                for E = {'temporal','diff','spatial'}
                    Rows(end+1,:) = {['Gain_', E{1}], Obj.PTC.Parity.Even.Fit.(E{1}).Gain, Obj.PTC.Parity.Odd.Fit.(E{1}).Gain, NaN};
                end
            end
            if isfield(Obj.Threshold, 'Parity')
                for Q = {'MedianDarkADU','MedianDarkE','MedianLightADU','MedianLightE'}
                    if isfield(Obj.Threshold.Parity.Even, Q{1})
                        SE = NaN;
                        if strcmp(Q{1}, 'MedianDarkADU')
                            SE = 1.25*sqrt(Obj.Threshold.Parity.Even.StdDarkADU.^2./Ne + Obj.Threshold.Parity.Odd.StdDarkADU.^2./No);
                        end
                        Rows(end+1,:) = {['Threshold', Q{1}(7:end)], Obj.Threshold.Parity.Even.(Q{1}), Obj.Threshold.Parity.Odd.(Q{1}), SE};
                    end
                end
            end
            Even = cell2mat(Rows(:,2));  Odd = cell2mat(Rows(:,3));  SE = cell2mat(Rows(:,4));
            Diff = Even - Odd;
            T = table(Rows(:,1), Even, Odd, Diff, Diff./SE, 2*Diff./(Even+Odd), ...
                      'VariableNames', {'Quantity','Even','Odd','Diff','DiffOverSE','RelDiff'});
        end
    end

    methods % individual-pixel statistics (implemented in separate files)
        G = rawColGeom(Obj)               % raw readout-column index per image row / column
        S = badColumns(Obj, Args)         % flag and mask the bad readout columns
        S = zeroNoiseStats(Obj, Args)     % ZE common mode, fixed pattern, read noise and its intrinsic spread
        S = perPixelFits(Obj, Type, Args) % weighted per-pixel ladder fit with analytic fit noise
        S = stepFixedPattern(Obj, Type, Args) % per-step fixed pattern (PRNU / DSNU) with the temporal noise removed
        S = perPixelThreshold(Obj, Args)  % per-pixel thresholds and dark current with propagated errors
        S = noiseBudget(Obj, Args)        % sigma_eff and SNR curves in electrons
    end

    methods % plots
        function H = plotPTC(Obj, Args)
            % Plot the photon transfer curve: variance vs mean signal.
            % Input  : * ...,key,val,...
            %            'Estimator' - 'temporal' | 'diff' | 'spatial' | 'all'.
            %                   Default is 'all'.
            %            'XLim' - x range to show ([] = all). Default is [].
            %            'Axes' - axes handle; [] = new figure. Default is [].
            % Output : - Axes handle.
            % Example: P.plotPTC('Estimator','temporal', 'XLim',[0 3000])
            arguments
                Obj
                Args.Estimator = 'all';
                Args.XLim      = [];
                Args.Parity    = false;    % overlay the even / odd raw-column curves of the first estimator
                Args.Axes      = [];
            end
            H = Obj.axesOf(Args.Axes);
            P = Obj.PTC;
            Est = {'temporal','VarTemporal','ko-'; 'diff','VarDiff','bs--'; 'spatial','VarSpatial','g^:'};
            if ~strcmp(Args.Estimator, 'all')
                Est = Est(strcmp(Est(:,1), Args.Estimator), :);
            end
            hold(H, 'on');
            for Ie=1:1:size(Est,1)
                F = P.Fit.(Est{Ie,1});
                plot(H, P.Mean, P.(Est{Ie,2}), Est{Ie,3}, 'MarkerSize',4, ...
                     'DisplayName',sprintf('%s: gain = %.3f ADU/e-', Est{Ie,1}, F.Gain));
            end
            if Args.Parity && isfield(P, 'Parity')
                for Pn = {'Even','Odd'; 'r','m'}
                    Q = P.Parity.(Pn{1});
                    plot(H, Q.Mean, Q.(Est{1,2}), ['-', Pn{2}], 'LineWidth',1, ...
                         'DisplayName',sprintf('%s columns (%s): gain = %.3f', lower(Pn{1}), Est{1,1}, Q.Fit.(Est{1,1}).Gain));
                end
            end
            Xl = [0, max(P.Mean)];
            plot(H, Xl, Xl, '-', 'Color',[1 .6 0], 'DisplayName','gain = 1');
            hold(H, 'off');
            grid(H, 'on');
            if ~isempty(Args.XLim)
                xlim(H, Args.XLim);
            end
            xlabel(H, 'Mean signal [ADU]');
            ylabel(H, 'Signal variance [ADU^2]');
            title(H, sprintf('%s | PTC | %s', Obj.Info.Base, Obj.Mode), 'Interpreter','none');
            legend(H, 'Location','northwest');
        end

        function H = plotResponse(Obj, Type, Args)
            % Plot signal vs exposure (D) or vs intensity (B): median over
            % pixels with typical-sigma bars, 16/84 percentile band, a
            % sample of individual pixels, the median fit line and the
            % steps excluded from the fit (median signal outside FitRange).
            % Input  : - 'D' or 'B'.
            %          * ...,key,val,...
            %            'Npix' - number of individual pixels to draw.
            %                   Default is 300.
            %            'Axes' - axes handle; [] = new figure. Default is [].
            % Output : - Axes handle.
            % Example: P.plotResponse('D')
            arguments
                Obj
                Type
                Args.Npix   = 300;
                Args.Parity = false;    % overlay the even / odd raw-column medians
                Args.Axes   = [];
            end
            if ~strcmp(Obj.Mode, 'region')
                error('ultrasat:lab:PTCAnalysis:mode', 'plotResponse needs the per-pixel cubes (region mode)');
            end
            L   = Obj.ladderOf(Type);
            Fit = Obj.fitOf(Type);
            H   = Obj.axesOf(Args.Axes);
            Ns  = numel(L.X);
            Y   = reshape(L.Mean, [], Ns);           % [Npix Nstep]
            Npix = size(Y, 1);
            Med  = median(Y, 1, 'omitnan');
            P16  = prctile(Y, 16, 1);
            P84  = prctile(Y, 84, 1);
            Neff = arrayfun(@(N) Obj.effFrames(N), L.Nframes);       % a median is worth fewer frames
            Sig  = median(sqrt(reshape(L.VarTemporal, [], Ns)./Neff), 1, 'omitnan');   % typical sigma of the combined signal
            hold(H, 'on');
            Sel = round(linspace(1, Npix, min(Args.Npix, Npix)));
            plot(H, L.X, Y(Sel,:).', '-', 'Color',[0 .5 0 .05], 'HandleVisibility','off');
            plot(H, L.X, P16, 'k:', 'DisplayName','16 / 84 percentile');
            plot(H, L.X, P84, 'k:', 'HandleVisibility','off');
            errorbar(H, L.X, Med, Sig, 'k-o', 'MarkerFaceColor','k', 'MarkerSize',4, ...
                     'DisplayName',sprintf('median of %d pixels (bars: typ. sigma)', Npix));
            Xf = [0, max(L.X)];
            plot(H, Xf, Fit.MedianIntercept + Fit.MedianSlope.*Xf, 'r--', ...
                 'DisplayName',sprintf('median fit (%.4g %s)', Fit.MedianSlope, Obj.slopeUnit(Type)));
            UsedFrac = squeeze(mean(reshape(Fit.Used, [], Ns), 1));      % fraction of pixels using each step
            Excl = UsedFrac(:).'<0.5;
            if any(Excl)
                plot(H, L.X(Excl), Med(Excl), 'rx', 'MarkerSize',10, 'LineWidth',1.5, ...
                     'DisplayName',sprintf('excluded from fit (%d)', sum(Excl)));
            end
            if Args.Parity && ~isempty(Obj.ParityMap)
                PM = Obj.ParityMap(:);
                plot(H, L.X, median(Y(~PM,:), 1, 'omitnan'), 'b-s', 'MarkerSize',3, ...
                     'DisplayName',sprintf('even columns (slope %.4g)', Fit.Parity.Even.MedianSlope));
                plot(H, L.X, median(Y( PM,:), 1, 'omitnan'), 'm-d', 'MarkerSize',3, ...
                     'DisplayName',sprintf('odd columns (slope %.4g)', Fit.Parity.Odd.MedianSlope));
            end
            hold(H, 'off');
            grid(H, 'on');
            xlabel(H, Obj.xLabel(Type));
            ylabel(H, sprintf('%s %s - ZERO signal [ADU]', upper(Obj.Combiner), Obj.typeName(Type)));
            title(H, sprintf('%s | %s | fit: %d/%d points, median intercept = %.4g ADU', ...
                  Obj.Info.Base, Obj.typeName(Type), Fit.NusedMode, Ns, Fit.MedianIntercept), 'Interpreter','none');
            legend(H, 'Location','northwest');
        end

        function H = plotHistograms(Obj, Type, Args)
            % Histograms (log count) of the per-pixel slope, intercept and
            % residual RMS with their median and std.
            % Input  : - 'D' or 'B'.
            %          * ...,key,val,...
            %            'Nbins' - Default is 60.
            % Output : - Array of 3 axes handles.
            % Example: P.plotHistograms('D')
            arguments
                Obj
                Type
                Args.Nbins = 60;
            end
            Fit = Obj.fitOf(Type);
            figure;
            Q = {'Slope', ['slope [', Obj.slopeUnit(Type), ']']; 'Intercept', 'intercept [ADU]'; 'ResidRMS', 'residual RMS [ADU]'};
            H = gobjects(1,3);
            for Iq=1:1:3
                H(Iq) = subplot(1,3,Iq);
                V = Fit.(Q{Iq,1})(:);
                V = V(isfinite(V));
                histogram(H(Iq), V, Args.Nbins, 'FaceColor',[.7 .7 .7], 'EdgeColor',[.3 .3 .3]);
                set(H(Iq), 'YScale','log');
                hold(H(Iq), 'on');
                Yl = ylim(H(Iq));
                plot(H(Iq), Fit.(['Median', Q{Iq,1}]).*[1 1], Yl, 'r--', ...
                     'DisplayName',sprintf('median = %.4g\nstd = %.3g', Fit.(['Median', Q{Iq,1}]), Fit.(['Std', Q{Iq,1}])));
                hold(H(Iq), 'off');
                xlabel(H(Iq), Q{Iq,2});
                ylabel(H(Iq), 'pixel count');
                title(H(Iq), Q{Iq,2});
                legend(H(Iq));
            end
            sgtitle(sprintf('%s | %s | %d pixels', Obj.Info.Base, Obj.typeName(Type), numel(Fit.Slope)), 'Interpreter','none');
        end

        function H = plotMaps(Obj, Type)
            % Maps of slope, intercept and residual RMS (imagesc).
            % Input  : - 'D' or 'B'.
            % Output : - Array of 3 axes handles.
            % Example: F.plotMaps('D')
            Fit = Obj.fitOf(Type);
            figure;
            Q = {'Slope', ['slope [', Obj.slopeUnit(Type), ']']; 'Intercept', 'intercept [ADU]'; 'ResidRMS', 'residual RMS [ADU]'};
            H = gobjects(1,3);
            for Iq=1:1:3
                H(Iq) = subplot(1,3,Iq);
                M = Fit.(Q{Iq,1});
                imagesc(H(Iq), M, prctile(M(:), [1 99]));
                axis(H(Iq), 'image');
                colorbar(H(Iq));
                title(H(Iq), Q{Iq,2});
                xlabel(H(Iq), 'pixel column');
                ylabel(H(Iq), 'pixel row');
            end
            sgtitle(sprintf('%s | %s | %s', Obj.Info.Base, Obj.typeName(Type), Obj.Mode), 'Interpreter','none');
        end
    end

    methods (Static) % zero-frame statistics and masked linear regression
        function Z = zeroStats(Cube, Zero, ZeroNoise, Mask)
            % Bias level and read noise from a cube of zero-exposure frames.
            % Input  : - ZE frames [Ny Nx Nframes] (single).
            %          - Combined bias frame [Ny Nx].
            %          - Per-pixel std over the frames [Ny Nx].
            %          - Logical mask of the pixels to use.
            % Output : - Structure with (all in ADU):
            %            BiasLevel - median of the bias frame; BiasMean - its
            %            mean; BiasStd - its spatial std (fixed pattern);
            %            ReadNoiseTemporal - median over pixels of the
            %            per-pixel std across the frames (N-1; quantised
            %            for few integer frames); ReadNoiseTemporalRMS -
            %            sqrt of the mean per-pixel variance;
            %            ReadNoiseTemporalStd - spread of the std map;
            %            ReadNoiseDiff - std(F1-F2)/sqrt(2) over the pixels
            %            (free of fixed pattern); ReadNoiseSpatial - median
            %            over frames of the spatial std of a single frame
            %            (includes the fixed pattern); Npix; Nframes.
            % Example: Z = ultrasat.lab.PTCAnalysis.zeroStats(Cube, mean(Cube,3), std(Cube,0,3), true(size(Cube,1,2)))
            Nf = size(Cube, 3);
            Cube = double(Cube);  Zero = double(Zero);  ZeroNoise = double(ZeroNoise);
            Z  = struct('Npix',nnz(Mask), 'Nframes',Nf);
            Z.BiasLevel = median(Zero(Mask), 'omitnan');
            Z.BiasMean  = mean(Zero(Mask), 'omitnan');
            Z.BiasStd   = std(Zero(Mask), 'omitnan');
            Z.ReadNoiseTemporal    = median(ZeroNoise(Mask), 'omitnan');
            Z.ReadNoiseTemporalRMS = sqrt(mean(ZeroNoise(Mask).^2, 'omitnan'));
            Z.ReadNoiseTemporalStd = std(ZeroNoise(Mask), 'omitnan');
            C2 = reshape(Cube, [], Nf);
            Z.ReadNoiseSpatial = median(std(C2(Mask(:),:), 0, 1, 'omitnan'));
            Z.ReadNoiseDiff = NaN;
            if Nf>=2
                Z.ReadNoiseDiff = std(C2(Mask(:),1) - C2(Mask(:),2), 'omitnan')./sqrt(2);
            end
        end

        function S = accumulate(S, Y, X, FitRange)
            % Add one or more steps to the running sums of a masked linear fit.
            % Input  : - Sums structure (N, Sx, Sy, Sxx, Sxy, Syy) or [] to start.
            %          - Signal [Ny Nx Nstep] (single or double).
            %          - X value per step (vector of length Nstep).
            %          - [Low High] signal window; a step contributes to a
            %            pixel only if Low<=Y<=High and Y is finite.
            % Output : - Updated sums structure (double).
            % Example: S = ultrasat.lab.PTCAnalysis.accumulate([], Cube, X, [1000 2500]);
            Ns = size(Y, 3);
            if isempty(S)
                Z = zeros(size(Y,1), size(Y,2));
                S = struct('N',Z, 'Sx',Z, 'Sy',Z, 'Sxx',Z, 'Sxy',Z, 'Syy',Z);
            end
            for Is=1:1:Ns
                Yi = double(Y(:,:,Is));
                W  = isfinite(Yi) & Yi>=FitRange(1) & Yi<=FitRange(2);
                Yi(~W) = 0;
                Xi = double(X(Is));
                S.N   = S.N   + W;
                S.Sx  = S.Sx  + W.*Xi;
                S.Sy  = S.Sy  + Yi;
                S.Sxx = S.Sxx + W.*Xi.^2;
                S.Sxy = S.Sxy + Yi.*Xi;
                S.Syy = S.Syy + Yi.^2;
            end
        end

        function Fit = solve(S)
            % Solve the masked linear fit from its running sums.
            % Output : - Structure with Slope, Intercept, ResidRMS (rms of
            %            the residuals over the used points), Nused; NaN
            %            where fewer than 2 points were used.
            % Example: Fit = ultrasat.lab.PTCAnalysis.solve(S)
            D   = S.N.*S.Sxx - S.Sx.^2;
            Bad = S.N<2 | D<=0;
            D(Bad) = NaN;
            Slope     = (S.N.*S.Sxy - S.Sx.*S.Sy)./D;
            Intercept = (S.Sy - Slope.*S.Sx)./S.N;
            SS        = S.Syy - Intercept.*S.Sy - Slope.*S.Sxy;
            ResidRMS  = sqrt(max(SS, 0)./S.N);
            Slope(Bad) = NaN;  Intercept(Bad) = NaN;  ResidRMS(Bad) = NaN;
            Fit = struct('Slope',Slope, 'Intercept',Intercept, 'ResidRMS',ResidRMS, 'Nused',S.N);
        end

        function Fit = fitMasked(Y, X, FitRange)
            % Masked per-pixel linear fit of a cube (accumulate + solve).
            % Input  : - Signal [Ny Nx Nstep]; - X per step; - [Low High] window.
            % Output : - Fit structure (see solve) plus Used [Ny Nx Nstep].
            % Example: Fit = ultrasat.lab.PTCAnalysis.fitMasked(Cube, X, [1000 2500])
            S   = ultrasat.lab.PTCAnalysis.accumulate([], Y, X, FitRange);
            Fit = ultrasat.lab.PTCAnalysis.solve(S);
            Fit.Used = isfinite(Y) & Y>=FitRange(1) & Y<=FitRange(2);
        end

        function S = accumulateFit(S, Y, X, W, FitRange)
            % Add one step to the running sums of a WEIGHTED per-pixel linear fit.
            %   Streaming counterpart of the two-pass fit of perPixelFits:
            %   besides the weighted sums it keeps Swyy and the unweighted
            %   sums, so chi2 and the residual rms follow from the sums alone
            %   and every frame is read exactly once.
            % Input  : - Sums structure or [] to start.
            %          - Signal map [Ny Nx] of one step (single or double).
            %          - X value of that step (scalar).
            %          - Weight map [Ny Nx], or a scalar for all pixels.
            %          - [Low High] signal window; a pixel contributes only
            %            where Low<=Y<=High and Y is finite.
            % Output : - Updated sums (double). The weighted set (Nok, Sw,
            %            Swx, Swy, Swxx, Swxy, Swyy) also requires a finite
            %            positive weight; the unweighted set (Nr, Sx, Sxx,
            %            Sy, Sxy, Syy) does not, which is what makes the
            %            residual rms match the region-mode two-pass loop.
            % Example: S = ultrasat.lab.PTCAnalysis.accumulateFit([], M, 15, W, [0 1e4]);
            Yi = double(Y);
            Xi = double(X);
            Wi = double(W);
            if isscalar(Wi)
                Wi = repmat(Wi, size(Yi));
            end
            if isempty(S)
                Z = zeros(size(Yi));
                S = struct('Nok',Z, 'Sw',Z, 'Swx',Z, 'Swy',Z, 'Swxx',Z, 'Swxy',Z, 'Swyy',Z, ...
                           'Nr',Z, 'Sx',Z, 'Sxx',Z, 'Sy',Z, 'Sxy',Z, 'Syy',Z);
            end
            OkR = isfinite(Yi) & Yi>=FitRange(1) & Yi<=FitRange(2);
            OkF = OkR & isfinite(Wi) & Wi>0;
            Yr  = Yi;  Yr(~OkR) = 0;
            Yf  = Yi;  Yf(~OkF) = 0;
            Wf  = Wi;  Wf(~OkF) = 0;
            S.Nok  = S.Nok  + OkF;
            S.Sw   = S.Sw   + Wf;
            S.Swx  = S.Swx  + Wf.*Xi;
            S.Swy  = S.Swy  + Wf.*Yf;
            S.Swxx = S.Swxx + Wf.*Xi.^2;
            S.Swxy = S.Swxy + Wf.*Yf.*Xi;
            S.Swyy = S.Swyy + Wf.*Yf.^2;
            S.Nr   = S.Nr   + OkR;
            S.Sx   = S.Sx   + OkR.*Xi;
            S.Sxx  = S.Sxx  + OkR.*Xi.^2;
            S.Sy   = S.Sy   + Yr;
            S.Sxy  = S.Sxy  + Yr.*Xi;
            S.Syy  = S.Syy  + Yr.^2;
        end

        function Fit = solveFit(S)
            % Solve the weighted per-pixel linear fit from its running sums.
            %   chi2 and the residual sum of squares are expanded from the
            %   sums, sum w (y-a-b x)^2 = Swyy - 2a Swy - 2b Swxy + a^2 Sw
            %   + 2ab Swx + b^2 Swxx, which is exact here (the residuals are
            %   never small compared with the double-precision resolution of
            %   y^2) and needs no second pass over the frames.
            % Output : - Slope, Intercept, VarSlope, VarIntercept,
            %            CovSlopeIntercept, Chi2Dof, ResidRMS, Res2, Nused;
            %            NaN where fewer than 3 points were used.
            % Example: Fit = ultrasat.lab.PTCAnalysis.solveFit(S)
            D   = S.Sw.*S.Swxx - S.Swx.^2;
            % A fit whose abscissa is the same at every point (a pixel whose mean signal is
            % identical at every step: dead pixels, short dark ladders) has D = 0 up to rounding,
            % and rounding alone would decide whether it is dropped or kept with a meaningless
            % slope. Such a fit is not made (python port ruling, user 2026-12-22).
            Bad = S.Nok<3 | ~isfinite(D) | D<=0 | D <= 1e-9.*S.Sw.*S.Swxx;
            D(Bad) = NaN;
            Fit = struct();
            Fit.Slope             = (S.Sw.*S.Swxy - S.Swx.*S.Swy)./D;
            Fit.Intercept         = (S.Swy.*S.Swxx - S.Swx.*S.Swxy)./D;
            Fit.VarSlope          = S.Sw./D;
            Fit.VarIntercept      = S.Swxx./D;
            Fit.CovSlopeIntercept = -S.Swx./D;
            Fit.Nused             = S.Nok;
            A = Fit.Intercept;  B = Fit.Slope;
            Chi2 = S.Swyy - 2.*A.*S.Swy - 2.*B.*S.Swxy + A.^2.*S.Sw + 2.*A.*B.*S.Swx + B.^2.*S.Swxx;
            Res2 = S.Syy  - 2.*A.*S.Sy  - 2.*B.*S.Sxy  + A.^2.*S.Nr + 2.*A.*B.*S.Sx  + B.^2.*S.Sxx;
            Fit.Res2     = max(Res2, 0);
            Fit.Chi2Dof  = max(Chi2, 0)./max(S.Nok-2, 1);
            Fit.ResidRMS = sqrt(Fit.Res2./S.Nok);
            Fit.Chi2Dof(Bad)  = NaN;
            Fit.ResidRMS(Bad) = NaN;
        end

        S = varSpread(V, Dof)             % intrinsic spread of a per-pixel variance (chi2 deconvolution)
        S = paramSpread(P, VarFit, Args)  % intrinsic spread of a fitted parameter (fit noise removed)
        S = localSpread(M, Args)          % pixel-to-pixel spread of a map (block detrended, fit noise removed)
        S = budgetCurve(Q, In)            % sigma_eff / SNR curves from plain scalars
        Result = unitTest()   % implemented in @PTCAnalysis/unitTest.m
    end

    methods % step-level data access
        % Public because the whole-die chain scripts need one ladder step at a
        % time without building a cached ladder: desy_die_darkwindow holds the
        % mean maps of the dark ladder in memory and solves the whole grid of
        % candidate fit windows from them, so the scan costs one pass over the
        % frames instead of one pass per window.
        function [M, V, Nf] = stepMaps(Obj, Type, Step)
            % Bias-subtracted mean and per-pixel temporal variance of one step:
            % from the cached frames in region mode, streamed in full mode.
            Cube = Obj.loadFrames(Type, Step) - Obj.zeroFor(Type);
            Nf   = size(Cube, 3);
            M    = Obj.combine(Cube);
            V    = var(Cube, 0, 3);
        end
        function Cube = zeroCube(Obj)
            % The zero-exposure frames as one cube [Ny Nx Nframes], double.
            %   The same frames zeroNoiseStats measures, selected the same way:
            %   with a run PAIR only the frames of the first run are returned,
            %   because the two runs' bias levels differ by a constant that must
            %   not enter a noise measured within one run. Public so that a
            %   script can measure the readings themselves - a robust estimator
            %   over the frames, say - which the mean and variance maps cannot
            %   give. Read-only: the object is not changed.
            Cube = double(Obj.loadFrames('ZE', []));
            if ~isempty(Obj.ZeroRoles)
                Cube = Cube(:, :, Obj.zeroRoleIndex(Obj.ZeroRoles{1}));
            end
        end
        function L = stepInventory(Obj, Type)
            % Step numbers, X values and repeat counts of one ladder from the
            % frame inventory alone, with no pixels read. This is what lets the
            % streamed per-pixel methods run without combineSteps, which would
            % otherwise read both ladders of the whole die just to get the
            % step list.
            Flag  = strcmp(Obj.Frames.FrameType, Type);
            Steps = unique(Obj.Frames.Step(Flag)).';
            Ns    = numel(Steps);
            L = struct('Type',Type, 'Step',Steps, 'X',nan(1,Ns), 'Nframes',zeros(1,Ns));
            for Is=1:1:Ns
                Rows = Flag & Obj.Frames.Step==Steps(Is);
                Row  = find(Rows, 1);
                if strcmp(Type, 'D')
                    L.X(Is) = Obj.Frames.ExpTime(Row);
                else
                    L.X(Is) = Obj.Frames.Intensity(Row).*Obj.IntensityScale;
                end
                L.Nframes(Is) = nnz(Rows);
            end
        end
    end

    methods (Access = protected) % data access shared by the two modes
        function Cube = loadFrames(Obj, Type, Step)
            % Frames of one type (and step) as a single cube [Ny Nx Nframes];
            % from memory in region mode, from disk in full mode.
            if strcmp(Obj.Mode, 'region')
                Flag = strcmp(Obj.Frames.FrameType, Type);
                if ~isempty(Step)
                    Flag = Flag & Obj.Frames.Step==Step;
                end
                Ind  = find(Flag);
                if isempty(Ind)
                    Cube = [];
                    return;
                end
                Cube = zeros([size(Obj.AI(Ind(1)).Image), numel(Ind)], 'single');
                for Ii=1:1:numel(Ind)
                    Cube(:,:,Ii) = single(Obj.AI(Ind(Ii)).Image);
                end
            else
                A = ultrasat.lab.readPTC(Obj.DeviceDir, 'Test',Obj.Test, 'FrameType',Type, 'Step',Step, ...
                                         'Gain',Obj.Gain, 'Orient',Obj.Orient, ...
                                         'ExpTimeOffset',Obj.ExpTimeOffset, 'DropFrames',Obj.DropFrames, 'Verbosity',Obj.Verbosity);
                if isempty(A)
                    Cube = [];
                    return;
                end
                Cube = zeros([size(A(1).Image), numel(A)], 'single');
                for Ii=1:1:numel(A)
                    Cube(:,:,Ii) = single(A(Ii).Image);
                end
            end
        end

        function M = combine(Obj, Cube)
            % Combine the frames of a cube along the 3rd dimension.
            if Obj.medianFor(size(Cube, 3))
                M = median(Cube, 3);
                return
            end
            switch lower(Obj.Combiner)
                case 'mean'
                    M = mean(Cube, 3);
                case 'median'
                    M = median(Cube, 3);
                otherwise
                    error('ultrasat:lab:PTCAnalysis:combiner', 'Unknown Combiner %s', Obj.Combiner);
            end
        end

        function Tf = medianFor(Obj, Nf)
            % Is a cube of Nf frames combined by its median?
            Tf = strcmpi(Obj.Combiner, 'median') || ...
                 (~isempty(Obj.MedianMaxFrames) && Nf <= Obj.MedianMaxFrames);
        end

        function Ne = effFrames(Obj, Nf)
            % How many frames the combined value is WORTH, which is what every
            % variance of the form V_frame/N must be divided by.
            %   A mean of Nf frames is worth Nf. A median is worth fewer, because
            %   it carries more variance: Var(median of Nf normal draws) in units
            %   of the single-frame variance is the table below, computed from the
            %   order statistics (quadrature for odd Nf, 2e6-sample Monte Carlo for
            %   even), and the effective count is its reciprocal -- 2.23 of three
            %   frames, 3.48 of five. Above the table the asymptotic 2*Nf/pi is used.
            Ne = Nf;
            if ~Obj.medianFor(Nf) || Nf < 2
                return
            end
            VarMed = [1.0000 0.5000 0.4487 0.2977 0.2868 0.2145 0.2104 0.1682 0.1661 0.1385];
            if Nf <= numel(VarMed)
                Ne = 1./VarMed(Nf);
            else
                Ne = 2.*Nf./pi;
            end
        end



        function L = ladder(Obj, Type)
            % Reduce all steps of one frame type (see combineSteps).
            Flag  = strcmp(Obj.Frames.FrameType, Type);
            Steps = unique(Obj.Frames.Step(Flag)).';
            Ns    = numel(Steps);
            L = struct('Type',Type, 'Step',Steps, 'X',nan(1,Ns), 'Nframes',zeros(1,Ns), ...
                       'RegionMean',nan(1,Ns), 'RegionVarTemporal',nan(1,Ns), ...
                       'RegionVarDiff',nan(1,Ns), 'RegionVarSpatial',nan(1,Ns));
            IsRegion = strcmp(Obj.Mode, 'region');
            Sums = [];
            UseParity = ~isempty(Obj.ParityMap);
            if UseParity
                for Pn = {'Even','Odd'}
                    L.Parity.(Pn{1}) = struct('RegionMean',nan(1,Ns), 'RegionVarTemporal',nan(1,Ns), ...
                                              'RegionVarDiff',nan(1,Ns), 'RegionVarSpatial',nan(1,Ns));
                end
            end
            for Is=1:1:Ns
                Row = find(Flag & Obj.Frames.Step==Steps(Is), 1);
                if strcmp(Type, 'D')
                    L.X(Is) = Obj.Frames.ExpTime(Row);
                else
                    L.X(Is) = Obj.Frames.Intensity(Row).*Obj.IntensityScale;
                end
                if Obj.Verbosity>0
                    fprintf('PTCAnalysis: %s step %d/%d\n', Type, Is, Ns);
                end
                Cube = Obj.loadFrames(Type, Steps(Is)) - Obj.zeroFor(Type);
                Nf   = size(Cube, 3);
                L.Nframes(Is) = Nf;
                M  = Obj.combine(Cube);
                V  = var(Cube, 0, 3);
                [L.RegionMean(Is), L.RegionVarTemporal(Is), L.RegionVarDiff(Is), L.RegionVarSpatial(Is)] = ...
                    ultrasat.lab.PTCAnalysis.regionStats(Cube, M, V, true(size(M)));
                if UseParity
                    for Pn = {'Even','Odd'}
                        Q = L.Parity.(Pn{1});
                        [Q.RegionMean(Is), Q.RegionVarTemporal(Is), Q.RegionVarDiff(Is), Q.RegionVarSpatial(Is)] = ...
                            ultrasat.lab.PTCAnalysis.regionStats(Cube, M, V, Obj.parityMask(Pn{1}));
                        L.Parity.(Pn{1}) = Q;
                    end
                end
                if IsRegion
                    if Is==1
                        L.Mean        = zeros([size(M), Ns], 'single');
                        L.VarTemporal = zeros([size(M), Ns], 'single');
                    end
                    L.Mean(:,:,Is)        = M;
                    L.VarTemporal(:,:,Is) = V;
                else
                    [Range, Sel] = Obj.fitSelection(Type, Steps(Is));   % errors for 'auto' (needs the region ladder)
                    if Sel
                        Sums = ultrasat.lab.PTCAnalysis.accumulate(Sums, M, L.X(Is), Range);
                    elseif isempty(Sums)
                        Sums = ultrasat.lab.PTCAnalysis.accumulate([], M, L.X(Is), [1 -1]);   % zero contribution, sizes set
                    end
                end
            end
            if ~IsRegion && Ns>0
                L.Fit = ultrasat.lab.PTCAnalysis.solve(Sums);
            end
        end

        function [Range, Sel, Steps] = fitSelection(Obj, Type, StepNumbers, L)
            % signal window of a frame type and the logical selection of the
            % given step numbers: all true when FitSteps.(Type) is empty
            % (selection by FitRange), otherwise the listed steps with an
            % open window; 'auto' resolves the list from the median ladder L.
            if size(Obj.FitRange, 1)==2
                Range = Obj.FitRange(1 + strcmp(Type, 'B'), :);
            else
                Range = Obj.FitRange;
            end
            Steps = [];
            if isfield(Obj.FitSteps, Type) && ~isempty(Obj.FitSteps.(Type))
                Steps = Obj.FitSteps.(Type);
                if ischar(Steps) || isstring(Steps)
                    if ~strcmpi(Steps, 'auto')
                        error('ultrasat:lab:PTCAnalysis:fitsteps', 'FitSteps.%s must be numeric, [] or ''auto''', Type);
                    end
                    if nargin<4 || ~isfield(L, 'Mean')
                        error('ultrasat:lab:PTCAnalysis:auto', 'FitSteps ''auto'' needs the per-pixel ladder (region mode)');
                    end
                    Steps = Obj.autoSteps(L, Range);
                end
                Sel   = ismember(StepNumbers, Steps);
                Range = [-Inf Inf];
            else
                Sel = true(size(StepNumbers));
            end
        end

        function Steps = autoSteps(Obj, L, Range)
            % 'auto' step selection from the median ladder: steps whose
            % median signal lies inside Range and below SatLevel. If the
            % window is empty (ladder entirely outside it), the unsaturated
            % steps whose median is at least AutoMinFrac of the highest
            % median are taken instead. In both cases fewer than
            % AutoMinSteps steps are topped up with the unsaturated steps
            % nearest to the window, so that a ladder step just outside
            % the window never pulls in the whole saturating curve.
            Med = median(reshape(L.Mean, [], numel(L.X)), 1, 'omitnan');
            Ok  = isfinite(Med) & Med<Obj.SatLevel;
            Sel = Ok & Med>=Range(1) & Med<=Range(2);
            if ~any(Sel)
                Sel = Ok & Med>=Obj.AutoMinFrac.*max(Med(Ok));
            end
            if nnz(Sel)<Obj.AutoMinSteps
                Dist = max([Range(1)-Med; Med-Range(2); zeros(size(Med))], [], 1);
                Dist(~Ok | Sel) = Inf;
                [~, Order] = sort(Dist, 'ascend');
                Order = Order(isfinite(Dist(Order)));
                Sel(Order(1:min(Obj.AutoMinSteps-nnz(Sel), numel(Order)))) = true;
            end
            Steps = L.Step(Sel);
        end

        function Fit = fitSummary(Obj, Fit, Mask)
            % Median / std over pixels (optionally only those in Mask) and
            % the modal number of used points.
            if nargin<3
                Mask = true(size(Fit.Slope));
            end
            for Q = {'Slope','Intercept','ResidRMS'}
                V = Fit.(Q{1})(Mask);
                Fit.(['Median', Q{1}]) = median(V, 'omitnan');
                Fit.(['Std', Q{1}])    = std(V, 'omitnan');
            end
            Fit.NusedMode = mode(Fit.Nused(Mask));
            Fit.Npix      = nnz(Mask);
            Fit.Combiner  = Obj.Combiner;
        end

        function Mask = parityMask(Obj, Name)
            % logical mask of the 'Even' or 'Odd' raw-column pixels
            Mask = xor(Obj.ParityMap, strcmp(Name, 'Even'));
        end

        function P = gainOfLadder(Obj, B)
            % PTC gain fits of one ladder structure (see fitGain)
            P = struct('Mean',B.RegionMean, 'VarTemporal',B.RegionVarTemporal, ...
                       'VarDiff',B.RegionVarDiff, 'VarSpatial',B.RegionVarSpatial, 'GainRange',Obj.GainRange, ...
                       'SatLevel',Obj.SatLevel, 'Saturated',B.RegionMean>Obj.SatLevel);
            Est = {'temporal','VarTemporal'; 'diff','VarDiff'; 'spatial','VarSpatial'};
            for Ie=1:1:size(Est,1)
                V    = P.(Est{Ie,2});
                Flag = P.Mean>=Obj.GainRange(1) & P.Mean<=Obj.GainRange(2) & ~P.Saturated & isfinite(V) & V>0;
                F    = struct('Gain',NaN, 'Offset',NaN, 'Npts',sum(Flag));
                if F.Npts>=2
                    C = polyfit(P.Mean(Flag), V(Flag), 1);
                    F.Gain   = C(1);
                    F.Offset = C(2);
                end
                P.Fit.(Est{Ie,1}) = F;
            end
        end

        function L = ladderOf(Obj, Type)
            if strcmp(Type, 'D')
                L = Obj.Dark;
            else
                L = Obj.Bright;
            end
        end

        function F = fitOf(Obj, Type)
            if strcmp(Type, 'D')
                F = Obj.DarkFit;
            else
                F = Obj.BrightFit;
            end
            if isempty(fieldnames(F))
                error('ultrasat:lab:PTCAnalysis:order', 'Run fitResponse(''%s'') first', Type);
            end
        end
    end

    methods (Static, Access = protected) % statistics and labels
        function [Mean, VarT, VarD, VarS] = regionStats(Cube, M, V, Mask)
            % per-step scalars over the masked pixels: mean signal, mean
            % temporal variance, frame-difference variance, mean spatial
            % variance of the single frames
            Nf   = size(Cube, 3);
            Mean = mean(M(Mask), 'omitnan');
            VarT = mean(V(Mask), 'omitnan');
            C2   = reshape(Cube, [], Nf);
            VarS = mean(var(C2(Mask(:),:), 0, 1, 'omitnan'));
            VarD = NaN;
            if Nf>=2
                Dif  = C2(Mask(:),1) - C2(Mask(:),2);
                VarD = var(Dif, 'omitnan')./2;
            end
        end
        function H = axesOf(Ax)
            if isempty(Ax)
                figure;
                H = axes;
            else
                H = Ax;
            end
        end
        function S = typeName(Type)
            if strcmp(Type, 'D'), S = 'DARK'; else, S = 'BRIGHT'; end
        end
        function S = slopeUnit(Type)
            if strcmp(Type, 'D'), S = 'ADU/s'; else, S = 'ADU/int'; end
        end
        function S = xLabel(Type)
            if strcmp(Type, 'D'), S = 'exposure time [s]'; else, S = 'light intensity [int] (Bright_Intensity x IntensityScale)'; end
        end
    end
end
