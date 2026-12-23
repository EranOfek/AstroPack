function [Result, MeanPSF, VarPSF, Nsrc, ExtendedPSF, DetectionPSF] = buildPSF(Image, Args)
    % Build a master PSF from an image (or a cube of stamps).
    %   Given a 2D image or a 3D cube of stellar stamps, construct a master
    %   PSF by stacking sub-pixel-shifted, normalized cutouts of stars.
    %   When a 2D image is supplied, the function will:
    %     1. Optionally detect sources via imUtil.sources.findSources (if X,
    %        Y, SN are not provided by the caller).
    %     2. Filter sources by their PSF S/N (RangeSN, SNdiff).
    %     3. Cut a stamp around each surviving star.
    %     4. Reject stars with nearby ighbors within NeighRadius.
    %     5. Optionally subtract an annulus background; reject stars whose
    %        annulus background / std lie outside (BackQuantile, StdQuantile).
    %     6. Compute 1st and 2nd moments and reject outliers in shape via
    %        SigmaQuantile on the moment-derived semi-major axis.
    %     7. Shift each stamp to the source 1st-moment center (lanczos3 or
    %        FFT), drop stamps whose sum is <= 0, normalize to unit sum,
    %        and stack via the chosen
    %        combination method (median / mean / sigma-clip).
    %     8. Suppress wings of the master PSF using imUtil.psf.suppressWings.
    %   When a 3D cube is supplied, steps 1-3 are skipped; the cube is taken
    %   to already be stamp-centered cutouts, and steps 4-8 proceed.
    % Input  : - A 2D image, or a 3D cube of stellar stamps with the star
    %            index in the 3rd dimension.
    %          * ...,key,val,...
    %            'X' - Vector of star X positions in the image (matrix input)
    %                  or per-stamp source positions (cube input). If empty
    %                  in the matrix case, sources are found by findSources.
    %                  Default is [].
    %            'Y' - Vector of star Y positions. See 'X'. Default is [].
    %            'SN' - [Nsrc x 2] matrix of S/N values: column 1 is the
    %                   delta-function S/N, column 2 is the PSF-filter S/N.
    %                   If empty in the matrix case, computed by findSources.
    %                   If empty in the cube case, estimated per stamp (both
    %                   columns) as the flux within RadiusPSF divided by the
    %                   annulus noise times sqrt(number of pixels).
    %                   Default is [].
    %            'Back' - Image background, forwarded to findSources.
    %                   Default is [].
    %            'Var'  - Image variance, forwarded to findSources.
    %                   Default is [].
    %            'SubAnnulusBack' - If true, subtract per-stamp annulus
    %                   background (annulus_median). Default is true.
    %            'RadiusPSF' - Half-size of the stamps used for the PSF
    %                   (the stamp size is 2*RadiusPSF+1). Default is 12.
    %            'Annulus' - [Rin, Rout] of the background annulus, in
    %                   pixels. Default is [10 12].
    %            'image2cutoutsArgs' - Extra key-val args forwarded to
    %                   imUtil.cut.image2cutouts. Default is {}.
    %            'ThresholdPSF' - Detection S/N threshold used when sources
    %                   are not supplied by the caller. Default is 20.
    %            'RangeSN' - [SNmin, SNmax] PSF-filter S/N window for
    %                   sources used to build the PSF. Default is [50 1000].
    %            'InitPsf' - Function handle generating the initial-guess
    %                   PSF kernels for findSources matched filtering.
    %                   Default is @imUtil.kernel2.gauss.
    %            'InitPsfArgs' - Cell of args to InitPsf. Default is {[0.1;2]}.
    %            'Conn' - Connectivity for findSources. Default is 8.
    %            'CleanSources' - Logical, forwarded to findSources.
    %                   Default is true.
    %            'cleanSourcesArgs' - Cell of key-val args forwarded to
    %                   the source-cleaning step. Default is
    %                   {'MinEdgeDist',13}.
    %            'backgroundCubeArgs' - Reserved; currently unused.
    %                   Default is {}.
    %            'NeighRadius' - Minimum allowed distance to the nearest
    %                   neighbor; sources with a neighbor inside this radius
    %                   are rejected. If empty, neighbor cleaning is skipped.
    %                   It is also skipped for a cube input without X/Y.
    %                   Default is 10.
    %            'SNdiff' - Minimum required S/N margin SN(:,2)-SN(:,1).
    %                   Default is 0.
    %            'DeltaSigma' - If non-empty, the cutout half-size is
    %                   enlarged to include the annulus (so background can
    %                   be measured per-stamp). If empty, only RadiusPSF is
    %                   used. Default is 0.5.
    %            'SigmaQuantile' - [Qlow, Qhigh] quantiles on the moment-
    %                   derived semi-major axis A; sources outside this
    %                   range are rejected. If empty, no shape cut is made.
    %                   Default is [0.05 0.8].
    %            'BackQuantile' - [Qlow, Qhigh] quantiles on the per-stamp
    %                   annulus background; sources outside this range are
    %                   rejected. If empty, no back cut. Default is
    %                   [0.01 0.9].
    %            'StdQuantile' - As BackQuantile, applied to the annulus
    %                   StD. Default is [0.01 0.9].
    %            'ShiftMethod' - Sub-pixel shift method used to recenter
    %                   each stamp to its 1st-moment position:
    %                   'lanczos3' (imUtil.trans.mex.shift_lanczos3) or
    %                   'fft' (imUtil.trans.shift_fft).
    %                   Default is 'lanczos3'.
    %            'SumMethod' - Stamp combination method to obtain the
    %                   master PSF. One of:
    %                   'median'      - per-pixel median (default),
    %                   'mean'        - per-pixel mean,
    %                   'sigclip'     - imUtil.image.mean_sigclip,
    %                   'sigclip_mex' - tools.math.stat.mex.sigmaClipCubeN.
    %                   Default is 'median'.
    %            'VarOfMean' - If true, divide the returned VarPSF by Nsrc
    %                   to get variance-of-the-mean. Default is true.
    %            'SigmaClip' - [low, high] sigma-clipping bounds used by
    %                   'sigclip_mex'. Default is [3 3].
    %            'SigmaClipNiter' - Iteration count for 'sigclip_mex'.
    %                   Default is 2.
    %            'Weighted' - If true and 'sigclip_mex' is used, weight
    %                   stamps by 1/max(SN, WeightsMaxSN). Default is true.
    %            'WeightsMaxSN' - SN ceiling used in the weight computation
    %                   above (prevents very bright stars from dominating).
    %                   Default is 100.
    %            'mean_sigclipArgs' - Extra args to imUtil.image.mean_sigclip
    %                   when SumMethod = 'sigclip'. Default is {}.
    %            'SuppressFun' - Window function used by suppressWings to
    %                   taper the master PSF. Default is @imUtil.kernel2.cosbell.
    %            'SuppressThreshold' - Threshold passed to suppressWings.
    %                   Default is 1e-4.
    %            'SuppressFunPars' - Parameters for SuppressFun (e.g. the
    %                   number of pixels from the edge). Default is 3.
    %            'WingsMethod' - 'analytic'|'cosbell'|'empirical'.
    %                   'empirical' calibrates the wing directly from
    %                   bright/near-saturated stars in the same image (see
    %                   imUtil.psf.buildEmpiricalWing), falling back to
    %                   'cosbell' when too few such stars are available.
    %                   Default is 'analytic'.
    %            'MinEdgeDist' - [pix] Reject PSF stars closer than this to
    %                   the image border, on every path (including a
    %                   caller-supplied X/Y list). Default is 13.
    %            'RefXY' - Two column matrix of [X,Y] pixel positions of real
    %                   stars (e.g., of the Gaia catalog). If given, only
    %                   sources with a reference position within
    %                   'RefMatchRadius' are used as PSF stars. This removes
    %                   the false sources in the halo of a very bright star
    %                   (issue #1514). If fewer than 'MinNumRefPsf' sources
    %                   are matched, the selection is not applied. Used only
    %                   for a 2D image input. Default is [] (not used).
    %            'RefMatchRadius' - [pix] Match radius for 'RefXY'.
    %                   Default is 2.
    %            'MinNumRefPsf' - Minimum number of matched sources required
    %                   in order to use the 'RefXY' selection. Default is 20.
    %            'MinNumGoodPsf' - Minimum number of PSF stars surviving all
    %                   selections; below it an empty PSF is returned.
    %                   Default is 5.
    %            'SaturatedMask' - Logical/numeric image, true where a
    %                   pixel is saturated. Used only by WingsMethod=
    %                   'empirical', to mask bright stars' saturated cores
    %                   before they contribute to the wing calibration.
    %                   Default is [].
    %            'WingRangeSN' - [SNmin, SNmax] PSF-filter S/N window
    %                   selecting the bright-star sample used by
    %                   WingsMethod='empirical'. Empty -> [RangeSN(2), Inf],
    %                   i.e. exactly the bright population RangeSN already
    %                   excludes from the core stack. Default is [].
    %            'MinWingStars' - Minimum number of bright stars required
    %                   to trust the empirical wing calibration; below
    %                   this, WingsMethod='empirical' falls back to
    %                   'cosbell' for that image. Default is 8.
    %            'FitAnalytical' - Fit PSF with analytic function and
    %                   use it. Default is false.
    %            'BuildDetectionPSF' - Also return a second wing
    %                   splice built from the same pre-wingsFix core,
    %                   using WingsMethod='analytic' and
    %                   'DetectionWingsPowerLaw' regardless of the main
    %                   WingsMethod. Intended for cross-correlation
    %                   source detection (see
    %                   imProc.sources.multiIterExtractor), where
    %                   Alpha=2 is the only value validated safe
    %                   against the #1103 bogus-detection-ring
    %                   artifact; other WingsMethod choices (and
    %                   steeper Alpha) reintroduce it. Returned as the
    %                   6th output, DetectionPSF. Default is false.
    %            'DetectionWingsPowerLaw' - Power-law index used for
    %                   the detection-PSF wing splice when
    %                   BuildDetectionPSF=true. Default is 2.
    % Output : - Result, a struct with the following fields:
    %            .StartNsrc - Number of sources entering the pipeline
    %                         (after the initial SN cut and stamping).
    %            .Nsrc      - Number of sources that survived all filters
    %                         and contributed to the master PSF.
    %            .NnonPosNorm - Number of stamps dropped because their
    %                         sum was <= 0 or non-finite (issue #1355).
    %            .SN        - [Nsrc x 2] surviving S/N values.
    %            .X, .Y     - Image-frame positions of the surviving
    %                         sources (empty if X/Y were not provided in
    %                         the cube branch).
    %            .M1        - Struct of 1st-moment fields (.X, .Y) for the
    %                         surviving sources.
    %            .M2        - Struct of 2nd-moment fields (.X2, .Y2, .XY).
    %          - MeanPSF, a 2D array containing the master PSF, normalized
    %            to unit sum and tapered at the wings. Returns [] if no
    %            sources survive.
    %          - VarPSF, a 2D array of per-pixel variances of the stack.
    %            If 'VarOfMean' is true this is divided by Nsrc to give the
    %            variance of the mean. Returns [] if no sources survive.
    %          - Nsrc, the final number of sources contributing to the
    %            master PSF (== Result.Nsrc).
    %          - Extended PSF with power law wings instead of supressed
    %            wings.
    % Author : Eran Ofek (2026 May)
    % Example: imUtil.psf.buildPSF(AI.Image);
    %          [Result, P] = imUtil.psf.buildPSF(AI.Image, 'SumMethod','sigclip_mex');
    %          [Result, P] = imUtil.psf.buildPSF(StampCube, 'X',Xs, 'Y',Ys, 'SN',SN);

    arguments
        Image
        
        Args.X                      = []; % always coordinates in image
        Args.Y                      = [];
        Args.SN                     = [];
        Args.Back                   = [];
        Args.Var                    = [];
        Args.SubAnnulusBack         = true;
        Args.StampBack char {mustBeMember(Args.StampBack, {'annulus','global'})} = 'annulus'; % per-stamp background estimator when SubAnnulusBack: 'annulus' (legacy, mex annulus_median over Args.Annulus) or 'global' (interpolated background-map crop, requires Args.Back; wing-blind but block-coarse). Source-quality filters use the annulus stats in BOTH modes.
       
        Args.RadiusPSF                 = 12;
        Args.CropToRadiusPSF logical   = true; % crop the FINISHED PSF back to the 2*RadiusPSF+1 stamp when a background annulus wider than RadiusPSF (PsfAnnulus) grew the cutouts. The annulus serves PSF CONSTRUCTION only; without the crop the output PSF inherits the enlarged size (41x41 for Annulus [16 20]), which as the matched-filter template widens the NaN dead band along coadd edges from RadiusPSF+1 to Annulus(2)+1 px and as the subtraction stamp breaks the BrightWingBack taper-complement geometry. Renormalized to unit sum after the crop (flux beyond RadiusPSF is ~0.2% for alpha=5 wings). No-op when the stamp is already 2*RadiusPSF+1 - i.e. on every default-path call.
        Args.Annulus                   = [16 20];  % uniPSF default: PSF-stamp background ring outside the wings (a [10 12] ring sits ON the alpha~3.7 wings and eats them); the cutouts grow to cover it and CropToRadiusPSF restores the stamp size

        Args.image2cutoutsArgs         = {};
        
        %Args.Threshold                 = 5;
        Args.ThresholdPSF              = 20;
        Args.RangeSN                   = [50 1000];
        Args.InitPsf                   = @imUtil.kernel2.gauss;
        Args.InitPsfArgs               = {[0.1;2]};
        Args.Conn                      = 8;
        Args.CleanSources              = true;
        Args.cleanSourcesArgs          = {'MinEdgeDist',13};
        Args.backgroundCubeArgs        = {};
        
        Args.NeighRadius               = 10;  % if [] not clean for neighboors

        Args.SNdiff                    = 0;  % if empty skip
        Args.DeltaSigma                = 0.5;   % if empty skip
        Args.SigmaQuantile             = [0.05 0.8];

        Args.BackQuantile              = [0.01 0.9]; % if empty skip
        Args.StdQuantile               = [0.01 0.9]; % if empty skip

        Args.ShiftMethod               = 'lanczos3'; % 'lanczos3' | 'fft'
        Args.SumMethod                 = 'median'; %'sigclip_mex'; %'median';
        Args.VarOfMean                 = true;
        Args.SigmaClip                 = [3 3];
        Args.SigmaClipNiter            = 2;
        Args.Weighted                  = true;
        Args.WeightsMaxSN              = 100;
        Args.mean_sigclipArgs          = {};

        Args.WingsMethod               = 'analytic';
        Args.WingsPowerLaw             = 3.7;   % uniPSF default (validated on LAST); pass 2 for the legacy analytic slope
        Args.SuppressFun               = @imUtil.kernel2.cosbell;
        Args.SuppressThreshold         = 1e-2;
        Args.SuppressFunPars           = 3; % or # from edge

        Args.MinEdgeDist               = 13;  % [pix] reject PSF stars closer than this to the image border, on EVERY path (issue #1276). The PSF CORE of such a star is truncated by the image edge and the cutout is NaN-padded there; the lanczos3 recentering shift then smears the NaN ~3 pix further inward. Unlike cleanSourcesArgs' MinEdgeDist (applied only when buildPSF finds the sources itself) this screen also applies to a caller-supplied X/Y list, which is what the pipeline uses. The background annulus may extend beyond the border - annulus_median tolerates a partial (sector) annulus - so the distance is set by RadiusPSF + shift margin, not by the annulus radius. [] or 0 disables.
        Args.RefXY                     = [];  % [X,Y] of real stars; if given, only sources matched to them are PSF stars (issue #1514)
        Args.RefMatchRadius            = 2;   % [pix]
        Args.MinNumRefPsf              = 20;  % with fewer matched sources the RefXY selection is not applied
        Args.MinNumGoodPsf             = 5;   % minimum number of PSF stars surviving all selections; below it no master PSF is built (empty PSF returned, as when no stars are found) instead of stacking a meaningless 1-2 star PSF (issue #1276)

        Args.SaturatedMask             = []; % logical/numeric, true where a pixel is saturated; used only by WingsMethod='empirical'
        Args.WingProfile               = []; % precomputed visit-level wing SHAPE (struct with .Radius/.Value/.Success from imProc.psf.visitWingProfile). When given with Success=true and WingsMethod='empirical', the per-epoch internal wing calibration is SKIPPED and this shape is re-anchored onto the current core at the splice radius - shared wing shape, per-epoch core. Empty/Success=false -> legacy per-image calibration.
        Args.SkipEllipticityFallback logical = true; % skip the wingsFix ellipticity fallback for the MAIN splice regardless of WingProfile (the fallback deletes the wings on elongated cores, toggling ~3% of flux between epochs - the dominant bright-star repeatability noise). Default true = uniPSF; pass false for the legacy behavior (fallback active unless a visit-level WingProfile is in use).
        Args.EllipticalWings logical   = true; % build the MAIN (photometry/subtraction) wing on the ELLIPTICAL radius matched to the measured core shape (PA, axis ratio from imUtil.psf.psfElongation on the pre-splice core) - models the quadrupole of the core asymmetry instead of leaving it as +/- subtraction-residual lobes. A requested detection slice stays circular (an azimuthally symmetric template is orthogonal to the residual pattern). Default true = uniPSF; pass false for legacy circular wings.
        Args.WingRangeSN               = []; % [SNmin, SNmax] for the bright-star wing-calibration sample; empty -> [RangeSN(2), Inf]
        Args.MinWingStars              = 8;  % minimum bright stars required to trust the empirical wing; else falls back to cosbell

        Args.BuildDetectionPSF         = false; % also return a 2nd wing splice (analytic, DetectionWingsPowerLaw) from the same core, for cross-correlation source detection
        Args.DetectionWingsPowerLaw    = 2;     % power-law index used for the detection-PSF wing splice; 2 is the only value validated as safe for multiIterExtractor's matched filter

        Args.ExtendedSize              = [1501 1501];
        Args.Alpha                     = 1;

        Args.FitAnalytical             = false;
    end

    

    Result = struct('StartNsrc',0, 'Nsrc',0, 'NnonPosNorm',0, 'SN',[], 'X',[], 'Y',[], 'M1',[], 'M2',[], 'SuppressRad',[]);

    if ismatrix(Image)
        if isempty(Args.X) || isempty(Args.Y) || isempty(Args.SN)
            [FindSrcSt] = imUtil.sources.findSources(Image, 'Threshold',Args.ThresholdPSF,...
                                                              'PsfFun',Args.InitPsf,...
                                                              'PsfFunPar',Args.InitPsfArgs,...
                                                              'ForcedList',[],...
                                                              'OnlyForced',false,...
                                                              'BackIm',Args.Back,...
                                                              'VarIm',Args.Var,...
                                                              'Conn',Args.Conn,...
                                                              'CleanSources',Args.CleanSources,...
                                                              'cleanSourcesArgs',Args.cleanSourcesArgs,...
                                                              'SortByY',true,...
                                                              'OutType','struct',...
                                                              'BackField','Back',...
                                                              'VarField','Var');
    
            % Cube of sources
            Args.X  = FindSrcSt.XPEAK;
            Args.Y  = FindSrcSt.YPEAK;
            Args.SN = FindSrcSt.SN;
        end
        if size(Args.SN,2)~=2
            error('SN must include two columns (for delta fun and for PSF)');
        end

        % get stamps around stars
        FlagSN  = Args.SN(:,2)>Args.RangeSN(1) & Args.SN(:,2)<Args.RangeSN(2) & Args.SN(:,2)>(Args.SN(:,1)+Args.SNdiff);

        % Reject stars whose PSF core would be truncated by the image border
        % (issue #1276). Without this, a star a few pix from the edge yields a
        % NaN-padded cutout; if it is the only surviving PSF star the master
        % PSF is half NaN, its radial profile is all-NaN, and the wing splice
        % dies with 'Require R2 > R1'.
        if ~isempty(Args.MinEdgeDist) && Args.MinEdgeDist>0
            SizeIm   = size(Image);
            FlagEdge = Args.X(:)>Args.MinEdgeDist & Args.X(:)<(SizeIm(2)-Args.MinEdgeDist+1) & ...
                       Args.Y(:)>Args.MinEdgeDist & Args.Y(:)<(SizeIm(1)-Args.MinEdgeDist+1);
            FlagSN   = FlagSN(:) & FlagEdge;
        end

        % Keep only the sources at the positions of real stars (issue #1514).
        % Done before the neighbor and quantile selections, so that false
        % sources do not affect them.
        if ~isempty(Args.RefXY)
            FlagSN  = FlagSN(:);
            FlagRef = false(size(FlagSN));
            if any(FlagSN)
                [~, DistRef]    = knnsearch(double(Args.RefXY), double([Args.X(FlagSN), Args.Y(FlagSN)]));
                FlagRef(FlagSN) = DistRef<=Args.RefMatchRadius;
            end
            if sum(FlagRef)>=Args.MinNumRefPsf
                FlagSN = FlagRef;
            end
        end

        X  = Args.X(FlagSN);
        Y  = Args.Y(FlagSN);
        SN = Args.SN(FlagSN,:);

        % sort by Y
        [Y, SI] = sort(Y);
        X       = X(SI);
        SN      = SN(SI,:);

        if isempty(X)
            Cube = zeros(0,0,0);
        else
            CutoutRadius = max(Args.RadiusPSF, max(Args.Annulus).*(~isempty(Args.DeltaSigma)));
            [Cube, RoundX, RoundY] = imUtil.cut.image2cutouts(Image, X, Y, CutoutRadius, Args.image2cutoutsArgs{:});
            Xstamp = zeros(size(X)) + (CutoutRadius + 1);
            Ystamp = zeros(size(Y)) + (CutoutRadius + 1);
        end
        [SizeY, SizeX, Nsrc] = size(Cube);

    else
        % Image is already cube of PSFs
        Cube = Image;
        [SizeY, SizeX, Nsrc] = size(Cube);
        
        X = Args.X;
        Y = Args.Y;
        Xstamp = zeros(Nsrc,1) + (SizeX+1).*0.5;
        Ystamp = zeros(Nsrc,1) + (SizeY+1).*0.5;
        if isempty(Args.SN)
            % estimate the S/N of each stamp: flux within RadiusPSF over the
            % annulus noise
            [CubeBS, ~, BackStd, ~] = imUtil.sources.mex.annulus_median(Cube, Args.Annulus, 0);
            [MatX, MatY] = meshgrid((1:SizeX) - (SizeX+1).*0.5, (1:SizeY) - (SizeY+1).*0.5);
            InPSF = (MatX.^2 + MatY.^2) <= Args.RadiusPSF.^2;
            Flux  = sum(CubeBS.*InPSF, [1 2], 'omitnan');
            SN    = Flux(:)./(BackStd(:).*sqrt(sum(InPSF(:))));
            SN(~isfinite(SN) | SN<=0) = eps;   % loosest centroid tolerance
            SN    = [SN, SN];
        else
            SN = Args.SN;
        end
       
        if size(SN,2)~=2
            error('SN must include two columns (for delta fun and for PSF)');
        end
    end
   
    Result.StartNsrc = Nsrc;
    

    % screen by neighboors
    % remove sources which have nearby neighboors 
    % (a cube given without X/Y has no positions to screen)
    if ~isempty(Args.NeighRadius) && Nsrc>0 && ~isempty(X)
        % sort by Y
        [~, NearestRadius] = imUtil.match.mex.matchSelfCatXY(X, Y, Args.NeighRadius, true, false, false, false);

        IndNeigh = find(isnan(NearestRadius));
        Xstamp    = Xstamp(IndNeigh);
        Ystamp    = Ystamp(IndNeigh);
        X         = X(IndNeigh);
        Y         = Y(IndNeigh);
        SN        = SN(IndNeigh,:);
        Cube      = Cube(:,:,IndNeigh);
        Nsrc      = numel(X);

    end


    if Args.SubAnnulusBack && Nsrc>0
        % subtract per-stamp background. Two estimators (see Args.StampBack):
        % 'annulus' (legacy) - per-stamp annulus median; local, but sits on
        % the star's own wing (self-subtraction biases the wing).
        % 'global' - the interpolated background-map crop; wing-blind (the
        % block median resists the star's own light) but cannot follow
        % local pedestal variations. In 'global' mode the annulus stats are
        % still computed for the Back/Std source-quality filters below, so
        % the star selection is identical between the two modes.
        if strcmpi(Args.StampBack, 'global')
            [~,Back,BackSt,BackNpix] = imUtil.sources.mex.annulus_median(Cube, Args.Annulus, 0);
            if isempty(Args.Back)
                error('buildPSF:StampBack', 'StampBack=''global'' requires the ''Back'' background image');
            end
            if numel(Args.Back) == 1
                Cube = Cube - Args.Back;
            else
                BackCube = imUtil.cut.image2cutouts(single(Args.Back), X, Y, CutoutRadius, Args.image2cutoutsArgs{:});
                Cube = Cube - BackCube;
            end
        else
            [Cube,Back,BackSt,BackNpix] = imUtil.sources.mex.annulus_median(Cube, Args.Annulus, 0);
        end

        if ~isempty(Args.BackQuantile)
            BackQ  = quantile(Back, Args.BackQuantile);
            FlagB  = Back>BackQ(1) & Back<BackQ(2);
        else
            FlagB  = true(Nsrc,1);
        end
        if ~isempty(Args.StdQuantile)
            StdQ  = quantile(BackSt, Args.StdQuantile);
            FlagS  = BackSt>StdQ(1) & BackSt<StdQ(2);
        else
            FlagS  = true(Nsrc,1);
        end
        FlagBS = FlagB & FlagS;

        Cube   = Cube(:,:,FlagBS);
        Xstamp = Xstamp(FlagBS);
        Ystamp = Ystamp(FlagBS);
        SN     = SN(FlagBS,:);
        if numel(X) == numel(FlagBS)
            X = X(FlagBS);
            Y = Y(FlagBS);
        end
        Nsrc   = numel(Xstamp);

    else
        FlagBS = true(Nsrc,1);
    end


    if Nsrc>0
        % 1st and 2nd moments
        [M1, M2] = imUtil.sources.moments(Cube, 'SN',SN(:,2), 'StampX',Xstamp, 'StampY',Ystamp, 'X',0, 'Y',0, 'Annulus',Args.Annulus);
        if ~isempty(Args.SigmaQuantile)
    
            StAB     = imUtil.psf.mom2shape(M2.X2, M2.Y2, M2.XY);
            % remove sources by 2nd moment
            [ValA] = quantile(StAB.A, Args.SigmaQuantile);
            FlagM2 = StAB.A>ValA(1) & StAB.A<ValA(2);
            SN     = SN(FlagM2,:);
            Xstamp = Xstamp(FlagM2);
            Ystamp = Ystamp(FlagM2);
            Cube   = Cube(:,:,FlagM2);
            M1.X   = M1.X(FlagM2);
            M1.Y   = M1.Y(FlagM2);
            M2.X2  = M2.X2(FlagM2);
            M2.Y2  = M2.Y2(FlagM2);
            M2.XY  = M2.XY(FlagM2);
            if numel(X) == numel(FlagM2)
                X = X(FlagM2);
                Y = Y(FlagM2);
            end

            Nsrc   = numel(Xstamp);
    
            % IndM2  = StAB.A>ValA(1) & StAB.A<ValA(2);
            % SN     = SN(IndM2,:);
            % Xstamp = Xstamp(IndM2);
            % Ystamp = Ystamp(IndM2);
            % Cube   = Cube(:,:,IndM2);
            % M1.X   = M1.X(IndM2);
            % M1.Y   = M1.Y(IndM2);
            % M2.X2  = M2.X2(IndM2);
            % M2.Y2  = M2.Y2(IndM2);
            % M2.XY  = M2.XY(IndM2);
        end
    end

    if Nsrc>0
        % shift stamps to 1st moment
        switch Args.ShiftMethod
            case 'lanczos3'
                Cube = imUtil.trans.mex.shift_lanczos3(Cube, -M1.X, -M1.Y);
            case 'fft'
                Cube = imUtil.trans.shift_fft(Cube, -M1.X, -M1.Y);
            otherwise
                error('Unknown ShiftMethod option');
        end

        % testing that M1.X, M1.Y distributed around 0
        %[M1, M2] = imUtil.sources.moments(Cube, 'SN',SN(:,2), 'StampX',Xstamp, 'StampY',Ystamp, 'X',0, 'Y',0, 'Annulus',Args.Annulus);

        % Drop stamps whose sum is not positive (issue #1355): normalizing
        % them would add an inverted (or exploding) star to the stack.
        Norm     = sum(Cube,[1 2], 'omitnan');
        FlagNorm = Norm(:)>0 & isfinite(Norm(:));
        Result.NnonPosNorm = sum(~FlagNorm);
        if Result.NnonPosNorm>0
            warning('imUtil:psf:buildPSF:nonPosNorm', ...
                    'buildPSF: dropped %d of %d PSF star(s) with stamp sum <= 0', ...
                    Result.NnonPosNorm, Nsrc);
            Cube   = Cube(:,:,FlagNorm);
            Norm   = Norm(:,:,FlagNorm);
            SN     = SN(FlagNorm,:);
            Xstamp = Xstamp(FlagNorm);
            Ystamp = Ystamp(FlagNorm);
            M1.X   = M1.X(FlagNorm);
            M1.Y   = M1.Y(FlagNorm);
            M2.X2  = M2.X2(FlagNorm);
            M2.Y2  = M2.Y2(FlagNorm);
            M2.XY  = M2.XY(FlagNorm);
            if numel(X) == numel(FlagNorm)
                X = X(FlagNorm);
                Y = Y(FlagNorm);
            end
            Nsrc   = numel(Norm);
        end
    end

    % Too few PSF stars to build a meaningful master PSF (issue #1276): take
    % the same graceful path as "no stars found" - an empty PSF - rather than
    % stacking one or two stamps.
    if Nsrc>0 && ~isempty(Args.MinNumGoodPsf) && Nsrc<Args.MinNumGoodPsf
        warning('imUtil:psf:buildPSF:tooFewStars', ...
                'buildPSF: only %d PSF star(s) survived selection (MinNumGoodPsf=%d) - no PSF built', ...
                Nsrc, Args.MinNumGoodPsf);
        Nsrc = 0;
    end

    if Nsrc>0
        % normalize all PSFs in cube to unity
        InvNorm = reshape(1./Norm, 1, 1, []);
        Cube = Cube.*InvNorm;
    
        switch lower(Args.SumMethod)
            case 'sigclip_mex'
                %MA=mean(A,3,'omitnan'); SA=std(A,[],3,'omitnan'); Z= (A-MA)./SA;
                %Flag=Z<-2 | Z>2; A(Flag)=NaN; MA=mean(A,3,'omitnan'); NN=sum(~isnan(A),3);
                %[MeanPSF,N]=tools.math.stat.mex.sigma_clip_cube(A,[2 2]);
                if Args.Weighted
                    Weights = 1./max(SN(:,2), Args.WeightsMaxSN);
                else
                    Weights = [];
                end
                [MeanPSF, VarPSF, N] = tools.math.stat.mex.sigmaClipCubeN(Cube, Args.SigmaClip, Args.SigmaClipNiter, Weights);
    
            case 'sigclip'
                [MeanPSF,VarPSF,FlagGood,GoodCounter] = imUtil.image.mean_sigclip(Cube, 3, Args.mean_sigclipArgs{:});
            case 'mean'
                MeanPSF = mean(Cube, 3, 'omitnan');
                VarPSF  = var(Cube,1, 3, 'omitnan');
            case 'median'
                MeanPSF = median(Cube, 3, 'omitnan');
                VarPSF  = var(Cube,1, 3, 'omitnan');
            otherwise
                error('Unknown SumMethod option');
        end
    
        if Args.VarOfMean
            VarPSF = VarPSF./Nsrc;
        end
    
        Result.Nsrc = Nsrc;
        Result.SN   = SN;
        Result.X    = X;
        Result.Y    = Y;
        Result.M1   = M1;
        Result.M2   = M2;

        % fit to analytical function
        % FFU
        if Args.FitAnalytical
            [R, MeanPSF] = imUtil.psf.fitFunPSF(MeanPSF, 'Funs',{@imUtil.kernel2.gauss, @imUtil.kernel2.lorentzian}, 'Par0',{[2 2 0],[1]}, 'Norm0',[1 1]);
            Args.SuppressThreshold = [];
        end

        % --- empirical wing calibration from bright/near-saturated stars
        %     (only possible when Image is the original 2D image, not a
        %     pre-cut cube -- there is no source image left to cut
        %     additional bright-star stamps from in the cube case) ---
        ProfileRadius = [];
        ProfileValue = [];
        ProfileSuccess = false;
        UseVisitWing = ~isempty(Args.WingProfile) && isstruct(Args.WingProfile) ...
                       && isfield(Args.WingProfile, 'Success') && Args.WingProfile(1).Success;
        if strcmpi(Args.WingsMethod, 'empirical') && UseVisitWing
            % Visit-level wing: re-anchor the precomputed SHAPE profile onto
            % THIS core at the splice radius. The shape (visit-stable) is
            % shared across epochs; only the scalar anchor - the core's ring
            % median at the 1%-of-peak radius, measured from the stacked
            % core, hence low-noise - is per-epoch. This removes the
            % epoch-to-epoch wing-estimation noise of the internal
            % calibration below while keeping truthful wings.
            % Works for cube input too (no source image needed).
            R1Emp = imUtil.psf.radiusAtFraction(MeanPSF, Args.SuppressThreshold);
            PR = double(Args.WingProfile(1).Radius(:));
            PV = double(Args.WingProfile(1).Value(:));
            if numel(PR) >= 2
                % Anchor radius: R1Emp clipped into the measured profile
                % range. CRITICAL: CoreVal and Panchor must be evaluated at
                % the SAME radius - measuring CoreVal at round(R1Emp) while
                % evaluating the shape at the clipped radius inflates the
                % scale by the profile slope across the gap whenever
                % R1Emp < PR(1) (good-seeing crops: R1Emp=3 vs profile start
                % 4 -> wings ~x3 too high; 1677 field, 9/24 crops).
                Ranchor = min(max(R1Emp, PR(1)), PR(end));
                [NyP, NxP] = size(MeanPSF);
                [XgP, YgP] = meshgrid(1:NxP, 1:NyP);
                RBinP   = round(hypot(XgP - (NxP+1)/2, YgP - (NyP+1)/2));
                SelRing = RBinP == round(Ranchor);
                CoreVal = median(MeanPSF(SelRing), 'omitnan');
                Panchor = exp(interp1(PR, log(PV), Ranchor, 'linear'));
                if isfinite(CoreVal) && CoreVal > 0 && isfinite(Panchor) && Panchor > 0
                    ProfileRadius  = PR;
                    ProfileValue   = PV .* (CoreVal ./ Panchor);
                    ProfileSuccess = true;
                end
            end
            % on any failure ProfileSuccess stays false -> wingsFix falls
            % back to cosbell (never silently to a wrong scale)
        elseif strcmpi(Args.WingsMethod, 'empirical') && ismatrix(Image)
            R1Emp = imUtil.psf.radiusAtFraction(MeanPSF, Args.SuppressThreshold);

            if isempty(Args.WingRangeSN)
                WingRangeSN = [Args.RangeSN(2), Inf];
            else
                WingRangeSN = Args.WingRangeSN;
            end

            FlagWingSN = Args.SN(:,2) > WingRangeSN(1) & Args.SN(:,2) <= WingRangeSN(2);
            Xw = Args.X(FlagWingSN);
            Yw = Args.Y(FlagWingSN);

            if numel(Xw) >= Args.MinWingStars
                CubeW = imUtil.cut.image2cutouts(Image, Xw, Yw, CutoutRadius, Args.image2cutoutsArgs{:});

                if Args.SubAnnulusBack
                    if strcmpi(Args.StampBack, 'global') && numel(Args.Back) > 1
                        BackCubeW = imUtil.cut.image2cutouts(single(Args.Back), Xw, Yw, CutoutRadius, Args.image2cutoutsArgs{:});
                        CubeW = CubeW - BackCubeW;
                    elseif strcmpi(Args.StampBack, 'global')
                        CubeW = CubeW - Args.Back;
                    else
                        [CubeW,~,~,~] = imUtil.sources.mex.annulus_median(CubeW, Args.Annulus, 0);
                    end
                end

                % sub-pixel recenter using catalog positions (not moments,
                % which a saturated core would corrupt)
                FracX = Xw - round(Xw);
                FracY = Yw - round(Yw);
                % follow Args.ShiftMethod, as the data cube does above: the
                % weight cube was shifted with the FFT unconditionally, so one
                % buildPSF call used two different interpolation kernels
                % (issue #1258)
                switch Args.ShiftMethod
                    case 'lanczos3'
                        CubeW = imUtil.trans.mex.shift_lanczos3(CubeW, -FracX, -FracY);
                    case 'fft'
                        CubeW = imUtil.trans.shift_fft(CubeW, -FracX, -FracY);
                    otherwise
                        error('Unknown ShiftMethod option');
                end

                if ~isempty(Args.SaturatedMask)
                    MaskCubeW = imUtil.cut.image2cutouts(double(Args.SaturatedMask), Xw, Yw, CutoutRadius, Args.image2cutoutsArgs{:});
                else
                    MaskCubeW = [];
                end

                [ProfileRadius, ProfileValue, ~, ProfileSuccess] = imUtil.psf.buildEmpiricalWing(...
                    CubeW, MaskCubeW, MeanPSF, R1Emp, 'MinWingStars',Args.MinWingStars);
            end
        end

        DetectionPSF = [];
        ExtendedPSF  = []; % population logic below is currently disabled (commented out); kept assigned so callers requesting DetectionPSF (a later positional output) don't error on this one being unassigned
        if Args.BuildDetectionPSF
            % Same pre-wingsFix core as the main output below, spliced with
            % the wing treatment validated safe for cross-correlation
            % source detection (imUtil.sources.multiIterExtractor), kept
            % independent of whatever WingsMethod was requested for the
            % main (photometry/subtraction) output.
            DetectionPSF = imUtil.psf.wingsFix(MeanPSF, 'WingsMethod','analytic',...
                                                         'SuppressThreshold',Args.SuppressThreshold,...
                                                         'WingsPowerLaw',Args.DetectionWingsPowerLaw,...
                                                         'SuppressFun',Args.SuppressFun,...
                                                         'SuppressFunPars',Args.SuppressFunPars,...
                                                         'ExtendedSize',Args.ExtendedSize,...
                                                         'ApplyEllipticityFallback',false);
        end

        % Elliptical-wing shape parameters from the pre-splice core.
        WingPA = 0;  WingQ = 1;
        if Args.EllipticalWings
            [WingPA, WingQ] = imUtil.psf.psfElongation(MeanPSF);
        end

        % With a visit-level wing profile in use, keep the wings even for an
        % elongated core: the epoch's own (elongated) core is preserved below
        % the splice radius either way, and a circular pooled wing beyond it
        % is far better than the cosbell fallback's NO wing - the fallback
        % toggles the ~3% wing flux on/off between epochs, which was measured
        % to dominate bright-star flux repeatability (issue #1178 thread,
        % field 1139: 9/20 epochs wing-less on the dense crop). The legacy
        % (per-epoch calibration) path keeps the fallback unchanged.
        [MeanPSF,InnerRadius] = imUtil.psf.wingsFix(MeanPSF, 'WingsMethod',Args.WingsMethod,...
                                                             'SuppressThreshold',Args.SuppressThreshold,...
                                                             'WingsPowerLaw',Args.WingsPowerLaw,...
                                                             'SuppressFun',Args.SuppressFun,...
                                                             'SuppressFunPars',Args.SuppressFunPars,...
                                                             'ExtendedSize',Args.ExtendedSize,...
                                                             'ProfileRadius',ProfileRadius,...
                                                             'ProfileValue',ProfileValue,...
                                                             'ProfileSuccess',ProfileSuccess,...
                                                             'PA',WingPA, 'AxisRatio',WingQ,...
                                                             'ApplyEllipticityFallback',~(UseVisitWing || Args.SkipEllipticityFallback || Args.EllipticalWings));

        % Crop back to the RadiusPSF stamp (see Args.CropToRadiusPSF doc).
        % Runs after the wing splice and the detection slice, so both keep
        % the geometry they were built with; only the shipped support
        % shrinks. VarPSF is scaled by the same normalization squared.
        if Args.CropToRadiusPSF
            HalfCur = (size(MeanPSF,1)-1)./2;
            if HalfCur > Args.RadiusPSF
                Ctr  = HalfCur + 1;
                Rng  = (Ctr-Args.RadiusPSF):(Ctr+Args.RadiusPSF);
                MeanPSF = MeanPSF(Rng, Rng);
                Snorm   = sum(MeanPSF(:));
                VarPSF  = VarPSF(Rng, Rng);
                if Snorm > 0
                    MeanPSF = MeanPSF./Snorm;
                    VarPSF  = VarPSF./(Snorm.^2);
                end
                if ~isempty(DetectionPSF)
                    DetectionPSF = DetectionPSF(Rng, Rng);
                    Sdet = sum(DetectionPSF(:));
                    if Sdet > 0
                        DetectionPSF = DetectionPSF./Sdet;
                    end
                end
            end
        end

        % smooth wings
        % if nargout>4
        %     [MeanPSF, InnerRad,ExtendedPSF] = imUtil.psf.suppressWings(MeanPSF, 'Fun',Args.SuppressFun,...
        %                                                         'Threshold',Args.SuppressThreshold,...
        %                                                         'FunPars',Args.SuppressFunPars,...
        %                                                         'Norm',true,...
        %                                                         'ExtendedSize',Args.ExtendedSize,...
        %                                                         'Alpha',Args.Alpha);
        % else
        %     [MeanPSF, InnerRad] = imUtil.psf.suppressWings(MeanPSF, 'Fun',Args.SuppressFun,...
        %                                                         'Threshold',Args.SuppressThreshold,...
        %                                                         'FunPars',Args.SuppressFunPars,...
        %                                                         'Norm',true);
        %     ExtendedPSF = [];
        % end
        Result.SuppressRad = InnerRadius;

        

    else
        Result.Nsrc = 0;
        Result.SuppressRad = NaN;
        Result.SN   = SN;
        Result.X    = X;
        Result.Y    = Y;
        MeanPSF = [];
        VarPSF  = [];
        Nsrc    = 0;
        ExtendedPSF = [];
        DetectionPSF = [];
    end

end
