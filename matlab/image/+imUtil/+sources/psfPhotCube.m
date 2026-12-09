function [Result, CubePsfSub] = psfPhotCube(Cube, Args)
    % The core function for PSF-fitting photometry.
    %   The input of this function is a cube of stamps of sources, and a
    %   PSF to fit.
    %   The fit is for only, flux and position.
    %   The function fits all the stamps simultanously.
    %   The flux fit is fitted linearly, while the positions are fitted
    %   using a one-directional steepest descent style method.
    %   In each iteration the PSF is shifted using fft-sub-pixels-shift.
    % Input  : - A background subtracted cube of stamps around sources.
    %            The third dimesnion is the stamp index.
    %            The code is debugged only for an odd-size PSF and stamps.
    %          * ...,key,val,...
    %            'PSF' - A PSF stamp to fit. If this is a scalar, then will
    %                   use a Gaussian PSF, which sigma-width is given by
    %                   the scalar. Default is 1.5.
    %            'Back' - Either a vector (element per stamp), or a cube
    %                   (the same size as the input cube) of background in the
    %                   cube. If empty (or Std is empty, then will
    %                   recaculate the background and std using
    %                   imUtil.sources.backgroundCube
    %                   This background will be subtracted prior to
    %                   fit, and will be returned to the CubePsfSub output.
    %                   If 0, then do not subtract background.
    %                   Default is []
    %            'Std' - Like 'Back', but for the std. Default is [].
    %            'FitRadius' - Radius around source center to fit.
    %                   This can be used in order to exclude regions
    %                   outside the stellar core.
    %                   For '2DGN' it may be increased for broad PSFs
    %                   (see ScaleWithPSF). Default is 3.
    %            'AnnulusRad' - If UseMex is true, then this is the
    %                   background annulus width. Default is 3.
    %            'backgroundCubeArgs' - A cell array of additional
    %                   arguments to pass to imUtil.sources.backgroundCube
    %                   Default is {}.
    %
    %            'Xinit' - A vector of initial X position for the PSF
    %                   position in the stamps. If empty, then 
    %                   use size/2 + 0.5. Default is [].
    %            'Yinit' - Like 'Xinit' but for the Y position.
    %                   Default is [].
    %
    %            Fitting-related parameters:
    %            'SmallStep' - Gradient step size. Default is 1e-4 (pix).
    %            'MaxStep' - Maximum step size in each iteration.
    %                   For '2DGN' it may be increased for broad PSFs
    %                   (see ScaleWithPSF). Default is 0.2.
    %            'ConvThresh' - Convergence threshold. Default is 1e-4.
    %            'MaxIter' - Max number of iterations. Default is 10.
    %            'SN' - Vector S/N to use for the conversion. (not useful)
    %                   Default is [].
    %            'UseSourceNoise' - A string indicating if implement
    %                   source noise in the fit. The function use the 
    %                   last estimator of the psf flux by the current best 
    %                   fit fromthe previous step. 
    %                   'all' - use from the second iteration and on.
    %                   'last' - use only in the last (additional) iteration. 
    %                   'off' - only background noise. 
    %                   Default is 'last'.
    %            'FitCircle' - Where the fit circle (FitRadius) is centred
    %                   during the iterations ('2DGN' only):
    %                   'start' - at the starting position of each source,
    %                           so the set of fitted pixels does not change
    %                           between iterations (issue #1160).
    %                   'step' - at the current position, moving with the
    %                           source at every iteration (old behaviour;
    %                           may bounce between two positions).
    %                   The final step with source noise and the returned
    %                   flux and chi2 always use a circle centred on the
    %                   final position. Default is 'start'.
    %            'CycleDetect' - A logical. If true, a source whose step
    %                   brings it back near its position of two iterations
    %                   ago gets half the step, and its maximum step is
    %                   halved ('2DGN' only). Default is true.
    %            'ScaleWithPSF' - A logical. If true, the fit radius and the
    %                   maximum step of each stamp are increased to
    %                   FitRadiusFWHM and MaxStepFWHM times the FWHM of its
    %                   PSF (FitRadius and MaxStep act as lower limits; a
    %                   larger radius is at most half the stamp size minus 1).
    %                   The FWHM is from the second moments of the PSF
    %                   stamp (one value per PSF plane). '2DGN' only.
    %                   Default is true.
    %            'FitRadiusFWHM' - See ScaleWithPSF. Default is 0.75.
    %            'MaxStepFWHM' - See ScaleWithPSF. Default is 0.05.
    %            'ZP' - ZP for magnitude calculations. Default is 25.
    % Output : - A structure with the following fields:
    %            .Chi2 - Vector of \chi^2 (element per stamp).
    %            .Dof - The number of degrees of freedom in the fit.
    %                   This is the stamp area minus 3.
    %            .Flux - Vector of fitted fluxes.
    %            .SNm - S/N for measurment, assuming gain=1 (Poisson
    %                   errors).
    %                   Note that if the source is negativem then S/N is
    %                   also negative.
    %            .DX - Vector of fitted X positions relative the Xcenter.
    %            .DY - Vector of fitted Y positions relative the Xcenter.
    %            .Xinit - Xinit
    %            .Yinit - Yinit
    %            .Xcenter - Stamp X center.
    %            .Ycenter - Stamp Y center.
    %            .ConvergeFlag - A column vector of logicals (one per stamp)
    %                   indicating if the PSF fitting for the stamp
    %                   converged (at any iteration).
    %            .ConvergeFlagIter - A matrix of logicals (MaxIter x stamps)
    %                   with the convergence state after each iteration.
    %                   If the iterations stopped early (all stamps
    %                   converged), the remaining rows repeat the last state.
    %            .NiterSrc - A column vector with the number of iterations
    %                   used for each stamp.
    %            .Niter - Number of iterations used.
    %            .FitRadius - A column vector with the fit radius used for
    %                   each stamp (see ScaleWithPSF). Empty if FitRadius
    %                   is empty.
    %            .Mag   - Magnitude (luptitude).
    %            .ShiftedPSF - Shifted PSF stamps
    %          - The input cube, after subtracting the fitted PSF from each
    %            stamp. If the background is provided, then it is returned
    %            to the stamps.
    % Author : Eran Ofek (Dec 2021)
    % Example: P=imUtil.kernel2.gauss;
    %          Ps=imUtil.trans.shift_fft(P,0.4,0.7);
    %          [R,S]=imUtil.sources.psfPhotCube(Ps, 'PSF',P)
    %          P=imUtil.kernel2.gauss(1.5.*ones(4,1));
    %          Ps=imUtil.trans.shift_fft(P,[0.4;0.7;-1.1;3.6],[0.7;-0.2;-0.9;-2.6]);
    %          Ps = Ps.*permute([100 110 200 300],[1 3 2]) + randn(15,15);
    %          Result = imUtil.sources.psfPhotCube(Ps, 'PSF',P(:,:,1))
   
    arguments
        Cube

        Args.PsfPhotMethod = '2DGN' % 'legacy';  % 'legacy'/'old' |'1D'|'2D'|'2DGN'
        Args.ShiftMethod   = 'lanczos3' % 'fft';     % 1 lanczos3, 2-fft

        Args.PSF        = 1.5;  % scalar will generate a Gaussian PSF - normalized to 1
        Args.Std        = [];   % vector or cube
        Args.Back       = [];
        Args.FitRadius  = 3;
        Args.AnnulusRad              = 3;
        Args.backgroundCubeArgs cell = {};
        
        Args.Xinit      = [];
        Args.Yinit      = [];
        
        Args.SmallStep  = 0.10; 
        Args.MaxStep    = 0.20;
        Args.FloorStep  = 3e-3;
        Args.ConvThresh = 1e-3;
        Args.MaxIter    = 8;

        Args.FitCircle char {mustBeMember(Args.FitCircle, {'start','step'})} = 'start';
        Args.CycleDetect logical  = true;
        Args.ScaleWithPSF logical = true;
        Args.FitRadiusFWHM        = 0.75;
        Args.MaxStepFWHM          = 0.05;

        Args.SN         = [];
        Args.UseSNR     = true; % false;
        
        Args.UseSourceNoise = 'last'; %'last'; %'off';
        Args.ZP         = 25; 
        % Flux->magnitude conversion for Result.Mag:
        % 'lup' - convert.luptitude | 'mag' - convert.magnitude (NaN for Flux<=0)
        Args.MagType char {mustBeMember(Args.MagType, {'lup','mag'})} = 'lup';
        Args.Gain       = 1;   % e-/ADU; source Poisson variance = Flux*PSF/Gain
        
        Args.Verbose logical = false;

        Args.UseMex          = false;
    end
    
    if isempty(Cube)
        % Cube is empty
        Result = struct();
        Result.Chi2         = [];
        Result.Dof          = [];
        Result.Flux         = [];
        Result.FluxErr      = [];
        Result.SNm          = [];
        Result.Mag          = [];
        Result.DX           = [];
        Result.DY           = [];
        Result.Xinit        = [];
        Result.Yinit        = [];
        Result.Xcenter      = [];
        Result.Ycenter      = [];
        Result.ConvergeFlag = [];
        Result.ConvergeFlagIter = [];
        Result.NiterSrc     = [];
        Result.Niter        = [];
        Result.FitRadius    = [];
        Result.ShiftedPSF   = [];
        Result.Back         = [];
        Result.StdBack      = [];
        CubePsfSub          = [];
        return;
    end


    if strcmp(Args.PsfPhotMethod, 'legacy') || strcmp(Args.PsfPhotMethod, 'old')
        % call legacy (old) function 
        [Result, CubePsfSub] = imUtil.sources.psfPhotCube_legacy(Cube, 'PSF',Args.PSF, 'Std',Args.Std, 'Back',Args.Back, 'FitRadius',Args.FitRadius, 'AnnulusRad',Args.AnnulusRad,...
                                                        'backgroundCubeArgs',Args.backgroundCubeArgs,...
                                                        'Xinit',Args.Xinit, 'Yinit',Args.Yinit,...
                                                        'SmallStep',Args.SmallStep, 'MaxStep',Args.MaxStep, 'FloorStep',Args.FloorStep, 'ConvThresh',Args.ConvThresh,...
                                                        'MaxIter',Args.MaxIter,...
                                                        'SN',Args.SN, 'UseSNR',Args.UseSNR,...
                                                        'UseSourceNoise',Args.UseSourceNoise,...
                                                        'ZP',Args.ZP,...
                                                        'MagType',Args.MagType,...
                                                        'Verbose',Args.Verbose,...
                                                        'UseMex',Args.UseMex);
        % same convergence outputs as the new code
        FlagIter = Result.ConvergeFlag > 0;
        Nit      = Result.Niter;
        if Nit >= 1 && Nit < size(FlagIter,1)
            FlagIter(Nit+1:end,:) = repmat(FlagIter(Nit,:), size(FlagIter,1)-Nit, 1);
        end
        [IsConv, FirstConv]     = max(FlagIter, [], 1);
        NiterSrc                = repmat(Nit, 1, size(FlagIter,2));
        NiterSrc(IsConv)        = FirstConv(IsConv);
        Result.ConvergeFlag     = any(FlagIter, 1).';
        Result.ConvergeFlagIter = FlagIter;
        Result.NiterSrc         = NiterSrc(:);
        return;
    end

    %% New code

    % 1 lanczos3, 2-fft
    switch Args.ShiftMethod
        case 'fft'
            Args.ShiftMethod = 2;
        case 'lanczos3'
            Args.ShiftMethod = 1;
        otherwise
            error('Unknown ShiftMethod option');
    end


    Args.UseSourceNoise = lower(Args.UseSourceNoise);
    if ~ismember(Args.UseSourceNoise, {'all','last','off'})
        error('UseSourceNoise must be ''all'', ''last'', or ''off''');
    end

    [Ny, Nx, Nim] = size(Cube);

    if numel(Args.PSF) == 1
        Args.PSF = imUtil.kernel2.gauss(Args.PSF);
    end

    Xcenter = Nx .* 0.5 + 0.5;
    Ycenter = Ny .* 0.5 + 0.5;

    VecXrel = cast((1:Nx) - Xcenter, 'like',Cube);
    VecYrel = cast((1:Ny) - Ycenter, 'like',Cube);

    if isempty(Args.Xinit)
        Args.Xinit = Xcenter;
    end
    if isempty(Args.Yinit)
        Args.Yinit = Ycenter;
    end

    Args.Xinit = localExpandInit(Args.Xinit, Nim);
    Args.Yinit = localExpandInit(Args.Yinit, Nim);

    if isempty(Args.FitRadius)
        FitRadius2 = [];
    else
        FitRadius2 = Args.FitRadius.^2;
    end

    [CubeFit, Back, StdBack, BackgroundWasSubtracted] = localPrepareBackground(Cube, Args);
    Std = StdBack;

    Args.SmallStep  = cast(Args.SmallStep, 'like',Cube);
    Args.ConvThresh = cast(Args.ConvThresh, 'like',Cube); 
    Args.MaxStep    = cast(Args.MaxStep, 'like',Cube);
    [SmallStep, ConvThresh] = localPrepareStepControl(Args, Nim);

    % convergence controls of issue #1160 ('2DGN' only)
    IsGN        = strcmpi(Args.PsfPhotMethod, '2DGN');
    FixedCircle = IsGN && strcmp(Args.FitCircle, 'start');
    CycleDetect = IsGN && Args.CycleDetect;
    MaxStepSrc  = repmat(Args.MaxStep, 1, Nim);   % per-stamp step limit
    if IsGN && Args.ScaleWithPSF
        PsfFWHM = localPsfFwhm(Args.PSF, Nim);
        MaxStepSrc = max(MaxStepSrc, cast(Args.MaxStepFWHM .* PsfFWHM, 'like',Cube));
        if ~isempty(FitRadius2)
            MaxRadius  = max(min(Nx, Ny).*0.5 - 1, Args.FitRadius);
            FitRadius2 = min(max(Args.FitRadius, Args.FitRadiusFWHM .* PsfFWHM), MaxRadius).^2;
            FitRadius2 = reshape(double(FitRadius2), 1, 1, Nim);
        end
    end
    MaxStepFit   = double(max(MaxStepSrc));       % scalar limit for the solver
    MaxStepFirst = MaxStepSrc;                    % before cycle halving

    DX = cast(Args.Xinit(:).' - Xcenter, 'like',Cube);
    DY = cast(Args.Yinit(:).' - Ycenter, 'like',Cube);
    DX0 = DX;
    DY0 = DY;

    ConvergeFlag = false(Args.MaxIter, Nim);
    AppFlux      = nan(Args.MaxIter, Nim);

    AdditionalIter = false;
    %UseSourceNoise = false;
    switch lower(Args.UseSourceNoise)
        case 'all'
            UseSourceNoise = true;
        case 'off'
            UseSourceNoise = false;
        case 'last'
            AdditionalIter = true;
            UseSourceNoise = false;
        otherwise
            error('Unknown UseSourceNoise option');
    end

    Ind = 0;
    Active = true(1, Nim);
    NiterSrc = zeros(1, Nim);
    PrevDX   = DX;
    PrevDY   = DY;

    while Ind < Args.MaxIter && any(Active)
        Ind = Ind + 1;

        if UseSourceNoise && Ind > 1
            [~, FluxTmp, ShiftedPSFTmp] = internalCalcChi2( ...
                CubeFit, Std, Args.PSF, DX, DY, VecXrel, VecYrel, FitRadius2, Args.ShiftMethod, Args.UseMex);
            Std = localUpdateStdWithSourceNoise(FluxTmp, ShiftedPSFTmp, StdBack, Args.Gain);
        end

        switch upper(Args.PsfPhotMethod)
            case '1D'
                [StepX, StepY, AppFlux(Ind,:)] = gradDescentPSF1D( ...
                    CubeFit, Std, Args.PSF, DX, DY, VecXrel, VecYrel, ...
                    FitRadius2, SmallStep, Args.MaxStep, Args.ShiftMethod, Args.UseMex);

            case '2D'
                [StepX, StepY, AppFlux(Ind,:)] = gradDescentPSF2D( ...
                    CubeFit, Std, Args.PSF, DX, DY, VecXrel, VecYrel, ...
                    FitRadius2, SmallStep, Args.MaxStep, Args.ShiftMethod, Args.UseMex);

            case '2DGN'
                if FixedCircle
                    DXm = DX0;
                    DYm = DY0;
                else
                    DXm = DX;
                    DYm = DY;
                end
                [StepX, StepY, AppFlux(Ind,:)] = gradDescentPSF2DGN( ...
                    CubeFit, Std, Args.PSF, DX, DY, VecXrel, VecYrel, ...
                    FitRadius2, SmallStep, MaxStepFit, Args.ShiftMethod, Args.UseMex, DXm, DYm);
                StepX = sign(StepX) .* min(abs(StepX), MaxStepSrc);
                StepY = sign(StepY) .* min(abs(StepY), MaxStepSrc);
            otherwise
                error('Unknown PsfPhotMethod option');
        end

        if CycleDetect && Ind >= 2
            % back near the position of two iterations ago: half step
            StepLen = hypot(StepX, StepY);
            Cycled = Active & StepLen > 0 & ...
                     hypot(DX + StepX - PrevDX, DY + StepY - PrevDY) < 0.25 .* StepLen;
            StepX(Cycled)      = 0.5 .* StepX(Cycled);
            StepY(Cycled)      = 0.5 .* StepY(Cycled);
            MaxStepSrc(Cycled) = 0.5 .* MaxStepSrc(Cycled);
        end
        PrevDX = DX;
        PrevDY = DY;

        StepX(~Active) = 0;
        StepY(~Active) = 0;

        DX = DX + StepX;
        DY = DY + StepY;

        NiterSrc(Active) = Ind;
        ConvergeFlag(Ind,:) = abs(StepX) < ConvThresh(:).' & abs(StepY) < ConvThresh(:).';
        Active = ~ConvergeFlag(Ind,:);

        if Args.Verbose
            fprintf('Iter: %2.0d of %d, converged: %d of %d\n', ...
                Ind, Args.MaxIter, sum(ConvergeFlag(Ind,:)), Nim);
        end
    end

    if AdditionalIter
        [~, FluxTmp, ShiftedPSFTmp] = internalCalcChi2( ...
            CubeFit, Std, Args.PSF, DX, DY, VecXrel, VecYrel, FitRadius2, Args.ShiftMethod, Args.UseMex);

        Std = localUpdateStdWithSourceNoise(FluxTmp, ShiftedPSFTmp, StdBack, Args.Gain);

        switch upper(Args.PsfPhotMethod)
            case '1D'
                [StepX, StepY] = gradDescentPSF1D( ...
                    CubeFit, Std, Args.PSF, DX, DY, VecXrel, VecYrel, ...
                    FitRadius2, SmallStep, Args.MaxStep, Args.ShiftMethod, Args.UseMex);
            case '2D'
                [StepX, StepY] = gradDescentPSF2D( ...
                    CubeFit, Std, Args.PSF, DX, DY, VecXrel, VecYrel, ...
                    FitRadius2, SmallStep, Args.MaxStep, Args.ShiftMethod, Args.UseMex);
            case '2DGN'
                [StepX, StepY] = gradDescentPSF2DGN( ...
                    CubeFit, Std, Args.PSF, DX, DY, VecXrel, VecYrel, ...
                    FitRadius2, SmallStep, MaxStepFit, Args.ShiftMethod, Args.UseMex, DX, DY);
                StepX = sign(StepX) .* min(abs(StepX), MaxStepFirst);
                StepY = sign(StepY) .* min(abs(StepY), MaxStepFirst);
            otherwise
                error('Unknown PsfPhotMethod option');    
        end

        DX = DX + StepX;
        DY = DY + StepY;
    end

    % fix: rebuild the source-noise Std at the final (DX,DY) so the
    % reported Chi2/Flux/FluxErr/SNm use a noise map consistent with the
    % final position (removes the one-step lag from the loop / additional
    % iteration). No-op for UseSourceNoise='off'.
    if AdditionalIter || UseSourceNoise
        [~, FluxTmp, ShiftedPSFTmp] = internalCalcChi2( ...
            CubeFit, Std, Args.PSF, DX, DY, VecXrel, VecYrel, FitRadius2, Args.ShiftMethod, Args.UseMex);
        Std = localUpdateStdWithSourceNoise(FluxTmp, ShiftedPSFTmp, StdBack, Args.Gain);
    end

    [Chi2, Flux, ShiftedPSF, Dof, FluxErr] = internalCalcChi2( ...
        CubeFit, Std, Args.PSF, DX, DY, VecXrel, VecYrel, FitRadius2, Args.ShiftMethod, Args.UseMex);

    Result = struct();
    Result.Chi2         = Chi2(:);
    Result.Dof          = Dof(:);
    Result.Flux         = Flux(:);
    Result.FluxErr      = FluxErr(:);
    Result.SNm          = Flux(:) ./ FluxErr(:);
    if strcmp(Args.MagType, 'mag')
        Result.Mag      = convert.magnitude(Result.Flux, 10.^(0.4 .* Args.ZP));
    else
        Result.Mag      = convert.luptitude(Result.Flux, 10.^(0.4 .* Args.ZP));
    end
    Result.DX           = DX(:);
    Result.DY           = DY(:);
    Result.Xinit        = Args.Xinit(:);
    Result.Yinit        = Args.Yinit(:);
    Result.Xcenter      = Xcenter;
    Result.Ycenter      = Ycenter;
    % rows after an early stop repeat the last state
    if Ind >= 1 && Ind < Args.MaxIter
        ConvergeFlag(Ind+1:end,:) = repmat(ConvergeFlag(Ind,:), Args.MaxIter-Ind, 1);
    end
    Result.ConvergeFlag     = any(ConvergeFlag, 1).';
    Result.ConvergeFlagIter = ConvergeFlag;
    Result.NiterSrc         = NiterSrc(:);
    Result.Niter        = Ind;
    if isempty(FitRadius2)
        Result.FitRadius = [];
    else
        Result.FitRadius = sqrt(double(FitRadius2(:))) .* ones(Nim, 1);
    end
    Result.ShiftedPSF   = ShiftedPSF;
    Result.Back         = Back;
    Result.StdBack      = StdBack;

    if nargout > 1
        CubePsfSub = CubeFit - ShiftedPSF .* reshape(Flux, 1, 1, []);
        if BackgroundWasSubtracted
            CubePsfSub = CubePsfSub + Back;
        end
    end
end


%% =========================================================================
% Internal functions
% =========================================================================

function Init = localExpandInit(Init, Nim)
    if isscalar(Init)
        Init = repmat(Init, Nim, 1);
    else
        Init = Init(:);
        if numel(Init) ~= Nim
            error('Xinit/Yinit must be scalar or have one element per stamp');
        end
    end
end


function [CubeFit, Back, StdBack, BackgroundWasSubtracted] = localPrepareBackground(Cube, Args)
    if isequal(Args.Back, 0)
        Back = zeros(size(Cube), 'like', Cube);

        if isempty(Args.Std)
            [~, StdBack] = imUtil.sources.backgroundCube(Cube, 'AnnulusRad',Args.AnnulusRad, Args.backgroundCubeArgs{:}, 'Squeeze', false);
        else
            StdBack = localExpandToCubeOrStamp(Args.Std, size(Cube), 'Std', Cube);
        end

        CubeFit = Cube;
        BackgroundWasSubtracted = false;
        return;
    end

    if isempty(Args.Back) && isempty(Args.Std)
        [Back, StdBack] = imUtil.sources.backgroundCube(Cube, 'AnnulusRad',Args.AnnulusRad, Args.backgroundCubeArgs{:}, 'Squeeze', false);
        CubeFit = Cube - Back;
        BackgroundWasSubtracted = true;
        return;
    end

    if ~isempty(Args.Back) && isempty(Args.Std)
        Back = localExpandToCubeOrStamp(Args.Back, size(Cube), 'Back', Cube);
        [~, StdBack] = imUtil.sources.backgroundCube(Cube, 'AnnulusRad',Args.AnnulusRad, Args.backgroundCubeArgs{:}, 'Squeeze', false);
        CubeFit = Cube - Back;
        BackgroundWasSubtracted = true;
        return;
    end

    if isempty(Args.Back) && ~isempty(Args.Std)
        [Back, ~] = imUtil.sources.backgroundCube(Cube, 'AnnulusRad',Args.AnnulusRad, Args.backgroundCubeArgs{:}, 'Squeeze', false);
        StdBack = localExpandToCubeOrStamp(Args.Std, size(Cube), 'Std', Cube);
        CubeFit = Cube - Back;
        BackgroundWasSubtracted = true;
        return;
    end

    Back    = localExpandToCubeOrStamp(Args.Back, size(Cube), 'Back', Cube);
    StdBack = localExpandToCubeOrStamp(Args.Std,  size(Cube), 'Std',  Cube);

    CubeFit = Cube - Back;
    BackgroundWasSubtracted = true;
end


function Value = localExpandToCubeOrStamp(ValueIn, CubeSize, NameStr, LikeValue)
    Ny  = CubeSize(1);
    Nx  = CubeSize(2);
    if numel(CubeSize)==2
        Nim = 1;
    else
        Nim = CubeSize(3);
    end
    
    if isscalar(ValueIn)
        Value = repmat(cast(ValueIn, 'like', LikeValue), Ny, Nx, Nim);
        return;
    end

    if isvector(ValueIn)
        if numel(ValueIn) ~= Nim
            error('%s vector must contain one element per stamp', NameStr);
        end
        Value = cast(reshape(ValueIn(:), 1, 1, Nim), 'like', LikeValue);
        return;
    end

    if isequal(size(ValueIn), CubeSize)
        Value = cast(ValueIn, 'like', LikeValue);
        return;
    end

    error('%s must be scalar, vector of length Nim, or a cube of size(Cube)', NameStr);
end


function [SmallStep, ConvThresh] = localPrepareStepControl(Args, Nim)
    if isempty(Args.SN) || ~Args.UseSNR
        SmallStep  = repmat(Args.SmallStep, Nim, 1);
        ConvThresh = repmat(Args.ConvThresh, Nim, 1);
    else
        SN = Args.SN(:);
        if numel(SN) ~= Nim
            error('SN must contain one element per stamp');
        end
        SN_Pos = max(0.5,SN); % to avoid negative S/N
        ConvThresh = max(0.5 ./ SN_Pos, Args.ConvThresh);
        SmallStep  = max(Args.SmallStep ./ SN_Pos, Args.FloorStep);
    end
end


function Std = localUpdateStdWithSourceNoise(Flux, ShiftedPSF, StdBack, Gain)
    Flux3 = reshape(Flux, 1, 1, []);
    ModelVar = Flux3 .* ShiftedPSF ./ Gain;
    ModelVar = max(ModelVar, 0);
    Var = max(ModelVar + StdBack.^2, eps(class(StdBack)));
    Std = sqrt(Var);
end


function [StepX, StepY, AppFlux] = gradDescentPSF1D( ...
    Cube, Std, PSF, DX, DY, VecXrel, VecYrel, FitRadius2, SmallStep, MaxStep, ShiftMethod, UseMex)

    Nim = numel(DX);
    OutClass = class(DX);
    [Cube, Std, PSF, DX, DY, VecXrel, VecYrel, SmallStep, MaxStep] = localCastToDouble( ...
        Cube, Std, PSF, DX, DY, VecXrel, VecYrel, SmallStep, MaxStep);
    StepRef = SmallStep(1);
    VecD = [0; StepRef; 2 .* StepRef];
    H = VecD .^ [0 1 2];

    if all(abs(SmallStep - StepRef) < eps(max(abs(SmallStep))))
        Scale = 1;
    else
        Ratio = SmallStep ./ StepRef;
        Scale = [ones(1, Nim); Ratio.'; (Ratio.^2).'];
    end

    [Chi2_0, AppFlux] = internalCalcChi2( ...
        Cube, Std, PSF, DX, DY, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);

    Chi2_X1 = internalCalcChi2( ...
        Cube, Std, PSF, DX + SmallStep.', DY, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);

    Chi2_X2 = internalCalcChi2( ...
        Cube, Std, PSF, DX + 2 .* SmallStep.', DY, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);

    UseBacklash = false;
    if UseBacklash
        ParX = H \ [Chi2_0.'; Chi2_X1.'; Chi2_X2.']; % slower
    else
        d0 = VecD(1);
        d1 = VecD(2);
        d2 = VecD(3);
        
        f0 = Chi2_0(:).';
        f1 = Chi2_X1(:).';
        f2 = Chi2_X2(:).';
        
        Den0 = (d0 - d1) .* (d0 - d2);
        Den1 = (d1 - d0) .* (d1 - d2);
        Den2 = (d2 - d0) .* (d2 - d1);
        
        ParX = zeros(3, numel(f0), 'like', f0);
        
        ParX(1,:) = f0 .* ( d1 .* d2 ./ Den0 ) + ...
                    f1 .* ( d0 .* d2 ./ Den1 ) + ...
                    f2 .* ( d0 .* d1 ./ Den2 );
        
        ParX(2,:) = f0 .* (-(d1 + d2) ./ Den0 ) + ...
                    f1 .* (-(d0 + d2) ./ Den1 ) + ...
                    f2 .* (-(d0 + d1) ./ Den2 );
        
        ParX(3,:) = f0 .* ( 1 ./ Den0 ) + ...
                    f1 .* ( 1 ./ Den1 ) + ...
                    f2 .* ( 1 ./ Den2 );
    end


    if ~isscalar(Scale)
        ParX = ParX ./ Scale;
    end

    Chi2_Y1 = internalCalcChi2( ...
        Cube, Std, PSF, DX, DY + SmallStep.', VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);

    Chi2_Y2 = internalCalcChi2( ...
        Cube, Std, PSF, DX, DY + 2 .* SmallStep.', VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);

    if UseBacklash
        ParY = H \ [Chi2_0.'; Chi2_Y1.'; Chi2_Y2.']; % slower
    else
        f1 = Chi2_Y1(:).';
        f2 = Chi2_Y2(:).';
        
        Den0 = (d0 - d1) .* (d0 - d2);
        Den1 = (d1 - d0) .* (d1 - d2);
        Den2 = (d2 - d0) .* (d2 - d1);
        
        ParY = zeros(3, numel(f0), 'like', f0);
        
        ParY(1,:) = f0 .* ( d1 .* d2 ./ Den0 ) + ...
                    f1 .* ( d0 .* d2 ./ Den1 ) + ...
                    f2 .* ( d0 .* d1 ./ Den2 );
        
        ParY(2,:) = f0 .* (-(d1 + d2) ./ Den0 ) + ...
                    f1 .* (-(d0 + d2) ./ Den1 ) + ...
                    f2 .* (-(d0 + d1) ./ Den2 );
        
        ParY(3,:) = f0 .* ( 1 ./ Den0 ) + ...
                    f1 .* ( 1 ./ Den1 ) + ...
                    f2 .* ( 1 ./ Den2 );
    end

    if ~isscalar(Scale)
        ParY = ParY ./ Scale;
    end

    StepX   = cast(localParabolaStep(ParX, MaxStep), OutClass);
    StepY   = cast(localParabolaStep(ParY, MaxStep), OutClass);
    AppFlux = cast(AppFlux, OutClass);
end


function [StepX, StepY, AppFlux] = gradDescentPSF2D( ...
    Cube, Std, PSF, DX, DY, VecXrel, VecYrel, FitRadius2, SmallStep, MaxStep, ShiftMethod, UseMex)

    Nim = numel(DX);
    OutClass = class(DX);
    [Cube, Std, PSF, DX, DY, VecXrel, VecYrel, SmallStep, MaxStep] = localCastToDouble( ...
        Cube, Std, PSF, DX, DY, VecXrel, VecYrel, SmallStep, MaxStep);

    [F0, AppFlux] = internalCalcChi2( ...
        Cube, Std, PSF, DX, DY, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);

    sx = SmallStep(:).';
    sy = SmallStep(:).';

    Fxp = internalCalcChi2(Cube, Std, PSF, DX + sx, DY,      VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);
    Fxm = internalCalcChi2(Cube, Std, PSF, DX - sx, DY,      VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);
    Fyp = internalCalcChi2(Cube, Std, PSF, DX,      DY + sy, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);
    Fym = internalCalcChi2(Cube, Std, PSF, DX,      DY - sy, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);

    Fpp = internalCalcChi2(Cube, Std, PSF, DX + sx, DY + sy, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);
    Fpm = internalCalcChi2(Cube, Std, PSF, DX + sx, DY - sy, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);
    Fmp = internalCalcChi2(Cube, Std, PSF, DX - sx, DY + sy, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);
    Fmm = internalCalcChi2(Cube, Std, PSF, DX - sx, DY - sy, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex);

    if UseMex
        [StepX, StepY] = imUtil.sources.mex.psfPhotCube_step2d_mex( ...
                    F0, Fxp, Fxm, Fyp, Fym, Fpp, Fpm, Fmp, Fmm, sx, sy, MaxStep);
    else

        Gx  = (Fxp - Fxm) ./ (2 .* sx);
        Gy  = (Fyp - Fym) ./ (2 .* sy);
    
        Hxx = (Fxp - 2 .* F0 + Fxm) ./ (sx.^2);
        Hyy = (Fyp - 2 .* F0 + Fym) ./ (sy.^2);
        Hxy = (Fpp - Fpm - Fmp + Fmm) ./ (4 .* sx .* sy);
    
        StepX = zeros(1, Nim);
        StepY = zeros(1, Nim);
    
        for Iim = 1:Nim
            Hmat = [Hxx(Iim), Hxy(Iim); Hxy(Iim), Hyy(Iim)];
            Gvec = [Gx(Iim); Gy(Iim)];
    
            if all(isfinite(Hmat), 'all') && all(isfinite(Gvec))
                if det(Hmat) > 0 && Hxx(Iim) > 0 && Hyy(Iim) > 0
                    Step = -Hmat \ Gvec;
                else
                    % per-axis steps, always downhill (negative curvature
                    % would otherwise step toward a chi2 maximum)
                    Step = zeros(2,1);
                    if isfinite(Hxx(Iim)) && Hxx(Iim) ~= 0
                        Step(1) = -Gx(Iim) ./ abs(Hxx(Iim));
                    end
                    if isfinite(Hyy(Iim)) && Hyy(Iim) ~= 0
                        Step(2) = -Gy(Iim) ./ abs(Hyy(Iim));
                    end
                end
            else
                Step = [0; 0];
            end
    
            Step(1) = sign(Step(1)) .* min(abs(Step(1)), MaxStep);
            Step(2) = sign(Step(2)) .* min(abs(Step(2)), MaxStep);
    
            if ~isfinite(Step(1)); Step(1) = 0; end
            if ~isfinite(Step(2)); Step(2) = 0; end
    
            StepX(Iim) = Step(1);
            StepY(Iim) = Step(2);
        end
    end

    StepX   = cast(StepX, OutClass);
    StepY   = cast(StepY, OutClass);
    AppFlux = cast(AppFlux, OutClass);
end


function [Cube, Std, PSF, DX, DY, VecXrel, VecYrel, SmallStep, MaxStep] = localCastToDouble( ...
    Cube, Std, PSF, DX, DY, VecXrel, VecYrel, SmallStep, MaxStep)
    % Cast to double for the chi2 finite differences of '1D'/'2D': in single
    % precision the rounding of chi2 is comparable to its change over
    % SmallStep (#1537).
    Cube      = double(Cube);
    Std       = double(Std);
    PSF       = double(PSF);
    DX        = double(DX);
    DY        = double(DY);
    VecXrel   = double(VecXrel);
    VecYrel   = double(VecYrel);
    SmallStep = double(SmallStep);
    MaxStep   = double(MaxStep);
end


function [StepX, StepY, AppFlux] = gradDescentPSF2DGN( ...
    Cube, Std, PSF, DX, DY, VecXrel, VecYrel, FitRadius2, SmallStep, MaxStep, ShiftMethod, UseMex, DXm, DYm)
    % Gauss-Newton step for the PSF at (DX,DY), fitting the pixels inside
    % the circle centred at (DXm,DYm).

    Nim = numel(DX);

    [~, Flux, ShiftedPSF] = internalCalcChi2( ...
        Cube, Std, PSF, DX, DY, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex, DXm, DYm);

    AppFlux = Flux(:).';

    SX = reshape(SmallStep(:), 1, 1, []);
    SY = SX;

    PSF_Xp = localShiftPSF(PSF, DX + SmallStep(:).', DY,                  ShiftMethod);
    PSF_Xm = localShiftPSF(PSF, DX - SmallStep(:).', DY,                  ShiftMethod);
    PSF_Yp = localShiftPSF(PSF, DX,                  DY + SmallStep(:).', ShiftMethod);
    PSF_Ym = localShiftPSF(PSF, DX,                  DY - SmallStep(:).', ShiftMethod);

    if UseMex
         % [StepXa, StepYa] = imUtil.sources.mex.obsolete.psfPhotCube_step2dgn_mex( ...
         %                        Cube, Std, ShiftedPSF, PSF_Xp, PSF_Xm, PSF_Yp, PSF_Ym, ...
         %                        SmallStep(:), SmallStep(:), Flux(:), DX(:), DY(:), VecXrel(:), VecYrel(:), ...
         %                        FitRadius2, MaxStep);
         % DX/DY of the mex are used only for the fit circle
         [StepX, StepY] = imUtil.sources.mex.psfPhotCube_step2dgn_mex( ...
                                Cube, Std, ShiftedPSF, PSF_Xp, PSF_Xm, PSF_Yp, PSF_Ym, ...
                                SmallStep(:), SmallStep(:), Flux(:), DXm(:), DYm(:), VecXrel(:), VecYrel(:), ...
                                FitRadius2, MaxStep);
    else

        dPdx = (PSF_Xp - PSF_Xm) ./ (2 .* SX);
        dPdy = (PSF_Yp - PSF_Ym) ./ (2 .* SY);
    
        [Ny, Nx, ~] = size(Cube);
        if isempty(FitRadius2)
            Flag = true(Ny, Nx, Nim);
        else
            MatX = reshape(VecXrel, 1, Nx, 1) - reshape(DXm, 1, 1, []);
            MatY = reshape(VecYrel, Ny, 1, 1) - reshape(DYm, 1, 1, []);
            MatR2 = MatX.^2 + MatY.^2;
            Flag = MatR2 < FitRadius2;
        end
    
        W = 1 ./ max(Std.^2, eps(class(Std)));
        if size(W,1)==1 && size(W,2)==1
            W = repmat(W, size(Cube,1), size(Cube,2), 1);
        end
        
        Flux3 = reshape(Flux, 1, 1, []);
        Resid = Cube - ShiftedPSF .* Flux3;
        
        Jx = Flux3 .* dPdx;
        Jy = Flux3 .* dPdy;
    
       
    
        StepX = zeros(1, Nim, 'like', Flux);
        StepY = zeros(1, Nim, 'like', Flux);
    
        for Iim = 1:Nim
            Wi  = W(:,:,Iim);
            Fi  = Flag(:,:,Iim);
    
            Ri  = Resid(:,:,Iim);
            Jxi = Jx(:,:,Iim);
            Jyi = Jy(:,:,Iim);
    
            Wi  = Wi(Fi);
            Ri  = Ri(Fi);
            Jxi = Jxi(Fi);
            Jyi = Jyi(Fi);
    
            Good = isfinite(Wi) & isfinite(Ri) & isfinite(Jxi) & isfinite(Jyi);
            Wi   = Wi(Good);
            Ri   = Ri(Good);
            Jxi  = Jxi(Good);
            Jyi  = Jyi(Good);
    
            if isempty(Wi)
                continue;
            end
    
            A11 = sum(Wi .* Jxi .* Jxi);
            A12 = sum(Wi .* Jxi .* Jyi);
            A22 = sum(Wi .* Jyi .* Jyi);
    
            B1  = sum(Wi .* Jxi .* Ri);
            B2  = sum(Wi .* Jyi .* Ri);
    
            A = [A11, A12; A12, A22];
            B = [B1; B2];
    
            if all(isfinite(A), 'all') && all(isfinite(B)) && rcond(A) > 1e-10
                Step = A \ B;
            else
                Step = [0; 0];
                if isfinite(A11) && A11 > 0
                    Step(1) = B1 ./ A11;
                end
                if isfinite(A22) && A22 > 0
                    Step(2) = B2 ./ A22;
                end
            end
    
            Step(1) = sign(Step(1)) .* min(abs(Step(1)), MaxStep);
            Step(2) = sign(Step(2)) .* min(abs(Step(2)), MaxStep);
    
            if ~isfinite(Step(1)); Step(1) = 0; end
            if ~isfinite(Step(2)); Step(2) = 0; end
    
            StepX(Iim) = Step(1);
            StepY(Iim) = Step(2);
        end
    end
end


function Step = localParabolaStep(Par, MaxStep)
    Curv = Par(3,:);
    Grad = Par(2,:);

    Step = zeros(size(Grad));

    Good = abs(Curv) > 0 & isfinite(Curv) & isfinite(Grad);
    Step(Good) = -Grad(Good) ./ (2 .* Curv(Good));

    BadMin = Good & (Curv < 0);
    Step(BadMin) = -Step(BadMin);

    Step(~isfinite(Step)) = 0;
    Step = sign(Step) .* min(abs(Step), MaxStep);
end


function [Chi2, Flux, ShiftedPSF, Dof, FluxErr] = internalCalcChi2( ...
    Cube, Std, PSF, DX, DY, VecXrel, VecYrel, FitRadius2, ShiftMethod, UseMex, DXm, DYm)
    % chi2 and flux of the PSF at (DX,DY); the fit circle is centred at
    % (DXm,DYm), which default to (DX,DY).

    if nargin < 12
        DXm = DX;
        DYm = DY;
    end

    [Ny, Nx, Nim] = size(Cube);

    ShiftedPSF = localShiftPSF(PSF, DX, DY, ShiftMethod);


    if UseMex
        % Tested old version - same results.
        %[Chi2a, Fluxa, Dofa, FluxErra] = imUtil.sources.mex.obsolete.psfPhotCube_chi2flux_mex( ...
        %                    Cube, Std, ShiftedPSF, DX, DY, VecXrel, VecYrel, FitRadius2);
        [Chi2, Flux, Dof, FluxErr] = imUtil.sources.mex.psfPhotCube_chi2flux_mex( ...
                            Cube, Std, ShiftedPSF, DXm, DYm, VecXrel, VecYrel, FitRadius2);
    else

        if isempty(FitRadius2)
            Flag = true(Ny, Nx, Nim);
        else
            MatX = reshape(VecXrel, 1, Nx, 1) - reshape(DXm, 1, 1, []);
            MatY = reshape(VecYrel, Ny, 1, 1) - reshape(DYm, 1, 1, []);
            MatR2 = MatX.^2 + MatY.^2;
            Flag  = MatR2 < FitRadius2;
        end
    
        W = 1 ./ max(Std.^2, eps(class(Std)));

        Num = sum(Flag .* W .* Cube .* ShiftedPSF, [1 2], 'omitnan');
        Den = sum(Flag .* W .* ShiftedPSF.^2,      [1 2], 'omitnan');

        Den = max(Den, eps(class(Den)));
        Flux = squeeze(Num ./ Den);

        Flux3 = reshape(Flux, 1, 1, []);
        Resid = Cube - ShiftedPSF .* Flux3;

        ResidStd = Flag .* Resid ./ Std;
        Chi2 = squeeze(sum(ResidStd.^2, [1 2], 'omitnan'));

        Dof = squeeze(sum(Flag, [1 2], 'omitnan') - 3);
        FluxErr = sqrt(1 ./ squeeze(Den));

        % A slice with zero finite Cube pixels within FitRadius (e.g. a
        % forced-photometry request landing entirely outside the image -
        % image2cutouts now NaN-pads out-of-bounds pixels, see issue
        % #1199) has Num's 'omitnan' sum silently return 0 for an
        % all-omitted sum, giving a spurious high-confidence Flux~0/
        % Chi2~0 instead of a flagged result. Match the mex path's
        % existing convention of NaN for no-valid-data.
        NoValidData = squeeze(sum(Flag & isfinite(Cube), [1 2])) == 0;
        if any(NoValidData)
            Flux(NoValidData)    = NaN;
            Chi2(NoValidData)    = NaN;
            FluxErr(NoValidData) = NaN;
        end
    end
end


function ShiftedPSF = localShiftPSF(PSF, DX, DY, ShiftMethod)
    if isempty(DX)
        ShiftedPSF = zeros([size(PSF), 0], 'like', PSF);
        return;
    end

    switch ShiftMethod
        case 1
            ShiftedPSF = imUtil.trans.mex.shift_lanczos3(PSF, DX, DY);
        case 2
            ShiftedPSF = imUtil.trans.shift_fft(PSF, DX, DY);
        otherwise
            error('Uknkonw  ShiftMethod option');
    end
end


function FWHM = localPsfFwhm(PSF, Nim)
    % Gaussian-equivalent FWHM [pix] from the second moments of each PSF
    % plane; returns a 1 x Nim row vector.
    P = double(PSF);
    [Ny, Nx, Np] = size(P);
    P = P ./ sum(P, [1 2]);
    X = reshape(1:Nx, 1, Nx);
    Y = reshape(1:Ny, Ny, 1);
    Mx = sum(P .* X, [1 2]);
    My = sum(P .* Y, [1 2]);
    Var = 0.5 .* (sum(P .* (X - Mx).^2, [1 2]) + sum(P .* (Y - My).^2, [1 2]));
    FWHM = 2.3548 .* sqrt(max(reshape(Var, 1, Np), 0));
    if Np == 1
        FWHM = repmat(FWHM, 1, Nim);
    end
end
