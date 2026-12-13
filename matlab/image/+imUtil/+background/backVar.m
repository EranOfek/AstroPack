function [Back, Var, BackSmall, VarSmall, FitInfo] = backVar(Image, Args)
    % Estimate the background and variance (image or scalar) of an image
    %   See also: imUtil.background.backVarScalar
    % Input  : - A 2D image.
    %          * ...,key,val,...
    %            'Method' - A method for Back & Var calculation.
    %                   This can be a cell array of two elements
    %                   for the Back and Var methods or a single element
    %                   for a method that calculates them together (e.g.,
    %                   modeVar_Hist).
    %                   The methods may be function handles, or string of
    %                   pre defined methods.
    %                   For predefined method see:
    %                   imUtil.background.backgroundOption
    %                   Examples:
    %                   @imUtil.background.modeVar_LogHist | @imUtil.background.modeVar_Hist - will use a single function to
    %                           calculate both Back and Var.
    %                   {@median, 'poiss'} | {@median, 'rvar_mex'} | ...
    %                   Default is @imUtil.background.modeVar_Hist
    %            'MethodArgs' - A cell array of additional arguments to pass to:
    %                   imUtil.background.backgroundOption
    %                   Default is {}.
    %            'RN2' - Readout noise ^2 (required by 'poiss').
    %                   Note thta modeVar_LogHist has its own RN2 argument.
    %                   Default is 12.
    %            'Dilute' - Dilute the array by this factor. If empty, do
    %                   not dilute. Note some functions (e.g., @modeVar_LogHist)
    %                   has internal dilution arguments. Default is {}.
    %            --- Blocks and full image ---
    %            'Block' - If empty, calculate the global back/var of the
    %                   image. Alternatively, a [X, Y] (scalar will be
    %                   extended to two elements array) of the partitioning     
    %                   block size. The back/var will be calculated in each
    %                   block. Default is [].
    %            'Overlap' - Approximate Overlap between blocks.
    %                   Default is [32 32].
    %            'CCDSEC' - A four columns matrix of CCDSEC representing
    %                   predefined blocks. This can be prepared by:
    %                   imUtil.cut.subimage_grid
    %                   If given, this will override the 'Block' argument.
    %                   If [], will be calculated using:
    %                   imUtil.cut.subimage_grid
    %                   Default is [].
    %            'ExtendFull' - A logical indicating if to extend the
    %                   scalar or matrix of back/var in sub images into a
    %                   full size image.
    %                   This is done using: imUtil.image.sparse2full
    %                   Default is true.
    %            'ExtrapMethod' - How sparse2full extends the block values
    %                   from the outermost block centers to the image edges:
    %                   'nearest' - repeat the edge blocks (flat near the
    %                           edges); 'linear' - extrapolate the gradient
    %                           between the last two blocks. With 'linear',
    %                           the variance image is floored at the lowest
    %                           block variance.
    %                   Default is 'nearest'.
    %            'Fit' - How the background is built from the block values:
    %                   'none' - interpolate the block values (sparse2full);
    %                   'bilinear' - fit B = a + b*X + c*Y + d*X*Y to the
    %                           block values and use the fitted surface. Before
    %                           the fit, the blocks whose sigma (sqrt of the
    %                           block variance) is above the median block sigma
    %                           by more than 'FitNsigma' robust spreads
    %                           (1.4826*MAD) are removed (e.g., blocks raised by
    %                           the halo of a bright star). The surface is too
    %                           stiff to follow a halo, so the halo is not
    %                           subtracted with the sky (issue #1513), but it
    %                           does not follow background variations smaller
    %                           than the image either. The variance is not
    %                           fitted. Not used with a scalar background
    %                           (empty 'Block' and 'CCDSEC').
    %                   Default is 'none'.
    %            'FitNsigma' - The block sigma rejection threshold of the
    %                   'bilinear' fit [robust spreads]. Default is 3.
    %            'FitMinBlocks' - The minimum number of blocks for the
    %                   'bilinear' fit. Blocks are not removed if fewer
    %                   would remain, and with fewer valid blocks the block
    %                   values are interpolated as with 'none'.
    %                   Default is 6.
    %
    % Output : - A background image (or scalar).
    %          - A variance image (or scalar)
    %          - The small background image - the background evaluated in
    %            each block. With 'Fit','bilinear', the fitted surface at
    %            the block centers.
    %          - The small variance image - the variance evaluated in
    %            each block.
    %          - A structure with the 'bilinear' fit information:
    %            .Nblock - number of blocks fitted (0 if not fitted).
    %            .Nrej - number of blocks removed before the fit.
    %            .Par - [a b c d], with X and Y in units of the image half
    %                   size, measured from the image center.
    %            .RMS - rms of the fitted blocks around the surface.
    % Author : Eran Ofek (2025 Oct) 
    % Example: R=poissrnd(ones(1726,1726).*100);
    %          [B,V]=imUtil.background.backVar(R);
    %          [B,V]=imUtil.background.backVar(R, 'Method',@imUtil.background.modeVar_LogHist, 'MethodArgs',{{'MinVal',50,'MaxVal',5000}});
    %          [B,V]=imUtil.background.backVar(R, 'Method', {@median, 'rvar_mex'});
    %          [B,V]=imUtil.background.backVar(R, 'Method', {'quantile', @var}, 'MethodArgs',{{0.4},{}});
    %          [B,V]=imUtil.background.backVar(R, 'Method', {@median, 'poiss'}, 'RN2',3.^2); % poisson noise + RN^2
    %          
    %          [B,V]=imUtil.background.backVar(R, 'Method', {@median, 'rvar_mex'}, 'ExtendFull',false); % scalar output
    %          [B,V]=imUtil.background.backVar(R, 'Method',@imUtil.background.modeVar_LogHist, 'Block',[256 256], 'ExtendFull',false); % small matrix output
    %          [B,V]=imUtil.background.backVar(R, 'Method',@imUtil.background.modeVar_LogHist, 'Block',[256 256]); % full matrix output
    %          [B,V,~,~,FitInfo]=imUtil.background.backVar(R, 'Block',[256 256], 'Fit','bilinear'); % bilinear surface

    arguments
        Image

        Args.Method     = @imUtil.background.modeVar_LogHist; %{@median,@poiss}; %or @modeVar_Hist; or string of predefined...
        Args.MethodArgs = {{},{}};
        Args.RN2        = 12;  % RN^2 - required by 'poiss'.
        Args.Dilute     = [];   % be careful of double diluting

        Args.Block      = [];   % [X, Y]
        Args.Overlap    = [32 32];
        Args.CCDSEC     = [];  % predefined CCDSEC for blocks, override Block

        Args.ExtendFull = true;
        Args.ExtrapMethod = 'nearest';  % 'nearest' | 'linear'

        Args.Fit          = 'none';     % 'none' | 'bilinear'
        Args.FitNsigma    = 3;
        Args.FitMinBlocks = 6;
    end

    FitInfo = struct('Nblock',0, 'Nrej',0, 'Par',nan(1,4), 'RMS',NaN);

    ImageFieldName = 'Im';

    if isscalar(Args.Block)
        Args.Block = [Args.Block, Args.Block];
    end

    if isempty(Args.Block) && isempty(Args.CCDSEC)
        [BackSmall, VarSmall] = imUtil.background.backVarScalar(Image, 'Method', Args.Method, 'MethodArgs',Args.MethodArgs, 'RN2',Args.RN2, 'Dilute',Args.Dilute);
        Size            = size(Image);
        BackSmall       = cast(BackSmall, 'like',Image);
        VarSmall        = cast(VarSmall, 'like',Image);
        %CCDSEC          = [1 Size(2) 1 Size(1)];
        %Center          = fliplr(Size).*0.5;
        %NooverlapCCDSEC = CCDSEC;
        %Nxy             = [1 1];

        if Args.ExtendFull
            Back = repmat(BackSmall, Size);
            Var  = repmat(VarSmall, Size);
        else
            Back = BackSmall;
            Var  = VarSamll;
        end
    else
        % potentially non-scalar output
        [SubImage,CCDSEC,Center,NooverlapCCDSEC,NewNoOverlap,Nxy] = imUtil.cut.partition_subimage(Image, Args.CCDSEC,...
                                                                                                  'Output','cell',...
                                                                                                  'SubSizeXY',Args.Block,...
                                                                                                  'Nxy',[],...
                                                                                                  'OverlapXY',Args.Overlap,...
                                                                                                  'FieldName',ImageFieldName);
        % go over images and calc background
        Nsub = numel(SubImage);
        BackSmall = nan(Nsub,1, 'like',Image);
        VarSmall  = nan(Nsub,1, 'like',Image);
        for Isub=1:1:Nsub
            [BackSmall(Isub), VarSmall(Isub)] = imUtil.background.backVarScalar(SubImage{Isub}, 'Method', Args.Method, 'MethodArgs',Args.MethodArgs, 'RN2',Args.RN2, 'Dilute',Args.Dilute);
        end
   
        % reshape
        BackSmall = reshape(BackSmall, fliplr(Nxy));
        VarSmall  = reshape(VarSmall, fliplr(Nxy));
    

        VecY   = floor(Center(1:Nxy(2),2));
        VecX   = floor(Center(1:Nxy(2):end,1));

        if strcmpi(Args.Fit, 'bilinear')
            % a + b*X + c*Y + d*X*Y fitted to the block values, after removing
            % the blocks with an extreme sigma (e.g., a bright star halo)
            SizeIm = size(Image);
            NormX  = @(X) (X - (SizeIm(2) + 1).*0.5)./(SizeIm(2).*0.5);
            NormY  = @(Y) (Y - (SizeIm(1) + 1).*0.5)./(SizeIm(1).*0.5);
            [MatX, MatY] = meshgrid(NormX(VecX), NormY(VecY));
            H      = [ones(numel(MatX),1), MatX(:), MatY(:), MatX(:).*MatY(:)];
            MinBlocks = max(Args.FitMinBlocks, 4);
            Use    = isfinite(BackSmall(:));
            if nnz(Use)>=MinBlocks
                Sig    = sqrt(double(VarSmall(:)));
                Valid  = Use & isfinite(Sig);
                MedSig = median(Sig(Valid));
                Spread = 1.4826.*median(abs(Sig(Valid) - MedSig));
                Rej    = Valid & Sig>(MedSig + Args.FitNsigma.*Spread);
                if Spread>0 && nnz(Use & ~Rej)>=MinBlocks
                    Use          = Use & ~Rej;
                    FitInfo.Nrej = nnz(Rej);
                end
                Par            = H(Use,:) \ double(BackSmall(Use));
                FitInfo.Nblock = nnz(Use);
                FitInfo.Par    = Par.';
                FitInfo.RMS    = std(double(BackSmall(Use)) - H(Use,:)*Par);
                BackSmall      = cast(reshape(H*Par, size(BackSmall)), 'like',BackSmall);
            end
        end

        % do not interpolate/extrapolate sparse back/var to full image
        if Args.ExtendFull
            if FitInfo.Nblock>0
                [MatX, MatY] = meshgrid(NormX(1:SizeIm(2)), NormY(1:SizeIm(1)));
                Back = cast(Par(1) + Par(2).*MatX + Par(3).*MatY + Par(4).*MatX.*MatY, 'like',Image);
            else
                Back = imUtil.image.sparse2full(BackSmall, VecX, VecY, size(Image), 'Smooth',false, 'ExtrapMethod',Args.ExtrapMethod);
            end
            Var    = imUtil.image.sparse2full(VarSmall, VecX, VecY, size(Image),  'Smooth',false, 'ExtrapMethod',Args.ExtrapMethod);
            if strcmpi(Args.ExtrapMethod,'linear')
                % a noisy edge block can drive the extrapolated variance
                % toward zero or below
                MinVar = min(VarSmall,[],'all');
                Var(Var<MinVar) = MinVar;
            end
        else
            Back   = BackSmall;
            Var    = VarSmall;
        end
    end

end
