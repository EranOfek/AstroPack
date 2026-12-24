function [Factor, FracUsed] = psfNoiseFactor(Image, Var, PSF, XY, SN, Args)
    % Ratio of the real noise of a PSF flux to the noise assumed from the variance map.
    %   The noise of a PSF flux is usually calculated from the variance of the
    %   pixels, as if the pixels were independent. In resampled and coadded
    %   images the noise is correlated between the pixels, and the real noise
    %   of the flux is larger (issues #1430, #1578).
    %   Here a PSF flux, with the background of a ring, is measured at every
    %   pixel. Its scatter in the pixels without sources, in units of the
    %   assumed noise, is the ratio.
    %   The mask of the sources depends on the ratio: a source with an S/N
    %   below LimitSN times the ratio may be a noise peak and is not masked.
    %   The ratio is therefore found by iterations.
    % Input  : - An image (a 2-D matrix), from which the bright sources may
    %            already be subtracted. The sources of about LimitSN have to
    %            be still in it. NaN pixels are ignored.
    %          - The variance of the pixels: a matrix of the same size or a
    %            scalar.
    %          - The PSF stamp.
    %          - A two-column matrix of the [X, Y] positions of the sources.
    %          - A vector of the S/N of the sources, with the assumed noise.
    %          * ...,key,val,...
    %            'LimitSN' - The S/N, with the real noise, above which a
    %                   source is masked. Default is 4.
    %            'FitRadius' - Radius of the PSF photometry [pix].
    %                   Default is 3.
    %            'Annulus' - Inner and outer radii of the background ring
    %                   [pix]. Default is [10 12].
    %            'MaskRadius' - Radius of the mask around a source [pix].
    %                   Default is 3.
    %            'BrightSN' - S/N above which the masks are larger, because
    %                   of the residuals of the subtraction.
    %                   Default is [100 1000].
    %            'BrightRadius' - The radii of these masks [pix].
    %                   Default is [12 30].
    %            'EdgeDist' - Width of the ignored edge of the image [pix].
    %                   Default is 30.
    %            'MinPix' - Minimal number of pixels without sources.
    %                   Default is 1000.
    %            'MaxIter' - Maximal number of iterations. Default is 10.
    % Output : - The ratio of the real to the assumed noise. NaN if there are
    %            less than MinPix pixels without sources.
    %          - The fraction of the pixels used in the last iteration.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: PSF = imUtil.kernel2.gauss([1.5 1.5 0], [25 25]);
    %          imUtil.sources.psfNoiseFactor(randn(1000,1000), 1, PSF, zeros(0,2), [])

    arguments
        Image
        Var
        PSF
        XY
        SN
        Args.LimitSN(1,1) double   = 4;
        Args.FitRadius(1,1) double = 3;
        Args.Annulus(1,2) double   = [10 12];
        Args.MaskRadius(1,1) double = 3;
        Args.BrightSN double       = [100 1000];
        Args.BrightRadius double   = [12 30];
        Args.EdgeDist(1,1) double  = 30;
        Args.MinPix(1,1) double    = 1000;
        Args.MaxIter(1,1) double   = 10;
    end

    % weights of the PSF flux, and the ring of its background
    PSF    = double(PSF)./sum(double(PSF(:)));
    Weight = PSF.*(stampRadius(size(PSF))<=Args.FitRadius);
    Weight = Weight./sum(Weight(:).^2);
    RingR  = stampRadius((2.*ceil(Args.Annulus(2))+1).*[1 1]);
    Ring   = double(RingR>=Args.Annulus(1) & RingR<=Args.Annulus(2));
    Ring   = Ring./sum(Ring(:));

    % the flux at every pixel, in units of the assumed noise
    Image      = double(Image);
    Bad        = ~isfinite(Image);
    Image(Bad) = 0;
    Flux       = conv2(Image, rot90(Weight,2), 'same') - sum(Weight(:)).*conv2(Image, Ring, 'same');
    Flux       = Flux./sqrt(double(Var).*sum(Weight(:).^2));

    % pixels which are never used: the edge, near bad pixels, and around bright sources
    Edge   = true(size(Image));
    Edge(1+Args.EdgeDist:end-Args.EdgeDist, 1+Args.EdgeDist:end-Args.EdgeDist) = false;
    Unused = Edge | ~isfinite(Flux) | conv2(double(Bad), ones(size(Ring)), 'same')>0.5;
    for Ib=1:numel(Args.BrightSN)
        Unused = Unused | sourceMask(XY(SN>Args.BrightSN(Ib),:), Args.BrightRadius(Ib), size(Image));
    end

    % the scatter in the pixels without sources; the lower side, as faint stars only add flux
    Factor   = 1;
    FracUsed = 0;
    Iter     = 0;
    IsDone   = false;
    while ~IsDone && Iter<Args.MaxIter
        Iter   = Iter + 1;
        IsFree = ~Unused & ~sourceMask(XY(SN>=Args.LimitSN.*Factor,:), Args.MaskRadius, size(Image));
        Last   = Factor;
        if nnz(IsFree)<Args.MinPix
            Factor = NaN;
        else
            Quant  = quantile(Flux(IsFree), [0.1587 0.5]);
            Factor = Quant(2) - Quant(1);
        end
        FracUsed = mean(IsFree(:));
        IsDone   = ~(abs(Factor-Last)>0.005);
    end
end

function R = stampRadius(Size)
    % Distance of the pixels of a stamp from its center
    % Input  : - The size of the stamp [Ny, Nx].
    % Output : - A matrix of the distances [pix].
    [X, Y] = meshgrid((1:Size(2)) - (Size(2)+1)./2, (1:Size(1)) - (Size(1)+1)./2);
    R      = hypot(X, Y);
end

function Mask = sourceMask(XY, Radius, Size)
    % Circles around positions
    % Input  : - A two-column matrix of positions [X, Y].
    %          - The radius of the circles [pix].
    %          - The size of the image [Ny, Nx].
    % Output : - A logical matrix, true inside the circles.
    X    = round(XY(:,1));
    Y    = round(XY(:,2));
    IsIn = X>=1 & X<=Size(2) & Y>=1 & Y<=Size(1);
    Mask = zeros(Size);
    Mask(sub2ind(Size, Y(IsIn), X(IsIn))) = 1;
    Mask = conv2(Mask, double(stampRadius((2.*ceil(Radius)+1).*[1 1])<=Radius), 'same')>0.5;
end
