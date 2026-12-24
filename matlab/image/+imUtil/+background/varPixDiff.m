function Variance = varPixDiff(Cube, Args)
    % Robust noise variance of images from the differences of pixels.
    %   The variance of the difference of two pixels is twice the variance of
    %   the noise. Smooth light, such as the halo of a very bright star,
    %   nearly cancels in the difference, while a histogram of the pixels in a
    %   block takes its gradient for noise (issue #1579). The scatter of the
    %   differences is measured by the median absolute deviation, so that
    %   stars and bad pixels have little effect.
    % Input  : - An image, or a cube of images with the image index in the
    %            third dimension. NaN pixels are ignored.
    %          * ...,key,val,...
    %            'Lag' - Distance between the two pixels, along the second
    %                   dimension [pix]. It should be larger than the
    %                   correlation length of the noise (resampled images),
    %                   and small compared with the size of the halo.
    %                   Default is 5.
    % Output : - A column vector with the noise variance of each image. NaN
    %            if the image has no pair of valid pixels.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: imUtil.background.varPixDiff(randn(1000,1000).*3)

    arguments
        Cube
        Args.Lag(1,1) double {mustBePositive, mustBeInteger}  = 5;
    end

    Nim      = size(Cube,3);
    Variance = nan(Nim,1, 'like',Cube);
    for Iim=1:Nim
        % differences of pixels, only where both are valid
        Diff = Cube(:, 1+Args.Lag:end, Iim) - Cube(:, 1:end-Args.Lag, Iim);
        Diff = Diff(isfinite(Diff));

        % robust variance of the differences (1.4826: MAD to sigma), half of it per pixel
        if ~isempty(Diff)
            Variance(Iim) = (1.4826.*median(abs(Diff - median(Diff)))).^2./2;
        end
    end
end
