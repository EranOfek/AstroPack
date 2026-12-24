function [AI, Result] = limmag(AI, Args)
    % Calculate limiting magnitude from catalog magnitude and S/N.
    %
    % The function estimates the limiting magnitude by fitting a linear
    % relation between magnitude and log10(S/N):
    %
    %   Mag = a.*log10(SN) + b
    %
    % using sources with:
    %
    %   Args.MinSN < SN < Args.MaxSN
    %
    % The limiting magnitude is then evaluated at Args.LimSN.
    % The result is written to the AstroImage header using Args.KeyLimMag.
    %
    % Input  : - AI, an AstroImage object or array of AstroImage objects.
    %          * ...,key,val,...
    %            'ColMag' - Catalog column name containing the magnitude.
    %                   Default is 'MAG_PSF'.
    %            'ColSN' - Catalog column name containing the signal-to-noise
    %                   ratio.
    %                   Default is 'SN'.
    %            'Plot' - Logical indicating whether to plot S/N versus
    %                   magnitude.
    %                   Default is false.
    %            'MaxSN' - Maximum S/N to use in the fit.
    %                   Default is 50.
    %            'MinSN' - Minimum S/N to use in the fit.
    %                   Default is 4.
    %            'LimSN' - S/N value at which to evaluate the limiting
    %                   magnitude.
    %                   Default is 5.
    %            'KeySNFactor' - Header keyword with the ratio of the real to
    %                   the assumed noise of a PSF flux (SNFACTOR, written by
    %                   imProc.sources.multiIterExtractor). If given, the
    %                   limiting magnitude is evaluated at LimSN times this
    %                   ratio, i.e. at a real S/N of LimSN: in images with
    %                   correlated noise (references) the S/N in the catalog
    %                   is too high (issue #1578). If the keyword is not in
    %                   the header, the ratio is 1.
    %                   Default is '' (do not correct).
    %            'MinNsrc' - Minimum number of sources in the S/N window
    %                   required for the fit. If the number of sources is
    %                   smaller, then the limiting magnitude is set to NaN
    %                   (written to the header as an undefined value).
    %                   Default is 10.
    %            'KeyLimMag' - Header keyword in which to store the limiting
    %                   magnitude. If empty, the header is not updated.
    %                   The keyword is written also when the limiting
    %                   magnitude can not be estimated (e.g., an empty
    %                   catalog), in which case its value is NaN.
    %                   Default is 'LIMMAG'.
    %            'KeyLimMagErr' - Header keyword in which to store the
    %                   limiting magnitude uncertainty.
    % Output : - AI, AstroImage object with updated header keyword containing
    %                   the limiting magnitude.
    %          - Result, structure array with one element per AstroImage.
    %                   Fields:
    %                   .LimMag  - Estimated limiting magnitude, or NaN if
    %                              less than Args.MinNsrc sources are available.
    %                   .LimMagErr - Limiting magnitude uncertainty (see
    %                              'KeyLimMagErr'), or NaN.
    %                   .Par     - Best-fit polynomial parameters, as returned
    %                              by polyfit.
    %                   .Nsrc    - Number of sources used in the fit.
    %                   .Flag    - Logical vector of sources used in the fit.
    % Author : Eran Ofek (2026 Jun)
    % Example: [AI,Res] = imProc.calib.limmag(AI);
    %          [AI,Res] = imProc.calib.limmag(AI, 'ColMag','MAG_APER', 'LimSN',5);

    arguments
        AI
        Args.ColMag        = 'MAG_PSF';
        Args.ColSN         = 'SN';
        Args.Plot          = false;

        Args.MaxSN         = 50;
        Args.MinSN         = 4;
        Args.LimSN         = 5;
        Args.KeySNFactor   = '';   % header keyword of the real / assumed noise, '' - do not correct (issue #1578)
        Args.MinNsrc       = 10;

        Args.KeyLimMag     = 'LIMMAG';
        Args.KeyLimMagErr  = 'LIMMAGER';
    end

    Nai = numel(AI);

    if nargout > 1
        Result = struct( ...
            'LimMag',    cell(size(AI)), ...
            'LimMagErr', cell(size(AI)), ...
            'Par',       cell(size(AI)), ...
            'Nsrc',      cell(size(AI)), ...
            'Flag',      cell(size(AI)));
    end

    for Iai = 1:1:Nai
        Data = AI(Iai).CatData.getColMulti({Args.ColMag, Args.ColSN});

        Mag = Data(:,1);
        SN  = Data(:,2);

        % the S/N of the catalog that corresponds to a real S/N of LimSN (issue #1578)
        LimSN = Args.LimSN;
        if ~isempty(Args.KeySNFactor)
            SNFactor = AI(Iai).HeaderData.getVal(Args.KeySNFactor);
            if isnumeric(SNFactor) && isscalar(SNFactor) && isfinite(SNFactor) && SNFactor>0
                LimSN = LimSN.*SNFactor;
            end
        end

        Flag = isfinite(Mag) & isfinite(SN) & ...
               SN > Args.MinSN & SN < Args.MaxSN;

        if sum(Flag) < Args.MinNsrc
            % too few sources for a meaningful fit (e.g., an empty catalog):
            % polyfit returns [0 0] for empty input, so guard it explicitly
            Par       = [NaN NaN];
            LimMag    = NaN;
            LimMagErr = NaN;
        else
            [Par,S] = polyfit(log10(SN(Flag)), Mag(Flag), 1);
            LimMag = polyval(Par, log10(LimSN));
            % RMS scatter of the sources around the fitted line:
            % sqrt(sum(Resid.^2)/dof), with dof = Nsrc-2.
            % (issue #1232).
            LimMagErr = sqrt(S.normr.^2 ./ S.df);
        end

        if Args.Plot
            semilogy(Mag, SN, '.');
            hold on;
            semilogy(Mag(Flag), SN(Flag), '.');
            xlabel(Args.ColMag);
            ylabel(Args.ColSN);
        end

        % Update header
        if ~isempty(Args.KeyLimMag)
            AI(Iai).HeaderData.replaceVal(Args.KeyLimMag, LimMag);
        end
        if ~isempty(Args.KeyLimMagErr)
            AI(Iai).HeaderData.replaceVal(Args.KeyLimMagErr, LimMagErr);
        end

        if nargout > 1
            Result(Iai).LimMag    = LimMag;
            Result(Iai).LimMagErr = LimMagErr;
            Result(Iai).Par       = Par;
            Result(Iai).Nsrc      = sum(Flag);
            Result(Iai).Flag      = Flag;
        end
    end
end