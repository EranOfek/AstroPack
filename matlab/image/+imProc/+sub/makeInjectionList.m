function [InjCat, Info] = makeInjectionList(AD, PairInfo, Args)
    % Make the list of artificial point sources to inject into the New image of each (New, Ref) pair.
    %   The positions and the brightness of the sources, for
    %   imProc.sub.injectSources; nothing is injected here.
    %   Positions: uniform random sub-pixel positions in the part of the
    %   New owned by the pair (the whole New with one reference, see
    %   imProc.sub.makeDiffPairs), at least 'EdgeDist' pixels from the
    %   image edge, on pixels covered by the registered Ref. With
    %   'Placement','clean' a source is also not placed on a pixel with one
    %   of the 'BadBits' in the New mask or one of the 'RefBadBits' in the
    %   registered Ref mask (within 'BadRadius' pixels), within
    %   'MinSepFWHM' FWHM of a source of the
    %   New catalog, or of another injected source; with
    %   'Placement','random' only the edge, overlap and owned part tests
    %   are made.
    %   Brightness, uniform within a range ('Brightness'):
    %   'mag' - the magnitude, in 'MagRange' relative to the New limiting
    %       magnitude ('KeyLimMag'); the flux in the New image units from
    %       the zero point of the pair (AD.ZpN, as used for Fn).
    %   'snr' - the predicted S/N, in 'SNRRange'; the flux from the PSF
    %       and the variance of the New at the position.
    %   The predicted S/N is that of PSF photometry on the New alone,
    %   background limited: Flux * sqrt(sum(P.^2) / Var), with P the New
    %   PSF normalized to unit sum and Var the New variance at the position
    %   (the Var image, else AD.VarN).
    % Input  : - An AstroDiff (e.g., AstroZOGY) object array, after the
    %            registration (imProc.sub.registerPairs).
    %          - The PairInfo table of imProc.sub.makeDiffPairs and
    %            registerPairs (columns iAD, and OwnedBlocks, OwnerStep,
    %            OwnedFrac if several references per New). If empty, each
    %            pair owns its whole New. Default is table().
    %          * ...,key,val,...
    %            'Nsrc' - Number of sources per New image (a pair owning a
    %                   part of the New gets the same fraction of it).
    %                   Default is 50.
    %            'Brightness' - 'mag' | 'snr' (see above). Default is 'mag'.
    %            'MagRange' - [Min Max] of the magnitude relative to the
    %                   limiting magnitude. Default is [-3 0.5].
    %            'SNRRange' - [Min Max] of the predicted S/N.
    %                   Default is [3 30].
    %            'Placement' - 'clean' | 'random' (see above).
    %                   Default is 'clean'.
    %            'EdgeDist' - Minimum distance from the image edge [pix].
    %                   If empty, twice the PSF stamp half size.
    %                   Default is [].
    %            'BadBits' - With 'clean', the New mask bits to avoid.
    %                   Default is {'NaN','Interpolated','NearEdge','Hole',
    %                   'Negative','Saturated','DarkHighVal','CR_DeltaHT'}.
    %            'RefBadBits' - With 'clean', the registered Ref mask bits
    %                   to avoid. Not the soft bits 'DarkHighVal' and
    %                   'CR_DeltaHT': in a deep reference they are set on
    %                   most pixels (one epoch with the bit is enough), and
    %                   the transient filters read them from the New only.
    %                   Default is {'NaN','Interpolated','NearEdge','Hole',
    %                   'Negative','Saturated'}.
    %            'BadRadius' - With 'clean', the radius [pix] of the box
    %                   around the position in which no 'BadBits' pixel is
    %                   allowed. Default is 3.
    %            'MinSepFWHM' - With 'clean', the minimum distance from a
    %                   New catalog source or another injected source
    %                   [FWHM]. Default is 3.
    %            'NoOverlapBit' - The Ref mask bit marking the pixels
    %                   outside the registered Ref. Default is 'NaN'.
    %            'KeyLimMag' - The New limiting magnitude keyword, or a
    %                   number. Default is 'LIMMAG'.
    %            'MaxTrials' - Number of random positions drawn per
    %                   requested source. Default is 50.
    %            'Seed' - The random number seed (a local stream is used;
    %                   the global one is not changed). If empty, shuffled.
    %                   Default is [].
    % Output : - InjCat: a table with one row per source:
    %            .iAD - Index of the pair in the AstroDiff array.
    %            .X, .Y - Position in the New (registered) image [pix].
    %            .RA, .Dec - [deg].
    %            .Flux - Total flux [New image units].
    %            .Mag - Magnitude (from the pair zero point).
    %            .PredSNR - Predicted S/N (see above).
    %            .ZP, .LimMag, .FWHM - Of the New [mag, mag, pix].
    %          - Info: a structure of arrays, one element per pair:
    %            .NRequested - Number of sources requested.
    %            .NPlaced - Number of sources placed (fewer if the free
    %                   area is too small).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [AD, PairInfo] = imProc.sub.registerPairs(AD, PairInfo);
    %          InjCat = imProc.sub.makeInjectionList(AD, PairInfo, 'Nsrc',100, 'Brightness','snr', 'SNRRange',[3 20]);

    arguments
        AD
        PairInfo table                 = table();
        Args.Nsrc                      = 50;
        Args.Brightness                = 'mag';
        Args.MagRange                  = [-3 0.5];
        Args.SNRRange                  = [3 30];
        Args.Placement                 = 'clean';
        Args.EdgeDist                  = [];
        Args.BadBits                   = {'NaN','Interpolated','NearEdge','Hole','Negative','Saturated','DarkHighVal','CR_DeltaHT'};
        Args.RefBadBits                = {'NaN','Interpolated','NearEdge','Hole','Negative','Saturated'};
        Args.BadRadius                 = 3;
        Args.MinSepFWHM                = 3;
        Args.NoOverlapBit              = 'NaN';
        Args.KeyLimMag                 = 'LIMMAG';
        Args.MaxTrials                 = 50;
        Args.Seed                      = [];
    end

    if isempty(Args.Seed)
        Stream = RandStream('mt19937ar', 'Seed','shuffle');
    else
        Stream = RandStream('mt19937ar', 'Seed',Args.Seed);
    end
    Clean = strcmpi(Args.Placement, 'clean');
    if ~Clean && ~strcmpi(Args.Placement, 'random')
        error('makeInjectionList:Placement', 'Unknown Placement %s', Args.Placement);
    end
    UseOwned = ~isempty(PairInfo) && ismember('OwnedBlocks', PairInfo.Properties.VariableNames);

    Nad = numel(AD);
    Info.NRequested = zeros(Nad,1);
    Info.NPlaced    = zeros(Nad,1);
    Cats = cell(Nad,1);
    for Iad=1:1:Nad
        New = AD(Iad).New;
        [Ny, Nx] = New.sizeImage;
        P = New.PSFData.getPSF;
        P = P ./ sum(P, 'all');
        FWHM = New.PSFData.fwhm;
        if isempty(Args.EdgeDist)
            EdgeDist = 2 .* ceil(max(size(P))/2);
        else
            EdgeDist = Args.EdgeDist;
        end

        % the owned part
        Blocks = [];
        Frac   = 1;
        if UseOwned
            Ipair = find(PairInfo.iAD==Iad, 1);
            if ~isempty(PairInfo.OwnedBlocks{Ipair})
                Blocks = PairInfo.OwnedBlocks{Ipair};
                Step   = PairInfo.OwnerStep(Ipair);
                Frac   = PairInfo.OwnedFrac(Ipair);
            end
        end
        Nreq = round(Args.Nsrc .* Frac);
        Info.NRequested(Iad) = Nreq;

        % the pixels to avoid
        Avoid = AD(Iad).Ref.MaskData.findBit(Args.NoOverlapBit);
        if Clean
            Bad = New.MaskData.findBit(Args.BadBits, 'Method','any') | AD(Iad).Ref.MaskData.findBit(Args.RefBadBits, 'Method','any');
            Bad = imdilate(Bad, true(2*Args.BadRadius+1));
            Avoid = Avoid | Bad;
            if ~New.isemptyCatalog
                [XS, YS] = New.CatData.getXY;
                XYAvoid = [XS(:) YS(:)];
            else
                XYAvoid = zeros(0,2);
            end
        end

        % draw random positions and keep the allowed ones
        Ntry = Nreq .* Args.MaxTrials;
        X = EdgeDist + (Nx - 2.*EdgeDist) .* rand(Stream, Ntry, 1);
        Y = EdgeDist + (Ny - 2.*EdgeDist) .* rand(Stream, Ntry, 1);
        Ok = ~Avoid(sub2ind([Ny Nx], round(Y), round(X)));
        if ~isempty(Blocks)
            IX = min(max(ceil(X./Step), 1), size(Blocks,2));
            IY = min(max(ceil(Y./Step), 1), size(Blocks,1));
            Ok = Ok & Blocks(sub2ind(size(Blocks), IY, IX));
        end
        X = X(Ok);
        Y = Y(Ok);
        if Clean && ~isempty(X)
            MinSep2 = (Args.MinSepFWHM .* FWHM).^2;
            if ~isempty(XYAvoid)
                Far = true(numel(X),1);
                for Is=1:1:size(XYAvoid,1)
                    Far = Far & ((X-XYAvoid(Is,1)).^2 + (Y-XYAvoid(Is,2)).^2 > MinSep2);
                end
                X = X(Far);
                Y = Y(Far);
            end
            % the injected sources apart from each other, in the drawn order
            Keep = false(numel(X),1);
            Nkeep = 0;
            for Is=1:1:numel(X)
                if Nkeep < Nreq && all((X(Keep)-X(Is)).^2 + (Y(Keep)-Y(Is)).^2 > MinSep2)
                    Keep(Is) = true;
                    Nkeep = Nkeep + 1;
                end
            end
            X = X(Keep);
            Y = Y(Keep);
        end
        N = min(Nreq, numel(X));
        X = X(1:N);
        Y = Y(1:N);
        Info.NPlaced(Iad) = N;

        % the brightness
        ZP = AD(Iad).ZpN;
        if isnumeric(Args.KeyLimMag)
            LimMag = Args.KeyLimMag;
        else
            LimMag = New.HeaderData.getVal(Args.KeyLimMag);
        end
        if ~New.isemptyImage && ~isempty(New.Var) && isequal(size(New.Var), [Ny Nx])
            Var = New.Var(sub2ind([Ny Nx], round(Y), round(X)));
        else
            Var = repmat(median(AD(Iad).VarN, 'all', 'omitnan'), N, 1);
        end
        SNR1 = sqrt(sum(P.^2, 'all') ./ Var);    % S/N per unit flux
        U = rand(Stream, N, 1);
        switch lower(Args.Brightness)
            case 'mag'
                Mag  = LimMag + Args.MagRange(1) + (Args.MagRange(2)-Args.MagRange(1)) .* U;
                Flux = 10.^(0.4.*(ZP - Mag));
            case 'snr'
                PredSNR = Args.SNRRange(1) + (Args.SNRRange(2)-Args.SNRRange(1)) .* U;
                Flux = PredSNR ./ SNR1;
                Mag  = ZP - 2.5.*log10(Flux);
            otherwise
                error('makeInjectionList:Brightness', 'Unknown Brightness %s', Args.Brightness);
        end
        PredSNR = Flux .* SNR1;

        if N>0
            [RA, Dec] = New.WCS.xy2sky(X, Y, 'OutUnits','deg');
        else
            RA  = zeros(0,1);
            Dec = zeros(0,1);
        end
        Cats{Iad} = table(repmat(Iad,N,1), X, Y, RA(:), Dec(:), Flux, Mag, PredSNR, ...
                          repmat(ZP,N,1), repmat(LimMag,N,1), repmat(FWHM,N,1), ...
                          'VariableNames', {'iAD','X','Y','RA','Dec','Flux','Mag','PredSNR','ZP','LimMag','FWHM'});
    end
    if Nad>0
        InjCat = vertcat(Cats{:});
    else
        InjCat = table();
    end
end
