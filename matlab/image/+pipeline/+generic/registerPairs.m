function [AD, PairInfo] = registerPairs(AD, PairInfo, Args)
    % Register the Ref to the New in each (New, Ref) pair, after the global back/var and flux matching estimates.
    %   For each AstroDiff (e.g., AstroZOGY) pair, as in pipelineII:
    %   1. AstroDiff.estimateBackVar - the global background and variance
    %      of the New and Ref (BackN, BackR, VarN, VarR); the Back/Var
    %      images are filled if empty.
    %   2. AstroDiff.estimateFnFr - the flux matching factors from the zero
    %      point header keywords ('NewZP', 'RefZP'). If Fn or Fr is not
    %      finite (the keyword is missing or NaN, e.g. a failed calibration),
    %      both images of the pair use the 'FallbackZP' keyword, so that Fn
    %      and Fr are on the same scale.
    %   3. AstroDiff.register - the Ref is resampled to the New grid; the
    %      pixels outside the Ref get the NaN bit in the Ref mask and are
    %      replaced (AstroDiff.replaceNaN).
    %   4. The overlap fraction: the fraction of the New pixels without the
    %      NaN bit in the registered Ref mask, over the whole New, and over
    %      the owned part of the pair (the OwnedBlocks of PairInfo, else
    %      its OwnedBox, see pipeline.generic.makeDiffPairs).
    %   A pair is rejected, as in pipelineII, if its overlap fraction is
    %   below 'MinimumOverlapFraction' (over the owned part if known, which
    %   is the whole New for a New with one pair, as in pipelineII; else
    %   over the whole New), or if the New or Ref PSF is empty;
    %   and, unlike pipelineII, if Fn or Fr is not finite even after the
    %   fallback. Each test can be switched off.
    %   Moved from pipeline.last.pipes.pipelineII (sections 6, 5 of the
    %   registration and the overlap check).
    % Input  : - An AstroDiff object array of the pairs.
    %          - A PairInfo table, as returned by
    %            pipeline.generic.makeDiffPairs, with the columns Keep and
    %            iAD (the index of the kept pairs in the AstroDiff array).
    %            If empty, one row per pair is made. Default is table().
    %          * ...,key,val,...
    %            'estimateBackVarArgs' - A cell array of arguments to pass
    %                   to AstroDiff.estimateBackVar. Default is {}.
    %            'NewZP' - Zero point header keyword of the New, passed to
    %                   AstroDiff.estimateFnFr. Default is 'PT_ZP'.
    %            'RefZP' - Like 'NewZP', for the Ref. Default is 'PT_ZP'.
    %            'FallbackZP' - Zero point header keyword used for both
    %                   images of a pair whose Fn or Fr from 'NewZP'/'RefZP'
    %                   is not finite. If empty, there is no fallback.
    %                   Default is 'PH_ZP'.
    %            'registerArgs' - A cell array of arguments to pass to
    %                   AstroDiff.register. Default is {}.
    %            'NoOverlapBit' - The mask bit marking the pixels outside
    %                   the registered Ref. Default is 'NaN'.
    %            'MinimumOverlapFraction' - Default is 0.5.
    %            'RejectLowOverlap' - Reject a pair whose overlap fraction
    %                   is below 'MinimumOverlapFraction'.
    %                   Default is true.
    %            'RejectNoFnFr' - Reject a pair whose Fn or Fr is not
    %                   finite (after the fallback). Default is true.
    %            'RejectNoPSF' - Reject a pair whose New or Ref PSF is empty
    %                   (#1363). Default is true.
    % Output : - The AstroDiff object array of the kept pairs (the input
    %            objects are modified).
    %          - The PairInfo table, with the columns updated (Keep, iAD)
    %            or added:
    %            .ZpN, .ZpR - The New and Ref zero points used.
    %            .ZPFallback - true if the pair used 'FallbackZP'.
    %            .FnFrFinite - true if Fn and Fr are finite.
    %            .RegOverlapFrac - Overlap fraction over the whole New.
    %            .OwnedOverlapFrac - Overlap fraction over the owned part
    %                   (NaN without OwnedBlocks and OwnedBox).
    %            .LowOverlap - true if OwnedOverlapFrac (or RegOverlapFrac
    %                   if NaN) is below 'MinimumOverlapFraction'.
    %            .HasPSF - true if both the New and Ref PSF are not empty.
    % Author : Dana Kovaleva (Nov 2026)
    % Example: [AD, PairInfo] = pipeline.generic.makeDiffPairs(New, Ref, RefMap);
    %          [AD, PairInfo] = pipeline.generic.registerPairs(AD, PairInfo);

    arguments
        AD
        PairInfo table                     = table();
        Args.estimateBackVarArgs cell      = {};
        Args.NewZP                         = 'PT_ZP';
        Args.RefZP                         = 'PT_ZP';
        Args.FallbackZP                    = 'PH_ZP';
        Args.registerArgs cell             = {};
        Args.NoOverlapBit                  = 'NaN';
        Args.MinimumOverlapFraction        = 0.5;
        Args.RejectLowOverlap logical      = true;
        Args.RejectNoFnFr logical          = true;
        Args.RejectNoPSF logical           = true;
    end

    Nad = numel(AD);
    if isempty(PairInfo)
        PairInfo = table(true(Nad,1), (1:Nad)', 'VariableNames', {'Keep','iAD'});
    end
    Npair = height(PairInfo);
    PairInfo.ZpN              = nan(Npair,1);
    PairInfo.ZpR              = nan(Npair,1);
    PairInfo.ZPFallback       = false(Npair,1);
    PairInfo.FnFrFinite       = false(Npair,1);
    PairInfo.RegOverlapFrac   = nan(Npair,1);
    PairInfo.OwnedOverlapFrac = nan(Npair,1);
    PairInfo.LowOverlap       = false(Npair,1);
    PairInfo.HasPSF           = false(Npair,1);
    HasOwnedBox    = ismember('OwnedBox', PairInfo.Properties.VariableNames);
    HasOwnedBlocks = ismember('OwnedBlocks', PairInfo.Properties.VariableNames);

    if Nad>0
        % 1-3. as in pipelineII
        AD.estimateBackVar(Args.estimateBackVarArgs{:});
        AD.estimateFnFr('NewZP',Args.NewZP, 'RefZP',Args.RefZP);
        if ~isempty(Args.FallbackZP)
            % the fallback keyword for both images of a pair with non-finite Fn or Fr
            for Iad=1:1:Nad
                if ~(isfinite(AD(Iad).Fn) && isfinite(AD(Iad).Fr))
                    AD(Iad).estimateFnFr('NewZP',Args.FallbackZP, 'RefZP',Args.FallbackZP);
                    PairInfo.ZPFallback(PairInfo.iAD==Iad) = true;
                end
            end
        end
        AD.register(Args.registerArgs{:});
    end

    % 4. overlap and PSF, per pair
    KeepAD = true(Nad,1);
    for Iad=1:1:Nad
        Ipair = find(PairInfo.iAD==Iad, 1);
        PairInfo.ZpN(Ipair)        = AD(Iad).ZpN;
        PairInfo.ZpR(Ipair)        = AD(Iad).ZpR;
        PairInfo.FnFrFinite(Ipair) = isfinite(AD(Iad).Fn) && isfinite(AD(Iad).Fr);

        NoOverlap = AD(Iad).Ref.MaskData.findBit(Args.NoOverlapBit);
        PairInfo.RegOverlapFrac(Ipair) = 1 - sum(NoOverlap, 'all')./numel(NoOverlap);
        if HasOwnedBlocks && ~isempty(PairInfo.OwnedBlocks{Ipair})
            Step  = PairInfo.OwnerStep(Ipair);
            Owned = repelem(PairInfo.OwnedBlocks{Ipair}, Step, Step);
            Owned = Owned(1:size(NoOverlap,1), 1:size(NoOverlap,2));
            PairInfo.OwnedOverlapFrac(Ipair) = 1 - sum(NoOverlap & Owned, 'all')./sum(Owned, 'all');
        elseif HasOwnedBox && all(isfinite(PairInfo.OwnedBox(Ipair,:)))
            B = round(PairInfo.OwnedBox(Ipair,:));
            NoOverlapOwned = NoOverlap(B(3):B(4), B(1):B(2));
            PairInfo.OwnedOverlapFrac(Ipair) = 1 - sum(NoOverlapOwned, 'all')./numel(NoOverlapOwned);
        end
        if isfinite(PairInfo.OwnedOverlapFrac(Ipair))
            PairInfo.LowOverlap(Ipair) = PairInfo.OwnedOverlapFrac(Ipair) < Args.MinimumOverlapFraction;
        else
            PairInfo.LowOverlap(Ipair) = PairInfo.RegOverlapFrac(Ipair) < Args.MinimumOverlapFraction;
        end
        PairInfo.HasPSF(Ipair)     = ~AD(Iad).New.isemptyPSF && ~AD(Iad).Ref.isemptyPSF;

        if Args.RejectLowOverlap && PairInfo.LowOverlap(Ipair)
            KeepAD(Iad) = false;
        end
        if Args.RejectNoFnFr && ~PairInfo.FnFrFinite(Ipair)
            KeepAD(Iad) = false;
        end
        if Args.RejectNoPSF && ~PairInfo.HasPSF(Ipair)
            KeepAD(Iad) = false;
        end
        if ~KeepAD(Iad)
            PairInfo.Keep(Ipair) = false;
        end
    end

    % the kept pairs, renumbered
    AD = AD(KeepAD);
    NewIAD = nan(Nad,1);
    NewIAD(KeepAD) = (1:sum(KeepAD))';
    Valid = isfinite(PairInfo.iAD) & PairInfo.iAD>=1 & PairInfo.iAD<=Nad;
    PairInfo.iAD(Valid) = NewIAD(PairInfo.iAD(Valid));
end
