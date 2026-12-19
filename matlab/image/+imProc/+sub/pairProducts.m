function [AD, Info] = pairProducts(AD, PairInfo, Args)
    % Prepare the stored products of each (New, Ref) pair: the pair keywords in the header, D zeroed outside the reference.
    %   For each AstroDiff (e.g., AstroZOGY) pair, after the subtraction and
    %   the candidate search:
    %   1. The header (HeaderData, the header of D) gets the keywords of
    %      the pair: REFID (the reference grid cell), FN, FR (the flux
    %      matching factors), NEW_ZP, REF_ZP (the zero points used for
    %      them), COVFRAC (the fraction of the New covered by the
    %      reference), OWNFRAC (the fraction of the New owned by the pair)
    %      and NPAIRS (the number of pairs of the New).
    %   2. D (the Image) is set to zero where the reference does not
    %      cover the New (the 'NoOverlapBit' bit of the registered Ref
    %      mask) and where it is not finite, and these pixels get the
    %      'NoOverlapBit' bit in the mask of D. Outside the reference D is
    %      the unsubtracted New (the Ref there is a noise fill), so it is
    %      not data; with zeros it takes almost no space when packed.
    %   Run it after the cutouts are made (pipeline.last.transients.buildTCL):
    %   the other images of the pair (S, Scorr, Z2, the New and Ref) are not
    %   changed.
    % Input  : - An AstroDiff object array of the pairs.
    %          - The PairInfo table of the pairs (imProc.sub.makeDiffPairs,
    %            registerPairs), with the column iAD (the index of the pair
    %            in the AstroDiff array) and optionally iNew, RefID,
    %            OwnedFrac, RegOverlapFrac. If empty, the keywords that need
    %            it are NaN. Default is table().
    %          * ...,key,val,...
    %            'NoOverlapBit' - The mask bit of the pixels outside the
    %                   registered Ref. Default is 'NaN'.
    %            'ZeroUncovered' - Set D to zero outside the reference.
    %                   Default is true.
    %            'AddHeader' - Add the pair keywords to the header.
    %                   Default is true.
    % Output : - The AstroDiff object array (the input objects are
    %            modified).
    %          - Info: a structure of arrays, one element per pair:
    %            .CovFrac - The fraction of the New covered by the reference.
    %            .NZeroed - Number of pixels of D set to zero.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [AD, Info] = imProc.sub.pairProducts(AD, PairInfo);

    arguments
        AD
        PairInfo table                 = table();
        Args.NoOverlapBit              = 'NaN';
        Args.ZeroUncovered logical     = true;
        Args.AddHeader logical         = true;
    end

    Nad = numel(AD);
    Info.CovFrac = nan(Nad,1);
    Info.NZeroed = zeros(Nad,1);

    Cols = PairInfo.Properties.VariableNames;
    HasIAD = ismember('iAD', Cols);
    for Iad=1:1:Nad
        Ipair = [];
        if HasIAD
            Ipair = find(PairInfo.iAD==Iad, 1);
        end

        D = AD(Iad).Image;
        Uncov = AD(Iad).Ref.MaskData.findBit(Args.NoOverlapBit);
        Info.CovFrac(Iad) = 1 - mean(Uncov(:));

        if Args.ZeroUncovered
            Zero = Uncov | ~isfinite(D);
            Info.NZeroed(Iad) = sum(Zero(:));
            if Info.NZeroed(Iad)>0
                D(Zero) = 0;
                AD(Iad).Image = D;
                if ~isempty(AD(Iad).MaskData.Image)
                    AD(Iad).MaskData.maskSet(Zero, Args.NoOverlapBit, 1);
                end
            end
        end

        if Args.AddHeader
            RefID   = pairVal(PairInfo, Ipair, 'RefID');
            OwnFrac = pairVal(PairInfo, Ipair, 'OwnedFrac');
            NPairs  = NaN;
            if ~isempty(Ipair) && ismember('iNew', Cols)
                NPairs = sum(PairInfo.iNew==PairInfo.iNew(Ipair) & isfinite(PairInfo.iAD));
            end
            Keys = {'REFID', 'FN', 'FR', 'NEW_ZP', 'REF_ZP', 'COVFRAC', 'OWNFRAC', 'NPAIRS'};
            Vals = {RefID, AD(Iad).Fn, AD(Iad).Fr, AD(Iad).ZpN, AD(Iad).ZpR, Info.CovFrac(Iad), OwnFrac, NPairs};
            Comm = {'Reference grid cell', 'Flux matching factor of the New', 'Flux matching factor of the Ref', ...
                    'Zero point of the New used for FN', 'Zero point of the Ref used for FR', ...
                    'Fraction of the New covered by the Ref', 'Fraction of the New owned by the pair', ...
                    'Number of pairs (references) of the New'};
            for Ikey=1:1:numel(Keys)
                if isempty(Vals{Ikey})
                    Vals{Ikey} = NaN;
                end
            end
            AD(Iad).HeaderData.replaceVal(Keys, Vals, 'Comment',Comm);
        end
    end
end


function Val = pairVal(PairInfo, Ipair, Col)
    % The value of a PairInfo column for one pair, NaN if absent
    Val = NaN;
    if ~isempty(Ipair) && ismember(Col, PairInfo.Properties.VariableNames)
        Val = double(PairInfo.(Col)(Ipair));
    end
end
