function [AD, Info] = findCandidates(AD, Args)
    % Find the transient candidates in the subtraction images of each (New, Ref) pair.
    %   Calls AstroDiff.findTransients, which writes the candidates into the
    %   CatData of each pair, and reports their numbers.
    %   With several references per New, each pair owns a part of its New
    %   (see imProc.sub.makeDiffPairs). With 'Owned','flag' (the default),
    %   every candidate inside the reference coverage is kept, and the
    %   OWNED column tells if its peak is in the owned part (1) or not (0),
    %   so that a candidate found by two references is kept twice but owned
    %   once; the candidates outside the coverage (the 'NoOverlapBit' bit
    %   of the registered Ref mask at the peak) are removed, as there the
    %   New is not subtracted. With 'Owned','cut', the candidates outside
    %   the owned part are removed. A pair that owns the whole New keeps
    %   all its candidates (OWNED 1).
    %   With 'PairInfo', the columns REFID (the PairInfo RefID, NaN if
    %   absent) and OWNED are added at the end of each candidate catalog.
    %   The candidates are measured and flagged later, after the matching
    %   to known objects (pipeline.last.transients.flagCandidates): the measurement
    %   uses the Gaia colors written by the star matching.
    %   Moved from pipeline.last.pipes.pipelineII (section 8).
    % Input  : - An AstroDiff (e.g., AstroZOGY) object array, after the
    %            subtraction (imProc.sub.subtractPairs).
    %          * ...,key,val,...
    %            'findTransientsArgs' - A cell array of arguments to pass to
    %                   AstroDiff.findTransients. Default is {}.
    %            'PairInfo' - The PairInfo table of
    %                   imProc.sub.makeDiffPairs and registerPairs,
    %                   with the columns iAD (the index of the pair in the
    %                   AstroDiff array), OwnedBlocks and OwnerStep, and
    %                   optionally RefID. If empty, all the candidates are
    %                   kept and no column is added. Default is table().
    %            'Owned' - 'flag' | 'cut', see above. Default is 'flag'.
    %            'NoOverlapBit' - The mask bit of the registered Ref
    %                   marking the pixels outside the reference.
    %                   Default is 'NaN'.
    %            'ColX', 'ColY' - The candidate position columns tested
    %                   against the owned part. Default is 'XPEAK', 'YPEAK'.
    % Output : - The AstroDiff object array (the input objects are
    %            modified).
    %          - Info: a structure of arrays, one element per pair:
    %            .NCand - Number of candidates kept.
    %            .NOutsideOwned - Number of candidates outside the owned
    %                   part (removed with 'cut', kept with OWNED 0 with
    %                   'flag' if inside the coverage).
    %            .NUncovered - Number of candidates removed as outside the
    %                   coverage ('flag').
    %            .NPositive - Number of candidates with SCORE > 0 (in the New).
    %            .NNegative - Number of candidates with SCORE < 0 (in the Ref).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [AD, Info] = imProc.sub.findCandidates(AD);
    %          [AD, Info] = imProc.sub.findCandidates(AD, 'PairInfo',PairInfo, 'Owned','cut');

    arguments
        AD
        Args.findTransientsArgs cell   = {};
        Args.PairInfo table            = table();
        Args.Owned                     = 'flag';
        Args.NoOverlapBit              = 'NaN';
        Args.ColX                      = 'XPEAK';
        Args.ColY                      = 'YPEAK';
    end

    if ~any(strcmpi(Args.Owned, {'flag','cut'}))
        error('findCandidates:Owned', 'Unknown Owned %s', Args.Owned);
    end
    DoFlag = strcmpi(Args.Owned, 'flag');

    Nad = numel(AD);
    Info.NCand     = zeros(Nad,1);
    Info.NOutsideOwned = zeros(Nad,1);
    Info.NUncovered = zeros(Nad,1);
    Info.NPositive = zeros(Nad,1);
    Info.NNegative = zeros(Nad,1);

    if Nad>0
        AD.findTransients(Args.findTransientsArgs{:});
    end

    % the owned part of each pair
    HasPairInfo = ~isempty(Args.PairInfo) && ismember('iAD', Args.PairInfo.Properties.VariableNames);
    UseOwned = HasPairInfo && ismember('OwnedBlocks', Args.PairInfo.Properties.VariableNames);
    HasRefID = HasPairInfo && ismember('RefID', Args.PairInfo.Properties.VariableNames);
    for Iad=1:1:Nad
        Ncand = AD(Iad).CatData.sizeCatalog;
        Owned = ones(Ncand,1);
        Ipair = [];
        if HasPairInfo
            Ipair = find(Args.PairInfo.iAD==Iad, 1);
        end
        if UseOwned && Ncand>0 && ~isempty(Ipair)
            Blocks = Args.PairInfo.OwnedBlocks{Ipair};
            if ~isempty(Blocks)
                Step = Args.PairInfo.OwnerStep(Ipair);
                [X, Y] = AD(Iad).CatData.getXY('ColX',Args.ColX, 'ColY',Args.ColY);
                IX = min(max(ceil(X./Step), 1), size(Blocks,2));
                IY = min(max(ceil(Y./Step), 1), size(Blocks,1));
                Inside = Blocks(sub2ind(size(Blocks), IY, IX));
                Info.NOutsideOwned(Iad) = sum(~Inside);
                if DoFlag
                    % keep the candidates inside the coverage
                    [Ny, Nx] = size(AD(Iad).Image);
                    PX = min(max(round(X), 1), Nx);
                    PY = min(max(round(Y), 1), Ny);
                    Uncov = AD(Iad).Ref.MaskData.findBit(Args.NoOverlapBit);
                    Keep = Inside | ~Uncov(sub2ind([Ny Nx], PY, PX));
                    Info.NUncovered(Iad) = sum(~Keep);
                else
                    Keep = Inside;
                end
                Owned = double(Inside(Keep));
                if ~all(Keep)
                    AD(Iad).CatData = AD(Iad).CatData.selectRows(Keep);
                end
            end
        end
        if HasPairInfo && ~isempty(AD(Iad).CatData.ColNames)
            if HasRefID && ~isempty(Ipair)
                RefID = double(Args.PairInfo.RefID(Ipair));
            else
                RefID = NaN;
            end
            Nkept = AD(Iad).CatData.sizeCatalog;
            AD(Iad).CatData.insertCol([RefID.*ones(Nkept,1), Owned], Inf, {'REFID','OWNED'}, {'',''});
        end
    end

    for Iad=1:1:Nad
        Info.NCand(Iad) = AD(Iad).CatData.sizeCatalog;
        if Info.NCand(Iad)>0 && AD(Iad).CatData.isColumn('SCORE')
            Score = AD(Iad).CatData.getCol('SCORE');
            Info.NPositive(Iad) = sum(Score>0);
            Info.NNegative(Iad) = sum(Score<0);
        end
    end
end
