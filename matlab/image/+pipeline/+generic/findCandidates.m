function [AD, Info] = findCandidates(AD, Args)
    % Find the transient candidates in the subtraction images of each (New, Ref) pair.
    %   Calls AstroDiff.findTransients, which writes the candidates into the
    %   CatData of each pair, and reports their numbers.
    %   With several references per New, each pair owns a part of its New
    %   (see pipeline.generic.makeDiffPairs); the candidates whose peak is
    %   outside the owned part are removed, so that a candidate is not
    %   found twice by two references. A pair that owns the whole New
    %   keeps all its candidates.
    %   The candidates are measured and flagged later, after the matching
    %   to known objects (pipeline.generic.flagCandidates): the measurement
    %   uses the Gaia colors written by the star matching.
    %   Moved from pipeline.last.pipes.pipelineII (section 8).
    % Input  : - An AstroDiff (e.g., AstroZOGY) object array, after the
    %            subtraction (pipeline.generic.subtractPairs).
    %          * ...,key,val,...
    %            'findTransientsArgs' - A cell array of arguments to pass to
    %                   AstroDiff.findTransients. Default is {}.
    %            'PairInfo' - The PairInfo table of
    %                   pipeline.generic.makeDiffPairs and registerPairs,
    %                   with the columns iAD (the index of the pair in the
    %                   AstroDiff array), OwnedBlocks and OwnerStep. If
    %                   empty, all the candidates are kept. Default is table().
    %            'ColX', 'ColY' - The candidate position columns tested
    %                   against the owned part. Default is 'XPEAK', 'YPEAK'.
    % Output : - The AstroDiff object array (the input objects are
    %            modified).
    %          - Info: a structure of arrays, one element per pair:
    %            .NCand - Number of candidates (in the owned part).
    %            .NOutsideOwned - Number of candidates removed, outside the
    %                   owned part.
    %            .NPositive - Number of candidates with SCORE > 0 (in the New).
    %            .NNegative - Number of candidates with SCORE < 0 (in the Ref).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [AD, Info] = pipeline.generic.findCandidates(AD);

    arguments
        AD
        Args.findTransientsArgs cell   = {};
        Args.PairInfo table            = table();
        Args.ColX                      = 'XPEAK';
        Args.ColY                      = 'YPEAK';
    end

    Nad = numel(AD);
    Info.NCand     = zeros(Nad,1);
    Info.NOutsideOwned = zeros(Nad,1);
    Info.NPositive = zeros(Nad,1);
    Info.NNegative = zeros(Nad,1);

    if Nad>0
        AD.findTransients(Args.findTransientsArgs{:});
    end

    % the owned part of each pair
    UseOwned = ~isempty(Args.PairInfo) && ismember('OwnedBlocks', Args.PairInfo.Properties.VariableNames);
    for Iad=1:1:Nad
        if UseOwned && AD(Iad).CatData.sizeCatalog>0
            Ipair  = find(Args.PairInfo.iAD==Iad, 1);
            Blocks = Args.PairInfo.OwnedBlocks{Ipair};
            if ~isempty(Blocks)
                Step = Args.PairInfo.OwnerStep(Ipair);
                [X, Y] = AD(Iad).CatData.getXY('ColX',Args.ColX, 'ColY',Args.ColY);
                IX = min(max(ceil(X./Step), 1), size(Blocks,2));
                IY = min(max(ceil(Y./Step), 1), size(Blocks,1));
                Inside = Blocks(sub2ind(size(Blocks), IY, IX));
                Info.NOutsideOwned(Iad) = sum(~Inside);
                if ~all(Inside)
                    AD(Iad).CatData = AD(Iad).CatData.selectRows(Inside);
                end
            end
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
