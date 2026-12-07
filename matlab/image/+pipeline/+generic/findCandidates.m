function [AD, Info] = findCandidates(AD, Args)
    % Find the transient candidates in the subtraction images of each (New, Ref) pair.
    %   Calls AstroDiff.findTransients, which writes the candidates into the
    %   CatData of each pair, and reports their numbers.
    %   The candidates are measured and flagged later, after the matching
    %   to known objects (pipeline.generic.flagCandidates): the measurement
    %   uses the Gaia colors written by the star matching.
    %   Moved from pipeline.last.pipes.pipelineII (section 8).
    % Input  : - An AstroDiff (e.g., AstroZOGY) object array, after the
    %            subtraction (pipeline.generic.subtractPairs).
    %          * ...,key,val,...
    %            'findTransientsArgs' - A cell array of arguments to pass to
    %                   AstroDiff.findTransients. Default is {}.
    % Output : - The AstroDiff object array (the input objects are
    %            modified).
    %          - Info: a structure of arrays, one element per pair:
    %            .NCand - Number of candidates.
    %            .NPositive - Number of candidates with SCORE > 0 (in the New).
    %            .NNegative - Number of candidates with SCORE < 0 (in the Ref).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [AD, Info] = pipeline.generic.findCandidates(AD);

    arguments
        AD
        Args.findTransientsArgs cell   = {};
    end

    Nad = numel(AD);
    Info.NCand     = zeros(Nad,1);
    Info.NPositive = zeros(Nad,1);
    Info.NNegative = zeros(Nad,1);

    if Nad>0
        AD.findTransients(Args.findTransientsArgs{:});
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
