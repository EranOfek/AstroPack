function [Result, AD, Info] = evalInjection(AD, InjCat, Args)
    % Find the injected sources among the transient candidates, and the recovery statistics.
    %   Each injected source (from pipeline.generic.makeInjectionList) is
    %   matched to the nearest candidate of its pair within 'MatchRadius'
    %   pixels (the candidate peak, 'ColX', 'ColY', against the injected
    %   position). For each source the result gives whether it was found,
    %   the 'EvalCols' of its candidate, and whether the candidate passes
    %   all the filters (FLAGS_TRANSIENT 0, as in TCL1) and the TCL2
    %   selection (none of the 'SubselectionFalse' bits, see
    %   pipeline.last.transients.buildTCL).
    %   With 'RemoveInjected', the matched candidates are removed from the
    %   candidate catalogs of the pairs, so that the output transient lists
    %   hold only real candidates (when the sources were injected into the
    %   pairs searched for real transients).
    %   To be called after pipeline.generic.flagCandidates.
    % Input  : - An AstroDiff (e.g., AstroZOGY) object array, with the
    %            flagged candidates in CatData.
    %          - InjCat: the table of the injected sources (columns iAD, X,
    %            Y, and the others of pipeline.generic.makeInjectionList).
    %          * ...,key,val,...
    %            'MatchRadius' - [pix]. Default is 3.
    %            'ColX', 'ColY' - The candidate position columns.
    %                   Default is 'XPEAK', 'YPEAK'.
    %            'EvalCols' - The candidate columns copied to the result
    %                   (NaN if absent or not found). Default is {'SCORE',
    %                   'SN','S_CORR','FLUX_PSF','MAG_PSF','MAGERR_PSF',
    %                   'FLAGS_TRANSIENT'}.
    %            'SubselectionFalse' - The FLAGS_TRANSIENT bits excluded
    %                   from TCL2. Default is the buildTCL default.
    %            'BitDictName' - The bit dictionary of FLAGS_TRANSIENT.
    %                   Default is 'BitMask.TransientsFilter.Default'.
    %            'RemoveInjected' - Remove the matched candidates from the
    %                   pairs. Default is false.
    %            'BinCol' - The InjCat column of the recovery bins.
    %                   Default is 'Mag'.
    %            'BinEdges' - The bin edges. If empty, 10 bins over the
    %                   range of BinCol. Default is [].
    % Output : - Result: InjCat with the added columns:
    %            .Found - true if a candidate was matched.
    %            .Dist - Distance to the candidate [pix] (NaN if not found).
    %            .iCand - Index of the candidate in the CatData of the pair
    %                   (before any removal; NaN if not found).
    %            .<EvalCols> - The candidate values.
    %            .Passing - true if FLAGS_TRANSIENT is 0.
    %            .PassingTCL2 - true if none of the 'SubselectionFalse'
    %                   bits is set.
    %          - The AstroDiff object array (the input objects; changed if
    %            'RemoveInjected').
    %          - Info: a structure with:
    %            .NInjected, .NFound, .NPassing, .NPassingTCL2 - Totals.
    %            .NRemoved - Number of candidates removed.
    %            .Bins - A table of the recovery per bin of BinCol: Low,
    %                   High, N, FracFound, FracPassing, FracPassingTCL2.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [Result, AD, Info] = pipeline.generic.evalInjection(AD, InjCat, 'RemoveInjected',true);

    arguments
        AD
        InjCat table
        Args.MatchRadius               = 3;
        Args.ColX                      = 'XPEAK';
        Args.ColY                      = 'YPEAK';
        Args.EvalCols cell             = {'SCORE','SN','S_CORR','FLUX_PSF','MAG_PSF','MAGERR_PSF','FLAGS_TRANSIENT'};
        Args.SubselectionFalse cell    = {'BadPixelHard','LIMMAG','Negative','Overdensity','PVDist','Streak','PSFShape'};
        Args.BitDictName               = 'BitMask.TransientsFilter.Default';
        Args.RemoveInjected logical    = false;
        Args.BinCol                    = 'Mag';
        Args.BinEdges                  = [];
    end

    Ninj = height(InjCat);
    Ncol = numel(Args.EvalCols);
    Result = InjCat;
    Result.Found = false(Ninj,1);
    Result.Dist  = nan(Ninj,1);
    Result.iCand = nan(Ninj,1);
    for Icol=1:1:Ncol
        Result.(Args.EvalCols{Icol}) = nan(Ninj,1);
    end

    Nad = numel(AD);
    Info.NRemoved = 0;
    for Iad=1:1:Nad
        Is = find(InjCat.iAD==Iad);
        Ncand = AD(Iad).CatData.sizeCatalog;
        if ~isempty(Is) && Ncand>0
            [XC, YC] = AD(Iad).CatData.getXY('ColX',Args.ColX, 'ColY',Args.ColY);
            Taken = false(Ncand,1);
            for J=1:1:numel(Is)
                D2 = (XC - InjCat.X(Is(J))).^2 + (YC - InjCat.Y(Is(J))).^2;
                [MinD2, Ic] = min(D2);
                if MinD2 <= Args.MatchRadius.^2
                    Result.Found(Is(J)) = true;
                    Result.Dist(Is(J))  = sqrt(MinD2);
                    Result.iCand(Is(J)) = Ic;
                    Taken(Ic) = true;
                end
            end
            IF = Is(Result.Found(Is));
            for Icol=1:1:Ncol
                if AD(Iad).CatData.isColumn(Args.EvalCols{Icol})
                    Val = AD(Iad).CatData.getCol(Args.EvalCols{Icol});
                    Result.(Args.EvalCols{Icol})(IF) = Val(Result.iCand(IF));
                end
            end
            if Args.RemoveInjected && any(Taken)
                AD(Iad).CatData = AD(Iad).CatData.selectRows(~Taken);
                Info.NRemoved = Info.NRemoved + sum(Taken);
            end
        end
    end

    if ismember('FLAGS_TRANSIENT', Result.Properties.VariableNames)
        Flags = Result.FLAGS_TRANSIENT;
        Result.Passing     = Result.Found & Flags==0;
        % as the TCL2 selection of buildTCL
        Result.PassingTCL2 = Result.Found;
        if any(Result.Found) && ~isempty(Args.SubselectionFalse)
            BD_TF = BitDictionary(Args.BitDictName);
            for IFlags=1:1:numel(Args.SubselectionFalse)
                Result.PassingTCL2(Result.Found) = Result.PassingTCL2(Result.Found) & ...
                    ~BD_TF.findBit(Flags(Result.Found), Args.SubselectionFalse{IFlags});
            end
        end
    else
        Result.Passing     = false(Ninj,1);
        Result.PassingTCL2 = false(Ninj,1);
    end

    Info.NInjected    = Ninj;
    Info.NFound       = sum(Result.Found);
    Info.NPassing     = sum(Result.Passing);
    Info.NPassingTCL2 = sum(Result.PassingTCL2);

    % the recovery per bin
    if Ninj>0 && ismember(Args.BinCol, InjCat.Properties.VariableNames)
        V = InjCat.(Args.BinCol);
        if isempty(Args.BinEdges)
            Edges = linspace(min(V), max(V), 11);
        else
            Edges = Args.BinEdges(:)';
        end
        Bin = discretize(V, Edges);
        Nbin = numel(Edges) - 1;
        Bins = table(Edges(1:end-1)', Edges(2:end)', zeros(Nbin,1), nan(Nbin,1), nan(Nbin,1), nan(Nbin,1), ...
                     'VariableNames', {'Low','High','N','FracFound','FracPassing','FracPassingTCL2'});
        for Ib=1:1:Nbin
            In = Bin==Ib;
            Bins.N(Ib) = sum(In);
            if Bins.N(Ib)>0
                Bins.FracFound(Ib)       = mean(Result.Found(In));
                Bins.FracPassing(Ib)     = mean(Result.Passing(In));
                Bins.FracPassingTCL2(Ib) = mean(Result.PassingTCL2(In));
            end
        end
        Info.Bins = Bins;
    else
        Info.Bins = table();
    end
end
