function varargout = selectMagBest(Obj, Args)
    % Choose MAG_APER_3 or MAG_PSF for each source from the scatter curves.
    %   The per-source standard deviation of each magnitude is binned against
    %   magnitude. MagCross is where the PSF scatter becomes smaller than the
    %   aperture scatter. Brighter sources (median magnitude smaller than
    %   MagCross) use the aperture. Fainter sources use the PSF.
    %   One output is a struct that searchTrends and searchPeriod accept as
    %   'MagBest', so the choice is made once per visit.
    % Input  : - A single MatchedSources object.
    %          * ...,key,val,...
    %            'MagBest' - A struct already returned by this function.
    %                   When set, it is checked and returned unchanged.
    %                   Default is [].
    %            'FieldPSF' - Default is 'MAG_PSF'.
    %            'FieldAper' - Default is 'MAG_APER_3'.
    %            'FlagsList' - Epochs carrying these bits are ignored while
    %                   measuring the scatter. Default is
    %                   {'NearEdge','Saturated','NaN','Negative'}.
    %            'BitDic' - BitDictionary. Empty builds one only when FLAGS
    %                   is present. Default is [].
    %            'BinWidth' - Magnitude bin width. Default is 1.
    %            'MinSrcBin' - Minimum sources in a bin. Default is 5.
    % Output : - With one output, a struct with fields Mag, UsePSF, MagCross.
    %            With three outputs: the magnitude matrix (Nepoch x Nsrc),
    %            a row vector that is 1 for MAG_PSF and 0 for MAG_APER_3,
    %            and the scalar cut. -Inf means every source uses the PSF.
    %            Inf means every source uses the aperture.
    % Author : Eran Ofek (Dec 2026)
    % Example: Best = lcUtil.selectMagBest(MS);
    %          T = lcUtil.searchTrends(MS, 'MagBest',Best);

    arguments
        Obj(1,1) MatchedSources
        Args.MagBest                    = [];
        Args.FieldPSF char              = 'MAG_PSF';
        Args.FieldAper char             = 'MAG_APER_3';
        Args.FlagsList cell             = {'NearEdge','Saturated','NaN','Negative'};
        Args.BitDic                     = [];
        Args.BinWidth(1,1) double       = 1;
        Args.MinSrcBin(1,1) double      = 5;
    end

    if ~isempty(Args.MagBest)
        [Mag, UsePSF, MagCross] = unpackMagBest(Args.MagBest, Obj);
        varargout = packMagBest(Mag, UsePSF, MagCross, nargout);
        return
    end

    if ~isfield(Obj.Data, Args.FieldPSF)
        error('selectMagBest:NoMag', 'Data.%s is required', Args.FieldPSF);
    end
    MagP0 = Obj.Data.(Args.FieldPSF);
    [Nepoch, Nsrc] = size(MagP0);
    HasAper = isfield(Obj.Data, Args.FieldAper);
    if HasAper
        MagA0 = Obj.Data.(Args.FieldAper);
    else
        varargout = packMagBest(MagP0, ones(1, Nsrc), NaN, nargout);
        return
    end

    MagP = MagP0;
    MagA = MagA0;
    if isfield(Obj.Data, 'FLAGS') && ~isempty(Args.FlagsList)
        if isempty(Args.BitDic)
            Args.BitDic = BitDictionary;
        end
        Bad = Args.BitDic.findBit(Obj.Data.FLAGS, Args.FlagsList);
        MagP(Bad) = NaN;
        MagA(Bad) = NaN;
    end
    if isfield(Obj.Data, 'FORCED')
        Forced = sourceIsForced(Obj.Data.FORCED, Nepoch, Nsrc);
        MagP(:, Forced) = NaN;
        MagA(:, Forced) = NaN;
    end

    SrcMag = median(MagP, 1, 'omitnan');
    NoP = ~isfinite(SrcMag);
    if any(NoP)
        SrcMag(NoP) = median(MagA(:, NoP), 1, 'omitnan');
    end
    StdP = std(MagP, 0, 1, 'omitnan');
    StdA = std(MagA, 0, 1, 'omitnan');
    StdP(sum(isfinite(MagP), 1) < 5) = NaN;
    StdA(sum(isfinite(MagA), 1) < 5) = NaN;

    Edges = (6:Args.BinWidth:24);
    MagCross = findCross(SrcMag, StdP, StdA, Edges, Args.MinSrcBin);

    UsePSF = ones(1, Nsrc);
    Known = isfinite(SrcMag);
    if MagCross==Inf
        UsePSF(Known) = 0;
    elseif isfinite(MagCross) || MagCross==-Inf
        UsePSF(Known) = double(SrcMag(Known) >= MagCross);
    end

    Mag = MagA0;
    Mag(:, UsePSF==1) = MagP0(:, UsePSF==1);
    varargout = packMagBest(Mag, UsePSF, MagCross, nargout);
end

function Out = packMagBest(Mag, UsePSF, MagCross, Nout)
    if Nout<=1
        Out = {struct('Mag',Mag, 'UsePSF',UsePSF, 'MagCross',MagCross)};
    else
        Out = {Mag, UsePSF, MagCross};
    end
end

function [Mag, UsePSF, MagCross] = unpackMagBest(In, Obj)
    if ~isstruct(In) || ~all(isfield(In, {'Mag','UsePSF','MagCross'}))
        error('selectMagBest:BadInput', 'MagBest must be the struct returned by selectMagBest');
    end
    Mag = In.Mag;
    UsePSF = In.UsePSF(:).';
    MagCross = In.MagCross;
    if ~isscalar(MagCross) || numel(UsePSF)~=size(Mag, 2)
        error('selectMagBest:BadInput', 'MagBest.UsePSF must match the columns of MagBest.Mag');
    end
    if isfield(Obj.Data, 'RA') && ~isequal(size(Mag), size(Obj.Data.RA))
        error('selectMagBest:Size', 'MagBest.Mag must have the size of RA');
    end
end

function MagCross = findCross(SrcMag, StdP, StdA, Edges, MinSrc)
    % Faintest magnitude at which the binned PSF scatter falls to the
    % aperture scatter. -Inf: PSF is quieter in every populated bin.
    % Inf: aperture is quieter in every populated bin.
    PrevD = NaN;
    PrevM = NaN;
    Cross = [];
    SeenD = [];
    for Ib=1:numel(Edges)-1
        In = SrcMag>=Edges(Ib) & SrcMag<Edges(Ib+1) & isfinite(StdP) & isfinite(StdA);
        if nnz(In)<MinSrc
            continue
        end
        D = median(StdP(In)) - median(StdA(In));
        M = median(SrcMag(In));
        SeenD(end+1) = D; %#ok<AGROW>
        if isfinite(PrevD) && PrevD>0 && D<=0
            Cross(end+1) = PrevM + (0-PrevD)./(D-PrevD).*(M-PrevM); %#ok<AGROW>
        end
        PrevD = D;
        PrevM = M;
    end
    if ~isempty(Cross)
        MagCross = max(Cross);
    elseif ~isempty(SeenD) && all(SeenD<=0)
        MagCross = -Inf;
    elseif ~isempty(SeenD) && all(SeenD>0)
        MagCross = Inf;
    else
        MagCross = NaN;
    end
end

function IsF = sourceIsForced(F, Nepoch, Nsrc)
    if isvector(F) && numel(F)==Nsrc
        IsF = F(:).'==1;
        return
    end
    if ~isequal(size(F), [Nepoch, Nsrc])
        error('selectMagBest:BadForced', 'FORCED must match the magnitude matrix or be one value per source');
    end
    Finite = isfinite(F);
    Has = any(Finite, 1);
    [~, Row] = max(Finite, [], 1);
    Ind = Row + (0:Nsrc-1).*Nepoch;
    Val = nan(1, Nsrc);
    Val(Has) = F(Ind(Has));
    IsF = Val==1;
end
