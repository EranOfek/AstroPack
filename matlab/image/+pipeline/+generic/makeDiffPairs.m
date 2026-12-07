function [AD, PairInfo, Info] = makeDiffPairs(New, Ref, RefMap, Args)
    % Make the (New, Ref) image pairs for image subtraction, one AstroZOGY per pair.
    %   One pair is made per row of RefMap, so a New may have several
    %   references (RefMap from findRefsForNew with 'Mode','all').
    %   The function pairs images, not sources: nothing is matched or
    %   registered here.
    %   As in pipelineII, a pair is rejected if the New image is its own
    %   reference (same file name), or if the reference has no PSF or no
    %   Mask; each test can be switched off.
    %   A New or a Ref image used by more than one pair is copied for each
    %   additional pair, so that each pair has its own images: the
    %   preparation of a pair changes its images in place (e.g., the PSF
    %   re-population), and AstroDiff.register gives the registered image
    %   the PSF and header objects of the input.
    %   For each New with several pairs, the New is divided among its
    %   references, on a grid of blocks of the New: each block belongs to
    %   one reference, its owner, by the rule 'OwnerRule':
    %   'centerorder' - the references are ordered by the distance between
    %       their center and the New center; each one owns the blocks it
    %       covers that the earlier ones do not.
    %   'areaorder' - the same, with the references ordered by the number
    %       of New blocks they cover, the largest first.
    %   'nearest' - each block belongs to the covering reference whose
    %       center is nearest to the block.
    %   A reference owning less than 'MinOwnedPix' pixels owns nothing: the
    %   smallest such piece is removed and the owners are found again
    %   without it, until all the pieces are large enough. A pair that owns
    %   nothing is not kept ('DropUnowned').
    %   The owned part of each pair is reported as a block mask (to keep
    %   only the candidates inside it, see pipeline.generic.findCandidates),
    %   a fraction and a bounding box, with a working box of 'Margin'
    %   pixels around it. A New with one pair owns the whole image.
    %   Nothing is cut.
    % Input  : - An AstroImage object (array) of New images.
    %          - An AstroImage object (array) of Ref images.
    %          - A RefMap table with the columns iNew and iRef (index of the
    %            New and Ref of each pair), and optionally RefFile,
    %            RefIsBackgroundSubtracted and RefID (e.g., from
    %            pipeline.last.reference.findRefsForNew and
    %            pipeline.last.reference.readRefs).
    %          * ...,key,val,...
    %            'RejectNewIsRef' - Reject a pair whose New is its own Ref.
    %                   Default is true.
    %            'RejectIncompleteRef' - Reject a pair whose Ref has no PSF
    %                   or no Mask. Default is true.
    %            'CopyShared' - Copy a New or Ref used by more than one pair.
    %                   Default is true.
    %            'OwnerRule' - 'centerorder' | 'areaorder' | 'nearest' (see
    %                   above). Default is 'centerorder'.
    %            'MinOwnedPix' - The minimum owned area [pix] of a pair.
    %                   Default is 1e5.
    %            'DropUnowned' - Do not keep a pair that owns nothing, when
    %                   its New has several pairs. Default is true.
    %            'OwnerStep' - The block size [pix] of the grid on which the
    %                   owned parts are evaluated. Default is 16.
    %            'Margin' - The margin [pix] of the working box around the
    %                   owned box. Default is 64.
    % Output : - An AstroZOGY object array, one element per kept pair (the
    %            rows of PairInfo with Keep true, in their order).
    %          - PairInfo: the RefMap table with the added columns:
    %            .Keep - true if the pair is kept.
    %            .NewIsRef - true if the New is its own Ref.
    %            .RefComplete - true if the Ref has a PSF and a Mask.
    %            .Unowned - true if the pair owns nothing.
    %            .iAD - Index of the pair in the AstroZOGY array (NaN if
    %                   not kept).
    %            .OwnedFrac - Fraction of the New owned by the pair.
    %            .OwnedBlocks - The owned block mask: a logical matrix of
    %                   ceil(Ny/OwnerStep) x ceil(Nx/OwnerStep), true for the
    %                   owned blocks; empty if the pair owns the whole New.
    %            .OwnerStep - The block size [pix].
    %            .OwnedBox - [Xmin Xmax Ymin Ymax] of the owned part [pix]
    %                   (NaN if the pair owns nothing).
    %            .WorkBox - The owned box with the margin, within the New.
    %          - Info: a structure of arrays, one element per New image:
    %            .NPairs - Number of kept pairs.
    %            .NotCoveredFrac - Fraction of the New not covered by any
    %                   kept reference (NaN if the New has no kept pair).
    %            .NotOwnedFrac - Fraction of the New covered by a reference
    %                   but owned by none (the pieces below 'MinOwnedPix').
    %            .Msg - A string message.
    % Author : Dana Kovaleva (Nov 2026)
    % Example: RefMap = pipeline.last.reference.findRefsForNew(New, RefPath);
    %          [Ref, RefMap] = pipeline.last.reference.readRefs(RefMap);
    %          [AD, PairInfo] = pipeline.generic.makeDiffPairs(New, Ref, RefMap);
    %          % several references per New
    %          RefMap = pipeline.last.reference.findRefsForNew(New, '/Data/refs_pII/out', 'Layout','grid', 'Mode','all');
    %          [Ref, RefMap] = pipeline.last.reference.readRefs(RefMap);
    %          [AD, PairInfo] = pipeline.generic.makeDiffPairs(New, Ref, RefMap, 'OwnerRule','centerorder', 'MinOwnedPix',1e5);

    arguments
        New AstroImage
        Ref AstroImage
        RefMap table
        Args.RejectNewIsRef logical      = true;
        Args.RejectIncompleteRef logical = true;
        Args.CopyShared logical          = true;
        Args.OwnerRule                   = 'centerorder';
        Args.MinOwnedPix                 = 1e5;
        Args.DropUnowned logical         = true;
        Args.OwnerStep                   = 16;
        Args.Margin                      = 64;
    end

    Npair = height(RefMap);
    Nnew  = numel(New);
    PairInfo = RefMap;
    PairInfo.Keep        = true(Npair,1);
    PairInfo.NewIsRef    = false(Npair,1);
    PairInfo.RefComplete = true(Npair,1);
    PairInfo.Unowned     = false(Npair,1);
    PairInfo.iAD         = nan(Npair,1);
    PairInfo.OwnedFrac   = zeros(Npair,1);
    PairInfo.OwnedBlocks = cell(Npair,1);
    PairInfo.OwnerStep   = repmat(Args.OwnerStep, Npair, 1);
    PairInfo.OwnedBox    = nan(Npair,4);
    PairInfo.WorkBox     = nan(Npair,4);
    if ismember('RefIsBackgroundSubtracted', RefMap.Properties.VariableNames)
        RefIsBS = RefMap.RefIsBackgroundSubtracted;
    else
        RefIsBS = false(Npair,1);
    end

    Info.NPairs         = zeros(size(New));
    Info.NotCoveredFrac = nan(size(New));
    Info.NotOwnedFrac   = nan(size(New));
    Info.Msg            = strings(size(New));

    % The checks of pipelineII
    for Ipair=1:1:Npair
        NewI = New(RefMap.iNew(Ipair));
        RefI = Ref(RefMap.iRef(Ipair));
        PairInfo.RefComplete(Ipair) = ~isempty(RefI.PSF) && ~isempty(RefI.Mask);
        PairInfo.NewIsRef(Ipair)    = isSameFile(NewI.ImageData.FileName, RefI.ImageData.FileName);
    end
    if Args.RejectIncompleteRef
        PairInfo.Keep = PairInfo.Keep & PairInfo.RefComplete;
    end
    if Args.RejectNewIsRef
        PairInfo.Keep = PairInfo.Keep & ~PairInfo.NewIsRef;
    end

    % The owned part of each kept pair
    for Inew=1:1:Nnew
        IP = find(PairInfo.Keep & RefMap.iNew==Inew);
        Info.NPairs(Inew) = numel(IP);
        if numel(IP)==1
            [Ny, Nx] = New(Inew).sizeImage;
            PairInfo.OwnedFrac(IP)  = 1;
            PairInfo.OwnedBox(IP,:) = [1 Nx 1 Ny];
            PairInfo.WorkBox(IP,:)  = [1 Nx 1 Ny];
            Info.NotCoveredFrac(Inew) = 0;
            Info.NotOwnedFrac(Inew)   = 0;
        elseif numel(IP)>1
            [Frac, OwnedBox, WorkBox, Blocks, NotCovered, NotOwned] = ownedParts(New(Inew), Ref(RefMap.iRef(IP)), Args);
            PairInfo.OwnedFrac(IP)   = Frac;
            PairInfo.OwnedBox(IP,:)  = OwnedBox;
            PairInfo.WorkBox(IP,:)   = WorkBox;
            PairInfo.OwnedBlocks(IP) = Blocks;
            PairInfo.Unowned(IP)     = Frac==0;
            Info.NotCoveredFrac(Inew) = NotCovered;
            Info.NotOwnedFrac(Inew)   = NotOwned;
            if Args.DropUnowned
                PairInfo.Keep(IP(Frac==0)) = false;
            end
            Info.NPairs(Inew) = sum(PairInfo.Keep(IP));
        else
            Info.Msg(Inew) = "No kept pair";
        end
    end

    % The AstroZOGY objects, with copies of the shared images
    IKeep = find(PairInfo.Keep);
    NKeep = numel(IKeep);
    % the first pair of each New and Ref uses the object, the others a copy
    [~, FirstNew] = unique(RefMap.iNew(IKeep), 'first');
    [~, FirstRef] = unique(RefMap.iRef(IKeep), 'first');
    CopyNew = Args.CopyShared & ~ismember((1:NKeep)', FirstNew);
    CopyRef = Args.CopyShared & ~ismember((1:NKeep)', FirstRef);
    AD = AstroZOGY.empty(0,1);
    for Ik=NKeep:-1:1
        Ipair = IKeep(Ik);
        NewI = New(RefMap.iNew(Ipair));
        RefI = Ref(RefMap.iRef(Ipair));
        if CopyNew(Ik)
            NewI = NewI.copy;
        end
        if CopyRef(Ik)
            RefI = RefI.copy;
        end
        AD(Ik,1) = AstroZOGY(NewI, RefI);
        AD(Ik).RefIsBackgroundSubtracted = RefIsBS(Ipair);
        PairInfo.iAD(Ipair) = Ik;
    end
end


function Result = isSameFile(NewFileName, RefFileName)
    % true if the New and Ref file names are the same, as in pipelineII:
    % the names generated from the parsed file names, with the FileType
    % reduced to its first extension
    Result = false;
    if ~isempty(NewFileName) && ~isempty(RefFileName)
        FN = AstroFileName.parseString2AstroFileName(NewFileName);
        FN.FileType = extractBefore(FN.FileType + ".", ".");
        FR = AstroFileName.parseString2AstroFileName(RefFileName);
        FR.FileType = extractBefore(FR.FileType + ".", ".");
        NewName = FN.genFile;
        RefName = FR.genFile;
        Result = NewName(1) == RefName(1);
    end
end


function [Frac, OwnedBox, WorkBox, Blocks, NotCovered, NotOwned] = ownedParts(NewI, Refs, Args)
    % The owned part of each Ref in one New, on a grid of blocks of the New
    % (see 'OwnerRule'); a block is covered by a Ref if its center is
    % inside the Ref
    Step = Args.OwnerStep;
    [Ny, Nx] = NewI.sizeImage;
    Xc = (Step/2 : Step : Nx).';
    Yc = (Step/2 : Step : Ny).';
    if Xc(end) < Nx-Step/2
        Xc = [Xc; Xc(end)+Step];
    end
    if Yc(end) < Ny-Step/2
        Yc = [Yc; Yc(end)+Step];
    end
    [X, Y] = meshgrid(Xc, Yc);
    % the pixel area of each block (the last row and column may be partial)
    Wx = min(Xc+Step/2, Nx) - (Xc-Step/2);
    Wy = min(Yc+Step/2, Ny) - (Yc-Step/2);
    Area = Wy .* Wx.';
    Area = Area(:);
    [RA, Dec] = NewI.WCS.xy2sky(X(:), Y(:), 'OutUnits','deg');
    [RAn, Decn] = NewI.WCS.xy2sky((Nx+1)/2, (Ny+1)/2, 'OutUnits','deg');

    Nref = numel(Refs);
    Dist   = inf(numel(X), Nref);
    Covers = false(numel(X), Nref);
    CenterDist = zeros(Nref,1);
    for Iref=1:1:Nref
        [NyR, NxR] = Refs(Iref).sizeImage;
        [XR, YR] = Refs(Iref).WCS.sky2xy(RA, Dec, 'InUnits','deg');
        Covers(:,Iref) = XR>=0.5 & XR<=NxR+0.5 & YR>=0.5 & YR<=NyR+0.5;
        [RA0, Dec0] = Refs(Iref).WCS.xy2sky((NxR+1)/2, (NyR+1)/2, 'OutUnits','deg');
        D = celestial.coo.sphere_dist(RA, Dec, RA0, Dec0, 'deg');
        D(~Covers(:,Iref)) = Inf;
        Dist(:,Iref) = D;
        CenterDist(Iref) = celestial.coo.sphere_dist(RAn, Decn, RA0, Dec0, 'deg');
    end

    switch lower(Args.OwnerRule)
        case 'centerorder'
            [~, Order] = sort(CenterDist);
        case 'areaorder'
            [~, Order] = sort(Covers.' * Area, 'descend');
        case 'nearest'
            Order = [];
        otherwise
            error('makeDiffPairs:OwnerRule', 'Unknown OwnerRule %s', Args.OwnerRule);
    end

    % the owners, without the pieces below MinOwnedPix, the smallest removed first
    Active = true(Nref,1);
    Done = false;
    while ~Done
        Owner = findOwner(Dist, Covers, Order, Active);
        OwnedArea = accumarray(Owner(Owner>0), Area(Owner>0), [Nref 1]);
        Small = find(Active & OwnedArea < Args.MinOwnedPix);
        if isempty(Small)
            Done = true;
        else
            [~, Is] = min(OwnedArea(Small));
            Active(Small(Is)) = false;
        end
    end
    NotCovered = sum(Area(~any(Covers,2))) ./ (Nx*Ny);
    NotOwned   = sum(Area(any(Covers,2) & Owner==0)) ./ (Nx*Ny);

    Frac     = zeros(Nref,1);
    OwnedBox = nan(Nref,4);
    WorkBox  = nan(Nref,4);
    Blocks   = cell(Nref,1);
    Margin   = Args.Margin;
    for Iref=1:1:Nref
        Own = Owner==Iref;
        Frac(Iref)   = sum(Area(Own)) ./ (Nx*Ny);
        Blocks{Iref} = reshape(Own, size(X));
        if any(Own)
            OwnedBox(Iref,:) = [max(1, min(X(Own))-Step/2), min(Nx, max(X(Own))+Step/2), ...
                                max(1, min(Y(Own))-Step/2), min(Ny, max(Y(Own))+Step/2)];
            WorkBox(Iref,:)  = [max(1, OwnedBox(Iref,1)-Margin), min(Nx, OwnedBox(Iref,2)+Margin), ...
                                max(1, OwnedBox(Iref,3)-Margin), min(Ny, OwnedBox(Iref,4)+Margin)];
        end
    end
end


function Owner = findOwner(Dist, Covers, Order, Active)
    % The owner of each block among the active references (0 if none):
    % with Order, the first covering reference in Order; else the covering
    % reference with the nearest center
    Nblock = size(Dist,1);
    Owner = zeros(Nblock,1);
    if isempty(Order)
        Dist(:,~Active) = Inf;
        [MinDist, Owner] = min(Dist, [], 2);
        Owner(~isfinite(MinDist)) = 0;
    else
        Order = Order(Active(Order));
        for Io=numel(Order):-1:1
            Owner(Covers(:,Order(Io))) = Order(Io);
        end
    end
end
