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
    %   references: each point of the New belongs to the reference, among
    %   those that cover it, whose center is nearest (the owner). The owned
    %   part of each pair is evaluated on a grid of blocks of the New, and
    %   reported as a fraction and a bounding box, with a working box of
    %   'Margin' pixels around it. A New with one pair owns the whole image.
    %   The function only reports the boxes; nothing is cut.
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
    %            .iAD - Index of the pair in the AstroZOGY array (NaN if
    %                   not kept).
    %            .OwnedFrac - Fraction of the New owned by the pair.
    %            .OwnedBox - [Xmin Xmax Ymin Ymax] of the owned part [pix]
    %                   (NaN if the pair owns nothing).
    %            .WorkBox - The owned box with the margin, within the New.
    %          - Info: a structure of arrays, one element per New image:
    %            .NPairs - Number of kept pairs.
    %            .NotCoveredFrac - Fraction of the New not covered by any
    %                   kept reference (NaN if the New has no kept pair).
    %            .Msg - A string message.
    % Author : Dana Kovaleva (Nov 2026)
    % Example: RefMap = pipeline.last.reference.findRefsForNew(New, RefPath);
    %          [Ref, RefMap] = pipeline.last.reference.readRefs(RefMap);
    %          [AD, PairInfo] = pipeline.generic.makeDiffPairs(New, Ref, RefMap);

    arguments
        New AstroImage
        Ref AstroImage
        RefMap table
        Args.RejectNewIsRef logical      = true;
        Args.RejectIncompleteRef logical = true;
        Args.CopyShared logical          = true;
        Args.OwnerStep                   = 16;
        Args.Margin                      = 64;
    end

    Npair = height(RefMap);
    Nnew  = numel(New);
    PairInfo = RefMap;
    PairInfo.Keep        = true(Npair,1);
    PairInfo.NewIsRef    = false(Npair,1);
    PairInfo.RefComplete = true(Npair,1);
    PairInfo.iAD         = nan(Npair,1);
    PairInfo.OwnedFrac   = zeros(Npair,1);
    PairInfo.OwnedBox    = nan(Npair,4);
    PairInfo.WorkBox     = nan(Npair,4);
    if ismember('RefIsBackgroundSubtracted', RefMap.Properties.VariableNames)
        RefIsBS = RefMap.RefIsBackgroundSubtracted;
    else
        RefIsBS = false(Npair,1);
    end

    Info.NPairs         = zeros(size(New));
    Info.NotCoveredFrac = nan(size(New));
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
        elseif numel(IP)>1
            [Frac, OwnedBox, WorkBox, NotCovered] = ownedParts(New(Inew), Ref(RefMap.iRef(IP)), Args.OwnerStep, Args.Margin);
            PairInfo.OwnedFrac(IP)  = Frac;
            PairInfo.OwnedBox(IP,:) = OwnedBox;
            PairInfo.WorkBox(IP,:)  = WorkBox;
            Info.NotCoveredFrac(Inew) = NotCovered;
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


function [Frac, OwnedBox, WorkBox, NotCovered] = ownedParts(NewI, Refs, Step, Margin)
    % The owned part of each Ref in one New, on a grid of blocks of the New:
    % each block center belongs to the Ref, among those that cover it, with
    % the nearest center
    [Ny, Nx] = NewI.sizeImage;
    Xc = (Step/2 : Step : Nx).';
    Yc = (Step/2 : Step : Ny).';
    [X, Y] = meshgrid(Xc, Yc);
    [RA, Dec] = NewI.WCS.xy2sky(X(:), Y(:), 'OutUnits','deg');

    Nref = numel(Refs);
    Dist = inf(numel(X), Nref);
    for Iref=1:1:Nref
        [NyR, NxR] = Refs(Iref).sizeImage;
        [XR, YR] = Refs(Iref).WCS.sky2xy(RA, Dec, 'InUnits','deg');
        Inside = XR>=0.5 & XR<=NxR+0.5 & YR>=0.5 & YR<=NyR+0.5;
        [RA0, Dec0] = Refs(Iref).WCS.xy2sky((NxR+1)/2, (NyR+1)/2, 'OutUnits','deg');
        D = celestial.coo.sphere_dist(RA, Dec, RA0, Dec0, 'deg');
        D(~Inside) = Inf;
        Dist(:,Iref) = D;
    end
    [MinDist, Owner] = min(Dist, [], 2);
    Owner(~isfinite(MinDist)) = 0;
    NotCovered = mean(Owner==0);

    Frac     = zeros(Nref,1);
    OwnedBox = nan(Nref,4);
    WorkBox  = nan(Nref,4);
    for Iref=1:1:Nref
        Own = Owner==Iref;
        Frac(Iref) = mean(Own);
        if any(Own)
            OwnedBox(Iref,:) = [max(1, min(X(Own))-Step/2), min(Nx, max(X(Own))+Step/2), ...
                                max(1, min(Y(Own))-Step/2), min(Ny, max(Y(Own))+Step/2)];
            WorkBox(Iref,:)  = [max(1, OwnedBox(Iref,1)-Margin), min(Nx, OwnedBox(Iref,2)+Margin), ...
                                max(1, OwnedBox(Iref,3)-Margin), min(Ny, OwnedBox(Iref,4)+Margin)];
        end
    end
end
