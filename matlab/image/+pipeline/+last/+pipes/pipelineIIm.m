function [AD, ADc, TCL1, TCL2, Status, Info, InjResult] = pipelineIIm(VisitData, Args)
    % The modular PipelineII: image subtraction and transient search of a visit, as a chain of blocks.
    %   The same algorithm as pipeline.last.pipes.pipelineII, split into
    %   blocks; the wrapper holds the selection rules, the decisions and
    %   the Status, and each block reports in its own Info:
    %    1. pipeline.last.reference.findRefsForNew - the reference(s) of each New.
    %    2. pipeline.last.reference.readRefs - read the references.
    %    3. imProc.sub.prepSubImage - Back/Var, PSF, PSF photometry
    %       and calibration, for the references and the New images.
    %    4. imProc.sub.makeDiffPairs - one AstroZOGY per (New, Ref) pair.
    %    5. imProc.sub.registerPairs - Back/Var, Fn/Fr, registration.
    %    7. imProc.sub.subtractPairs - D, Gabor, S, Scorr, Z2.
    %    8. imProc.sub.findCandidates - the candidates.
    %    9. pipeline.last.transients.matchKnown - galaxies, stars, asteroids, comets.
    %   10. pipeline.last.transients.flagCandidates - measure, flag, meta data, calibrate.
    %   12. pipeline.last.transients.buildTCL - TCL1, cutouts, TCL2.
    %   14. imProc.sub.pairProducts - the pair keywords in the header
    %       of D, D set to zero outside the reference.
    %   15. pipeline.last.transients.saveProducts - write the pair
    %       products (Image and Mask .b2nd, PSF FITS) and TCL1
    %       (optional, 'SaveProducts').
    %    6. imProc.sub.makeInjectionList, injectSources - artificial
    %       sources (optional, 'Injection' 'realtime' or 'parallel').
    %   13. imProc.sub.evalInjection - the recovery of the
    %       artificial sources (optional).
    %   With several references per New ('RefMode','all'),
    %   each pair owns a part of its New (block 4). With 'Owned','flag'
    %   each pair keeps all its candidates inside the reference, and the
    %   column OWNED tells which pair owns each one (block 8); TCL1 has
    %   them all, and the cutouts and TCL2 only the owned ones (block 12),
    %   so block 11 is not needed. With 'Owned','cut' each pair keeps only
    %   the candidates in its owned part.
    %   With 'RefMode','nearest' and the arguments of pipelineII (in
    %   particular 'NewZP' and 'RefZP' 'PH_ZP'), the result is the same as
    %   that of pipelineII, except for the additions of the products:
    %   the columns REFID and OWNED at the end of the candidate catalogs,
    %   the pair keywords in the header of D, and D zero outside the
    %   reference ('ZeroUncovered').
    %   All the default arguments are in
    %   pipeline.last.pipes.pipelineIImDefaults, and only there: each block
    %   gets its complete set of arguments from it, never a default of its
    %   own. The final arguments of the run are returned in Info.Args.
    % Input  : - The visit directory holding the sub image coadds, or an
    %            AstroImage array of the New images.
    %          * ...,key,val,...
    %            'Defaults' - A structure like the output of
    %                   pipeline.last.pipes.pipelineIImDefaults, to run
    %                   with other defaults. If empty, pipelineIImDefaults.
    %                   Default is struct().
    %            The keys below set the values of pipelineIImDefaults named
    %            in its field Shortcuts (the block arguments are in the help
    %            of each block). If not given, or [], the value of the
    %            defaults structure is used.
    %            'RefPath' - The reference images directory ('' is
    %                   /<computer name>/data/references).
    %            'RefLayout' - 'field' | 'grid' (findRefsForNew 'Layout').
    %            'RefMode' - 'nearest' | 'all' (findRefsForNew 'Mode').
    %            'SameTelOnly', 'MaximumCenterOffset' - See findRefsForNew.
    %            'MinimumNCoadd' - A New with fewer coadded images is not
    %                   searched.
    %            'CropIDs' - If not empty, search only these crops.
    %            'OwnerRule', 'MinOwnedPix', 'Margin' - With several
    %                   references per New, the rule dividing the New
    %                   among them, the minimum owned area [pix] of a pair,
    %                   and the margin [pix] of the working box around the
    %                   owned part, see imProc.sub.makeDiffPairs.
    %            'Owned' - 'flag' | 'cut', see imProc.sub.findCandidates.
    %            'MinimumOverlapFraction' - The minimum overlap of a pair
    %                   over its owned part, see imProc.sub.registerPairs.
    %            'RefCatName' - The Gaia catalog, used if the New images
    %                   have no usable AST_CAT keyword.
    %            'GaiaCone' - The Gaia cones of the visit from pipelineI.
    %            'GaiaProperMotion' - Apply the Gaia proper motions.
    %            'RePopRefPSF', 'RePopNewPSF' - Re-populate the PSF of the
    %                   references / New images.
    %            'RefPopulatePSFArgs', 'NewPopulatePSFArgs' - populatePSF
    %                   arguments of the references / New images.
    %            'PsfPhotMethod', 'ShiftMethod' - See imProc.sub.prepSubImage.
    %            'ApplyCalibration' - Run fitPhotCalibTrans on images
    %                   without PT_SPEC (block 3) and calibrateTransients
    %                   (block 10).
    %            'NewZP', 'RefZP', 'FallbackZP' - The zero point keywords
    %                   of Fn/Fr, see imProc.sub.registerPairs.
    %            'DumpComplexPath' - See AstroZOGY.subtractionD.
    %            'PrecompKxKySize' - See imProc.sub.subtractPairs.
    %            'IncludeAstromNoise' - Scorr with the astrometric noise
    %                   term, see AstroZOGY.subtractionScorr.
    %            'SigmaAst' - The single-axis astrometric noise [pix] of
    %                   both the New and the Ref (SigmaAstNew, SigmaAstRef
    %                   of AstroZOGY.subtractionScorr).
    %            'GeoPos', 'INPOP', 'OrbEl', 'AsteroidSearchRad',
    %            'AsteroidLimMag', 'CometSearchRad', 'PixScale' - See
    %                   pipeline.last.transients.matchKnown.
    %            'FilterConfigFile', 'AddMeta' - See
    %                   pipeline.last.transients.flagCandidates.
    %            'InjectedSrcs' - [RA, Dec] [deg] of sources injected
    %                   before this pipeline (e.g. in the epochs), excluded
    %                   from the overdensity comparison of
    %                   imProc.sub.flagNonTransients.
    %            'Injection' - Artificial sources injected into the New
    %                   images after the registration:
    %                   'none' - no injection.
    %                   'realtime' - into the searched pairs themselves, so
    %                       the sources go through the run with the real
    %                       candidates; the injected candidates are removed
    %                       from the candidate lists before TCL1/TCL2 are made.
    %                   'parallel' - into copies of the pairs, searched
    %                       separately (blocks 7-10 run a second time, on the
    %                       copies); TCL1/TCL2 come from the pairs without
    %                       injection, unchanged.
    %            'InjectionList' - The table of the sources to inject (see
    %                   imProc.sub.makeInjectionList). If empty, made
    %                   by makeInjectionList.
    %            'ZeroUncovered' - Set D to zero outside the reference, with
    %                   the NaN bit in its mask, see imProc.sub.pairProducts.
    %            'SaveProducts' - Write the products of the pairs and TCL1,
    %                   see pipeline.last.transients.saveProducts.
    %            'ProductPath' - The directory of the products. If empty,
    %                   the directory of each New image.
    %            'KillDuplicates' - See pipeline.last.transients.buildTCL.
    %            'SubselectionFalse' - The FLAGS_TRANSIENT bits that remove
    %                   a candidate from TCL2 (and from the injection
    %                   recovery).
    %            'findRefsForNewArgs', 'readRefsArgs', 'prepRefArgs',
    %            'prepNewArgs', 'makeDiffPairsArgs', 'registerPairsArgs',
    %            'subtractPairsArgs', 'findCandidatesArgs', 'matchKnownArgs',
    %            'flagCandidatesArgs', 'buildTCLArgs', 'pairProductsArgs',
    %            'saveProductsArgs',
    %            'makeInjectionListArgs', 'injectSourcesArgs',
    %            'evalInjectionArgs' - Cell arrays of
    %                   additional arguments to pass to each block; they
    %                   come last, so they override all the values above
    %                   and those set at run time.
    %                   Default is {}.
    % Output : - The AstroZOGY object array of the searched pairs; the
    %            header of each has the pair keywords (REFID, FN, FR,
    %            NEW_ZP, REF_ZP, COVFRAC, OWNFRAC, NPAIRS).
    %          - The AstroZOGY cutouts of the candidates passing all filters.
    %          - TCL1: an AstroCatalog of all the candidates of the visit.
    %          - TCL2: TCL1 without the candidates failing 'SubselectionFalse'.
    %          - Status: a structure:
    %            .Msg - A message.
    %            .Success - true if the run ended normally.
    %            .NBelowMinNCoadd - Number of New images below 'MinimumNCoadd'.
    %            .NnoCatalog - Number of New images without a catalog.
    %            .NNotInCropIDs - Number of New images not in 'CropIDs'.
    %            .NNoRef - Number of searched New images without a reference.
    %            .NPairs - Number of pairs made.
    %            .NRejectedPairs - Number of pairs rejected in blocks 4-5.
    %            .NSubFailed - Number of pairs whose subtraction failed.
    %            .NCutouts - Number of cutouts.
    %          - Info: a structure with the Info of each block:
    %            .Select (one element per New: NCOADD, BelowMinNCoadd,
    %            NoCatalog, NotInCropIDs, Searched), .FindRefs, .ReadRefs,
    %            .PrepRef, .PrepNew, .MakePairs, .PairInfo, .Sub, .Find,
    %            .Match, .Flag, .TCL, .Products, .GaiaCatName, .Args (the
    %            arguments of the run, as pipelineIImDefaults), with
    %            'SaveProducts' .Files and .SaveInfo (the outputs of
    %            saveProducts), and with injection
    %            .InjList, .Inject, .InjEval (and .InjSub, .InjFind,
    %            .InjMatch, .InjFlag with 'parallel').
    %          - InjResult: the injected sources with their recovery (see
    %            imProc.sub.evalInjection); empty without injection.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [AD, ADc, TCL1, TCL2, Status, Info] = pipeline.last.pipes.pipelineIIm(VisitPath);
    %          % as pipelineII:
    %          [AD, ADc, TCL1, TCL2, Status] = pipeline.last.pipes.pipelineIIm(VisitPath, 'NewZP','PH_ZP', 'RefZP','PH_ZP');
    %          % with 100 artificial sources per New, S/N 3 to 20
    %          [~, ~, ~, ~, ~, Info, InjResult] = pipeline.last.pipes.pipelineIIm(VisitPath, 'Injection','realtime', ...
    %                  'makeInjectionListArgs',{'Nsrc',100, 'Brightness','snr', 'SNRRange',[3 20]});

    arguments
        VisitData

        Args.Defaults struct               = struct();

        % the keys of pipelineIImDefaults Shortcuts; [] -> the value of the defaults
        Args.RefPath                        = [];
        Args.RefLayout                      = [];
        Args.RefMode                        = [];
        Args.SameTelOnly                    = [];
        Args.MaximumCenterOffset            = [];
        Args.MinimumNCoadd                  = [];
        Args.CropIDs                        = [];
        Args.OwnerRule                      = [];
        Args.MinOwnedPix                    = [];
        Args.Margin                         = [];
        Args.Owned                          = [];
        Args.MinimumOverlapFraction         = [];
        Args.RefCatName                     = [];
        Args.GaiaCone                       = [];
        Args.GaiaProperMotion               = [];
        Args.RePopRefPSF                    = [];
        Args.RePopNewPSF                    = [];
        Args.RefPopulatePSFArgs             = [];
        Args.NewPopulatePSFArgs             = [];
        Args.PsfPhotMethod                  = [];
        Args.ShiftMethod                    = [];
        Args.ApplyCalibration               = [];
        Args.NewZP                          = [];
        Args.RefZP                          = [];
        Args.FallbackZP                     = [];
        Args.DumpComplexPath                = [];
        Args.PrecompKxKySize                = [];
        Args.IncludeAstromNoise             = [];
        Args.SigmaAst                       = [];
        Args.GeoPos                         = [];
        Args.INPOP                          = [];
        Args.OrbEl                          = [];
        Args.AsteroidSearchRad              = [];
        Args.AsteroidLimMag                 = [];
        Args.CometSearchRad                 = [];
        Args.PixScale                       = [];
        Args.FilterConfigFile               = [];
        Args.InjectedSrcs                   = [];
        Args.AddMeta                        = [];
        Args.Injection                      = [];
        Args.InjectionList                  = [];
        Args.ZeroUncovered                  = [];
        Args.SaveProducts                   = [];
        Args.ProductPath                    = [];
        Args.KillDuplicates                 = [];
        Args.SubselectionFalse              = [];

        Args.findRefsForNewArgs cell        = {};
        Args.readRefsArgs cell              = {};
        Args.prepRefArgs cell               = {};
        Args.prepNewArgs cell               = {};
        Args.makeDiffPairsArgs cell         = {};
        Args.registerPairsArgs cell         = {};
        Args.subtractPairsArgs cell         = {};
        Args.findCandidatesArgs cell        = {};
        Args.matchKnownArgs cell            = {};
        Args.flagCandidatesArgs cell        = {};
        Args.buildTCLArgs cell              = {};
        Args.pairProductsArgs cell          = {};
        Args.saveProductsArgs cell          = {};
        Args.makeInjectionListArgs cell     = {};
        Args.injectSourcesArgs cell         = {};
        Args.evalInjectionArgs cell         = {};
    end

    % ----- the arguments of the run: the defaults, then the keys given -----
    P = setArguments(Args);

    % ----- outputs and Status -----
    Status.Msg             = 'Uncontrolled exit.';
    Status.Success         = false;
    Status.NBelowMinNCoadd = 0;
    Status.NnoCatalog      = 0;
    Status.NNotInCropIDs   = 0;
    Status.NNoRef          = 0;
    Status.NPairs          = 0;
    Status.NRejectedPairs  = 0;
    Status.NSubFailed      = 0;
    Status.NCutouts        = 0;
    Info = struct();
    Info.Args = P;
    InjResult = table();
    Injection = P.Wrapper.Injection;
    if ~any(strcmpi(Injection, {'none','realtime','parallel'}))
        error('pipelineIIm:Injection', 'Unknown Injection %s', Injection);
    end
    DoInject = ~strcmpi(Injection, 'none');

    AD   = AstroZOGY();
    ADc  = AstroZOGY();
    TCL1 = AstroCatalog();
    TCL2 = AstroCatalog();

    % ----- paths -----
    if isempty(P.Wrapper.RefPath)
        RefPath = strcat('/', tools.os.get_computer, '/data/references');
    else
        RefPath = P.Wrapper.RefPath;
    end
    if ~isfolder(RefPath)
        Status.Msg = 'RefPath directory not found, exiting.';
        return
    end

    % ----- 0. the New images -----
    if ischar(VisitData) || isstring(VisitData)
        if ~isfolder(VisitData)
            Status.Msg = 'VisitData directory not found, exiting.';
            return
        end
        FNnew = AstroFileName.dir(strcat(VisitData, '/LAST*coadd_Image_1.fits'));
        if FNnew.nFiles==0
            New = AstroImage;
        else
            New = AstroImage.readFileNamesObj(FNnew, 'Path', VisitData);
        end
    else
        New = VisitData;
    end
    New = New(~New.isemptyImage);
    Nnew = numel(New);
    if Nnew==0
        Status.Msg = 'All New images are empty.';
        return
    end

    % the Gaia catalog of the visit: AST_CAT of the New images, else RefCatName
    AstCat = strings(1, Nnew);
    for Inew=1:1:Nnew
        Val = New(Inew).HeaderData.getVal('AST_CAT');
        if ischar(Val) || isstring(Val)
            AstCat(Inew) = strtrim(string(Val));
        end
    end
    AstCat = unique(AstCat(AstCat~="" & AstCat~="USER"));
    if isempty(AstCat)
        GaiaCatName = P.Wrapper.RefCatName;
    elseif isscalar(AstCat)
        GaiaCatName = char(AstCat);
    else
        error('pipelineIIm:MixedRefCat', ...
              'The New images name %d astrometric catalogs in AST_CAT (%s) - one Gaia catalog per visit is expected', ...
              numel(AstCat), strjoin(AstCat, ', '));
    end
    Info.GaiaCatName = GaiaCatName;
    % the Gaia catalog of the visit goes to every block that uses one
    P.matchKnown.GaiaCatName = GaiaCatName;
    P = pipeline.last.pipes.pipelineIImSetArg(P, 'subtractPairs.subtractionSArgs.smearTemplateArgs.StarCatName', GaiaCatName);
    Info.Args = P;
    KV = kvAll(P);

    % the New images to search (the rules of pipelineII)
    Sel.NCOADD         = nan(Nnew,1);
    Sel.BelowMinNCoadd = false(Nnew,1);
    Sel.NoCatalog      = false(Nnew,1);
    Sel.NotInCropIDs   = false(Nnew,1);
    for Inew=1:1:Nnew
        Sel.NCOADD(Inew)         = New(Inew).HeaderData.getVal('NCOADD');
        Sel.BelowMinNCoadd(Inew) = Sel.NCOADD(Inew) < P.Wrapper.MinimumNCoadd;
        Sel.NoCatalog(Inew)      = New(Inew).isemptyCatalog || ~New(Inew).CatData.isColumn('RA');
        if ~isempty(P.Wrapper.CropIDs)
            Sel.NotInCropIDs(Inew) = ~ismember(New(Inew).HeaderData.getVal('CROPID'), P.Wrapper.CropIDs);
        end
    end
    Sel.Searched = ~Sel.BelowMinNCoadd & ~Sel.NoCatalog & ~Sel.NotInCropIDs;
    Info.Select = Sel;
    Status.NBelowMinNCoadd = sum(Sel.BelowMinNCoadd);
    Status.NnoCatalog      = sum(~Sel.BelowMinNCoadd & Sel.NoCatalog);
    Status.NNotInCropIDs   = sum(~Sel.BelowMinNCoadd & ~Sel.NoCatalog & Sel.NotInCropIDs);
    if Status.NBelowMinNCoadd == Nnew
        Status.Msg = 'All new images below required amount of NCOADD.';
        return
    end
    New = New(Sel.Searched);
    if isempty(New)
        Status.Msg = 'No New image to search.';
        return
    end

    % ----- 1-2. references -----
    [RefMap, Info.FindRefs] = pipeline.last.reference.findRefsForNew(New, RefPath, ...
                                  KV.findRefsForNew{:}, Args.findRefsForNewArgs{:});
    Status.NNoRef = numel(New) - numel(unique(RefMap.iNew));
    if height(RefMap)==0
        Status.Msg = 'No reference images matched.';
        return
    end
    [Ref, RefMap, Info.ReadRefs] = pipeline.last.reference.readRefs(RefMap, KV.readRefs{:}, Args.readRefsArgs{:});

    % ----- 3. preparation: the complete references and the New images with a reference -----
    Nref = numel(Ref);
    PrepRef = cell(Nref,1);
    for Iref=1:1:Nref
        if Info.ReadRefs.HasPSF(Iref) && Info.ReadRefs.HasMask(Iref)
            [Ref(Iref), ~, PrepRef{Iref}] = imProc.sub.prepSubImage(Ref(Iref), KV.prepRef{:}, ...
                    'IsBackgroundSubtracted',Info.ReadRefs.RefIsBackgroundSubtracted(Iref), ...
                    'CatName',GaiaCatName, Args.prepRefArgs{:});
        end
    end
    Info.PrepRef = PrepRef;
    INewRef = unique(RefMap.iNew);
    [New(INewRef), ~, Info.PrepNew] = imProc.sub.prepSubImage(New(INewRef), KV.prepNew{:}, ...
            'CatName',GaiaCatName, Args.prepNewArgs{:});

    % ----- 4-5. pairs and registration -----
    [AD, PairInfo, Info.MakePairs] = imProc.sub.makeDiffPairs(New, Ref, RefMap, ...
                                         KV.makeDiffPairs{:}, Args.makeDiffPairsArgs{:});
    clear Ref;
    Status.NPairs = height(PairInfo);
    if isempty(AD)
        Status.Msg = 'All AstroDiffs are empty.';
        AD = AstroZOGY();
        Info.PairInfo = PairInfo;
        return
    end
    [AD, PairInfo] = imProc.sub.registerPairs(AD, PairInfo, KV.registerPairs{:}, Args.registerPairsArgs{:});
    Info.PairInfo = PairInfo;
    Status.NRejectedPairs = sum(~PairInfo.Keep);
    if isempty(AD)
        Status.Msg = sprintf('No pair left after the registration checks (%d below the minimum overlap, %d without PSF, %d with non-finite Fn/Fr).', ...
                             sum(PairInfo.LowOverlap), sum(~PairInfo.HasPSF), sum(~PairInfo.FnFrFinite));
        AD = AstroZOGY();
        return
    end

    % ----- 6. injection -----
    if DoInject
        if isempty(P.Wrapper.InjectionList)
            [InjCat, Info.InjList] = imProc.sub.makeInjectionList(AD, PairInfo, KV.makeInjectionList{:}, ...
                                         Args.makeInjectionListArgs{:});
        else
            InjCat = P.Wrapper.InjectionList;
        end
        [ADinj, Info.Inject] = imProc.sub.injectSources(AD, InjCat, KV.injectSources{:}, ...
                                   'CreateNewObj',strcmpi(Injection,'parallel'), Args.injectSourcesArgs{:});
        InjRADec = [InjCat.RA InjCat.Dec];
        if strcmpi(Injection, 'realtime')
            AD = ADinj;
            clear ADinj;
        end
    else
        InjRADec = zeros(0,2);
    end

    % ----- 7-10. subtraction and candidates -----
    if strcmpi(Injection, 'parallel')
        % loaded once for the two searches (as in matchKnown)
        if isempty(P.matchKnown.INPOP)
            P.matchKnown.INPOP = celestial.INPOP;
            P.matchKnown.INPOP.populateAll;
        end
        if isempty(P.matchKnown.OrbEl)
            P.matchKnown.OrbEl = celestial.OrbitalEl.loadSolarSystem('merge');
        end
        KV = kvAll(P);
    end
    if strcmpi(Injection, 'realtime')
        InjectedSrcs = [P.flagCandidates.InjectedSrcs; InjRADec];
    else
        InjectedSrcs = P.flagCandidates.InjectedSrcs;
    end
    PairInfoReg = PairInfo;   % the pairs after the registration
    [AD, PairInfo, Failed, Info.Sub, Info.Find, Info.Match, Info.Flag] = searchPairs(AD, PairInfo, KV, Args, InjectedSrcs);
    Info.PairInfo = PairInfo;
    Status.NSubFailed = sum(Failed);

    % ----- 13. injection evaluation -----
    if DoInject
        if strcmpi(Injection, 'realtime')
            InjCat = renumberInj(InjCat, Failed);
            [InjResult, AD, Info.InjEval] = imProc.sub.evalInjection(AD, InjCat, KV.evalInjection{:}, ...
                                                'RemoveInjected',true, Args.evalInjectionArgs{:});
        else
            [ADinj, ~, FailedInj, Info.InjSub, Info.InjFind, Info.InjMatch, Info.InjFlag] = searchPairs(ADinj, PairInfoReg, KV, Args, ...
                                                                                       [P.flagCandidates.InjectedSrcs; InjRADec]);
            InjCat = renumberInj(InjCat, FailedInj);
            [InjResult, ~, Info.InjEval] = imProc.sub.evalInjection(ADinj, InjCat, KV.evalInjection{:}, ...
                                               'RemoveInjected',false, Args.evalInjectionArgs{:});
            clear ADinj;
        end
    end

    if isempty(AD)
        Status.Msg = 'The subtraction failed for all pairs.';
        AD = AstroZOGY();
        return
    end

    % ----- 12. output products -----
    [TCL1, ADc, TCL2, Info.TCL] = pipeline.last.transients.buildTCL(AD, KV.buildTCL{:}, Args.buildTCLArgs{:});
    Status.NCutouts = Info.TCL.NCutouts;

    % ----- 14. the stored products of the pairs -----
    [AD, Info.Products] = imProc.sub.pairProducts(AD, PairInfo, KV.pairProducts{:}, Args.pairProductsArgs{:});

    % ----- 15. write the products (optional) -----
    if P.Wrapper.SaveProducts
        [Info.Files, Info.SaveInfo] = pipeline.last.transients.saveProducts(AD, TCL1, KV.saveProducts{:}, ...
                                          Args.saveProductsArgs{:});
    end

    Status.Msg = sprintf('Succesful exit, %d transient(s) found.', Status.NCutouts);
    if Status.NnoCatalog>0
        Status.Msg = sprintf('%s %d New image(s) without a catalog skipped (issue #1364).', Status.Msg, Status.NnoCatalog);
    end
    Status.Success = true;
end


function [AD, PairInfo, Failed, InfoSub, InfoFind, InfoMatch, InfoFlag] = searchPairs(AD, PairInfo, KV, Args, InjectedSrcs)
    % Blocks 7-10: subtraction, candidates, matching to known objects, flags;
    % the pairs whose subtraction failed are dropped and PairInfo.iAD renumbered
    [AD, InfoSub] = imProc.sub.subtractPairs(AD, KV.subtractPairs{:}, Args.subtractPairsArgs{:});
    Failed = InfoSub.Failed;
    AD = AD(~Failed);
    NewIAD = nan(numel(Failed),1);
    NewIAD(~Failed) = (1:numel(AD))';
    InAD = isfinite(PairInfo.iAD);
    PairInfo.iAD(InAD) = NewIAD(PairInfo.iAD(InAD));

    InfoFind  = struct();
    InfoMatch = struct();
    InfoFlag  = struct();
    if ~isempty(AD)
        [AD, InfoFind]  = imProc.sub.findCandidates(AD, KV.findCandidates{:}, 'PairInfo',PairInfo, ...
                                                    Args.findCandidatesArgs{:});
        [AD, InfoMatch] = pipeline.last.transients.matchKnown(AD, KV.matchKnown{:}, Args.matchKnownArgs{:});
        [AD, InfoFlag]  = pipeline.last.transients.flagCandidates(AD, KV.flagCandidates{:}, ...
                              'InjectedSrcs',InjectedSrcs, Args.flagCandidatesArgs{:});
    end
end


function InjCat = renumberInj(InjCat, Failed)
    % The injected sources of the pairs whose subtraction failed are dropped
    % and iAD renumbered
    NewIAD = nan(numel(Failed),1);
    NewIAD(~Failed) = (1:sum(~Failed))';
    InjCat.iAD = NewIAD(InjCat.iAD);
    InjCat = InjCat(isfinite(InjCat.iAD),:);
end


function P = setArguments(Args)
    % The arguments of the run: the defaults structure ('Defaults', or
    % pipelineIImDefaults), then each Shortcuts key given (not []) written to
    % all the paths it sets
    if isempty(fieldnames(Args.Defaults))
        P = pipeline.last.pipes.pipelineIImDefaults;
    else
        P = Args.Defaults;
    end
    Keys = fieldnames(P.Shortcuts);
    for Ikey=1:1:numel(Keys)
        Val = Args.(Keys{Ikey});
        % a numeric [] is the "not given" value
        if ~(isnumeric(Val) && isempty(Val))
            Paths = P.Shortcuts.(Keys{Ikey});
            for Ipath=1:1:numel(Paths)
                P = pipeline.last.pipes.pipelineIImSetArg(P, Paths{Ipath}, Val);
            end
        end
    end
end


function KV = kvAll(P)
    % The key,val cell of each block of the arguments structure, to pass to
    % the blocks
    Blocks = setdiff(fieldnames(P), {'Wrapper','RuntimeArgs','Shortcuts'}, 'stable');
    for Iblock=1:1:numel(Blocks)
        KV.(Blocks{Iblock}) = namedargs2cell(P.(Blocks{Iblock}));
    end
end
