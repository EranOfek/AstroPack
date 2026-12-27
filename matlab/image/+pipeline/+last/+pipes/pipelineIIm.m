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
    % Input  : - The visit directory holding the sub image coadds, or an
    %            AstroImage array of the New images.
    %          * ...,key,val,...
    %            'RefPath' - The reference images directory. If empty,
    %                   /<computer name>/data/references. Default is ''.
    %            'RefLayout' - 'field' | 'grid', see
    %                   pipeline.last.reference.findRefsForNew.
    %                   Default is 'field'.
    %            'RefMode' - 'nearest' | 'all', see
    %                   pipeline.last.reference.findRefsForNew.
    %                   Default is 'nearest'.
    %            'OwnerRule' - With several references per New, the rule
    %                   dividing the New among them, see
    %                   imProc.sub.makeDiffPairs. Default is 'centerorder'.
    %            'MinOwnedPix' - The minimum owned area [pix] of a pair, see
    %                   imProc.sub.makeDiffPairs. Default is 1e5.
    %            'SameTelOnly' - Default is false.
    %            'MaximumCenterOffset' - The maximum distance between the
    %                   New and Ref centers [deg]. Default is 0.86.
    %            'MinimumNCoadd' - A New with fewer coadded images is not
    %                   searched. Default is 18.
    %            'CropIDs' - If not empty, search only these crops.
    %                   Default is [].
    %            'Owned' - 'flag' | 'cut': keep the candidates outside the
    %                   owned part of their pair with OWNED 0, or remove
    %                   them, see imProc.sub.findCandidates.
    %                   Default is 'flag'.
    %            'MinimumOverlapFraction' - The minimum overlap of a pair
    %                   over its owned part (the whole New with one
    %                   reference). Default is 0.5.
    %            'RefCatName' - The Gaia catalog, used if the New images
    %                   have no usable AST_CAT keyword. Default is 'GAIADR3'.
    %            'GaiaCone' - The Gaia cones of the visit from pipelineI.
    %                   Default is [].
    %            'GaiaProperMotion' - Default is true.
    %            'RePopRefPSF' - Re-populate the Ref PSF. Default is true.
    %            'RePopNewPSF' - Re-populate the New PSF. Default is true.
    %            'RefPopulatePSFArgs' - populatePSF arguments of the Ref.
    %                   Default is {'Method','new'} (the uniPSF defaults).
    %            'NewPopulatePSFArgs' - populatePSF arguments of the New.
    %                   Default is the pinned pre-uniPSF recipe of pipelineII.
    %            'PsfPhotMethod' - Default is '2DGN'.
    %            'ShiftMethod' - Default is 'fft'.
    %            'ApplyCalibration' - Run fitPhotCalibTrans on images
    %                   without PT_SPEC (block 3) and calibrateTransients
    %                   (block 10). Default is true.
    %            'NewZP', 'RefZP' - The zero point keywords of Fn/Fr.
    %                   Default is 'PT_ZP'.
    %            'FallbackZP' - See imProc.sub.registerPairs.
    %                   Default is 'PH_ZP'.
    %            'DumpComplexPath' - See AstroZOGY.subtractionD. Default is ''.
    %            'PrecompKxKySize' - See imProc.sub.subtractPairs.
    %                   Default is 'image'.
    %            'GeoPos' - Default is [35.05 30.04 415].
    %            'INPOP' - A populated celestial.INPOP. If empty, made in
    %                   matchKnown. Default is [].
    %            'OrbEl' - The asteroid orbital elements. If empty, loaded
    %                   in matchKnown. Default is [].
    %            'AsteroidSearchRad' - [arcsec]. Default is 10.
    %            'AsteroidLimMag' - Default is 21.5.
    %            'CometSearchRad' - [arcsec]. Default is 90.
    %            'PixScale' - [arcsec/pix]. Default is 1.25.
    %            'FilterConfigFile' - Default is ''.
    %            'InjectedSrcs' - [RA, Dec] [deg] of sources injected
    %                   before this pipeline (e.g. in the epochs), excluded
    %                   from the overdensity comparison of
    %                   imProc.sub.flagNonTransients. Default is [].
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
    %                   Default is 'none'.
    %            'InjectionList' - The table of the sources to inject (see
    %                   imProc.sub.makeInjectionList). If empty, made
    %                   by makeInjectionList. Default is table().
    %            'AddMeta' - Default is true.
    %            'ZeroUncovered' - Set D to zero outside the reference, with
    %                   the NaN bit in its mask, see
    %                   imProc.sub.pairProducts. Default is true.
    %            'SaveProducts' - Write the products of the pairs and TCL1,
    %                   see pipeline.last.transients.saveProducts.
    %                   Default is false.
    %            'ProductPath' - The directory of the products. If empty,
    %                   the directory of each New image. Default is ''.
    %            'KillDuplicates' - Default is true.
    %            'SubselectionFalse' - The FLAGS_TRANSIENT bits that remove
    %                   a candidate from TCL2. Default is {'BadPixelHard',
    %                   'LIMMAG', 'Negative', 'Overdensity', 'PVDist',
    %                   'Streak', 'PSFShape'}.
    %            'findRefsForNewArgs', 'readRefsArgs', 'prepRefArgs',
    %            'prepNewArgs', 'makeDiffPairsArgs', 'registerPairsArgs',
    %            'subtractPairsArgs', 'findCandidatesArgs', 'matchKnownArgs',
    %            'flagCandidatesArgs', 'buildTCLArgs', 'pairProductsArgs',
    %            'saveProductsArgs',
    %            'makeInjectionListArgs', 'injectSourcesArgs',
    %            'evalInjectionArgs' - Cell arrays of
    %                   additional arguments to pass to each block; they
    %                   come last, so they override the arguments above.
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
    %            .Match, .Flag, .TCL, .Products, .GaiaCatName, with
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

        Args.RefPath                       = '';
        Args.RefLayout                     = 'field';
        Args.RefMode                       = 'nearest';
        Args.OwnerRule                     = 'centerorder';
        Args.MinOwnedPix                   = 1e5;
        Args.Owned                         = 'flag';
        Args.SameTelOnly logical           = false;
        Args.MaximumCenterOffset           = 0.86;
        Args.MinimumNCoadd                 = 18;
        Args.CropIDs                       = [];
        Args.MinimumOverlapFraction        = 0.5;

        Args.RefCatName                    = 'GAIADR3';
        Args.GaiaCone                      = [];
        Args.GaiaProperMotion logical      = true;

        Args.RePopRefPSF logical           = true;
        Args.RePopNewPSF logical           = true;
        Args.RefPopulatePSFArgs cell       = {'Method','new'};
        Args.NewPopulatePSFArgs cell       = {'SmoothWings', false, 'SuppressWidth', 3, 'RadiusPSF', 8, ...
                                              'CropByQuantile', true, 'Quantile', 0.99999, 'Method', 'new', ...
                                              'WingsMethod', 'empirical', 'Annulus', [10 12], 'WingsPowerLaw', 2, ...
                                              'EllipticalWings', false, 'SkipEllipticityFallback', false};
        Args.PsfPhotMethod                 = '2DGN';
        Args.ShiftMethod                   = 'fft';
        Args.ApplyCalibration logical      = true;

        Args.NewZP                         = 'PT_ZP';
        Args.RefZP                         = 'PT_ZP';
        Args.FallbackZP                    = 'PH_ZP';

        Args.DumpComplexPath               = '';
        Args.PrecompKxKySize               = 'image';

        Args.GeoPos                        = [35.05 30.04 415];
        Args.INPOP                         = [];
        Args.OrbEl                         = [];
        Args.AsteroidSearchRad             = 10;
        Args.AsteroidLimMag                = 21.5;
        Args.CometSearchRad                = 90;
        Args.PixScale                      = 1.25;

        Args.FilterConfigFile              = '';
        Args.InjectedSrcs                  = [];
        Args.Injection                     = 'none';
        Args.InjectionList table           = table();
        Args.AddMeta logical               = true;
        Args.ZeroUncovered logical         = true;
        Args.SaveProducts logical          = false;
        Args.ProductPath                   = '';

        Args.KillDuplicates logical        = true;
        Args.SubselectionFalse cell        = {'BadPixelHard', 'LIMMAG', 'Negative', ...
                                              'Overdensity', 'PVDist', 'Streak', 'PSFShape'};

        Args.findRefsForNewArgs cell       = {};
        Args.readRefsArgs cell             = {};
        Args.prepRefArgs cell              = {};
        Args.prepNewArgs cell              = {};
        Args.makeDiffPairsArgs cell        = {};
        Args.registerPairsArgs cell        = {};
        Args.subtractPairsArgs cell        = {};
        Args.findCandidatesArgs cell       = {};
        Args.matchKnownArgs cell           = {};
        Args.flagCandidatesArgs cell       = {};
        Args.buildTCLArgs cell             = {};
        Args.pairProductsArgs cell         = {};
        Args.saveProductsArgs cell         = {};
        Args.makeInjectionListArgs cell    = {};
        Args.injectSourcesArgs cell        = {};
        Args.evalInjectionArgs cell        = {};
    end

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
    InjResult = table();
    if ~any(strcmpi(Args.Injection, {'none','realtime','parallel'}))
        error('pipelineIIm:Injection', 'Unknown Injection %s', Args.Injection);
    end
    DoInject = ~strcmpi(Args.Injection, 'none');

    AD   = AstroZOGY();
    ADc  = AstroZOGY();
    TCL1 = AstroCatalog();
    TCL2 = AstroCatalog();

    % ----- paths -----
    if isempty(Args.RefPath)
        RefPath = strcat('/', tools.os.get_computer, '/data/references');
    else
        RefPath = Args.RefPath;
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
        GaiaCatName = Args.RefCatName;
    elseif isscalar(AstCat)
        GaiaCatName = char(AstCat);
    else
        error('pipelineIIm:MixedRefCat', ...
              'The New images name %d astrometric catalogs in AST_CAT (%s) - one Gaia catalog per visit is expected', ...
              numel(AstCat), strjoin(AstCat, ', '));
    end
    Info.GaiaCatName = GaiaCatName;

    % the New images to search (the rules of pipelineII)
    Sel.NCOADD         = nan(Nnew,1);
    Sel.BelowMinNCoadd = false(Nnew,1);
    Sel.NoCatalog      = false(Nnew,1);
    Sel.NotInCropIDs   = false(Nnew,1);
    for Inew=1:1:Nnew
        Sel.NCOADD(Inew)         = New(Inew).HeaderData.getVal('NCOADD');
        Sel.BelowMinNCoadd(Inew) = Sel.NCOADD(Inew) < Args.MinimumNCoadd;
        Sel.NoCatalog(Inew)      = New(Inew).isemptyCatalog || ~New(Inew).CatData.isColumn('RA');
        if ~isempty(Args.CropIDs)
            Sel.NotInCropIDs(Inew) = ~ismember(New(Inew).HeaderData.getVal('CROPID'), Args.CropIDs);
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
                                  'Layout',Args.RefLayout, 'Mode',Args.RefMode, ...
                                  'MaximumCenterOffset',Args.MaximumCenterOffset, 'SameTelOnly',Args.SameTelOnly, ...
                                  Args.findRefsForNewArgs{:});
    Status.NNoRef = numel(New) - numel(unique(RefMap.iNew));
    if height(RefMap)==0
        Status.Msg = 'No reference images matched.';
        return
    end
    [Ref, RefMap, Info.ReadRefs] = pipeline.last.reference.readRefs(RefMap, 'Warn',false, Args.readRefsArgs{:});

    % ----- 3. preparation: the complete references and the New images with a reference -----
    Nref = numel(Ref);
    PrepRef = cell(Nref,1);
    for Iref=1:1:Nref
        if Info.ReadRefs.HasPSF(Iref) && Info.ReadRefs.HasMask(Iref)
            [Ref(Iref), ~, PrepRef{Iref}] = imProc.sub.prepSubImage(Ref(Iref), ...
                    'IsBackgroundSubtracted',Info.ReadRefs.RefIsBackgroundSubtracted(Iref), ...
                    'RePopPSF',Args.RePopRefPSF, 'populatePSFArgs',Args.RefPopulatePSFArgs, ...
                    'PsfPhotMethod',Args.PsfPhotMethod, 'ShiftMethod',Args.ShiftMethod, ...
                    'CatName',GaiaCatName, 'GaiaCone',Args.GaiaCone, 'GaiaProperMotion',Args.GaiaProperMotion, ...
                    'Calibrate',Args.ApplyCalibration, Args.prepRefArgs{:});
        end
    end
    Info.PrepRef = PrepRef;
    INewRef = unique(RefMap.iNew);
    [New(INewRef), ~, Info.PrepNew] = imProc.sub.prepSubImage(New(INewRef), ...
            'RePopPSF',Args.RePopNewPSF, 'populatePSFArgs',Args.NewPopulatePSFArgs, ...
            'PsfPhotMethod',Args.PsfPhotMethod, 'ShiftMethod',Args.ShiftMethod, ...
            'CatName',GaiaCatName, 'GaiaCone',Args.GaiaCone, 'GaiaProperMotion',Args.GaiaProperMotion, ...
            'Calibrate',Args.ApplyCalibration, Args.prepNewArgs{:});

    % ----- 4-5. pairs and registration -----
    [AD, PairInfo, Info.MakePairs] = imProc.sub.makeDiffPairs(New, Ref, RefMap, ...
                                         'OwnerRule',Args.OwnerRule, 'MinOwnedPix',Args.MinOwnedPix, ...
                                         Args.makeDiffPairsArgs{:});
    clear Ref;
    Status.NPairs = height(PairInfo);
    if isempty(AD)
        Status.Msg = 'All AstroDiffs are empty.';
        AD = AstroZOGY();
        Info.PairInfo = PairInfo;
        return
    end
    [AD, PairInfo] = imProc.sub.registerPairs(AD, PairInfo, ...
                         'NewZP',Args.NewZP, 'RefZP',Args.RefZP, 'FallbackZP',Args.FallbackZP, ...
                         'MinimumOverlapFraction',Args.MinimumOverlapFraction, Args.registerPairsArgs{:});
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
        if isempty(Args.InjectionList)
            [InjCat, Info.InjList] = imProc.sub.makeInjectionList(AD, PairInfo, Args.makeInjectionListArgs{:});
        else
            InjCat = Args.InjectionList;
        end
        [ADinj, Info.Inject] = imProc.sub.injectSources(AD, InjCat, ...
                                   'CreateNewObj',strcmpi(Args.Injection,'parallel'), Args.injectSourcesArgs{:});
        InjRADec = [InjCat.RA InjCat.Dec];
        if strcmpi(Args.Injection, 'realtime')
            AD = ADinj;
            clear ADinj;
        end
    else
        InjRADec = zeros(0,2);
    end

    % ----- 7-10. subtraction and candidates -----
    if strcmpi(Args.Injection, 'parallel')
        % loaded once for the two searches (as in matchKnown)
        if isempty(Args.INPOP)
            Args.INPOP = celestial.INPOP;
            Args.INPOP.populateAll;
        end
        if isempty(Args.OrbEl)
            Args.OrbEl = celestial.OrbitalEl.loadSolarSystem('merge');
        end
    end
    if strcmpi(Args.Injection, 'realtime')
        InjectedSrcs = [Args.InjectedSrcs; InjRADec];
    else
        InjectedSrcs = Args.InjectedSrcs;
    end
    PairInfoReg = PairInfo;   % the pairs after the registration
    [AD, PairInfo, Failed, Info.Sub, Info.Find, Info.Match, Info.Flag] = searchPairs(AD, PairInfo, Args, GaiaCatName, InjectedSrcs);
    Info.PairInfo = PairInfo;
    Status.NSubFailed = sum(Failed);

    % ----- 13. injection evaluation -----
    if DoInject
        if strcmpi(Args.Injection, 'realtime')
            InjCat = renumberInj(InjCat, Failed);
            [InjResult, AD, Info.InjEval] = imProc.sub.evalInjection(AD, InjCat, 'RemoveInjected',true, ...
                                                'SubselectionFalse',Args.SubselectionFalse, Args.evalInjectionArgs{:});
        else
            [ADinj, ~, FailedInj, Info.InjSub, Info.InjFind, Info.InjMatch, Info.InjFlag] = searchPairs(ADinj, PairInfoReg, Args, GaiaCatName, ...
                                                                                       [Args.InjectedSrcs; InjRADec]);
            InjCat = renumberInj(InjCat, FailedInj);
            [InjResult, ~, Info.InjEval] = imProc.sub.evalInjection(ADinj, InjCat, ...
                                               'SubselectionFalse',Args.SubselectionFalse, Args.evalInjectionArgs{:});
            clear ADinj;
        end
    end

    if isempty(AD)
        Status.Msg = 'The subtraction failed for all pairs.';
        AD = AstroZOGY();
        return
    end

    % ----- 12. output products -----
    [TCL1, ADc, TCL2, Info.TCL] = pipeline.last.transients.buildTCL(AD, ...
                                      'KillDuplicates',Args.KillDuplicates, 'SubselectionFalse',Args.SubselectionFalse, ...
                                      Args.buildTCLArgs{:});
    Status.NCutouts = Info.TCL.NCutouts;

    % ----- 14. the stored products of the pairs -----
    [AD, Info.Products] = imProc.sub.pairProducts(AD, PairInfo, 'ZeroUncovered',Args.ZeroUncovered, ...
                                                  Args.pairProductsArgs{:});

    % ----- 15. write the products (optional) -----
    if Args.SaveProducts
        [Info.Files, Info.SaveInfo] = pipeline.last.transients.saveProducts(AD, TCL1, 'Path',Args.ProductPath, ...
                                          Args.saveProductsArgs{:});
    end

    Status.Msg = sprintf('Succesful exit, %d transient(s) found.', Status.NCutouts);
    if Status.NnoCatalog>0
        Status.Msg = sprintf('%s %d New image(s) without a catalog skipped (issue #1364).', Status.Msg, Status.NnoCatalog);
    end
    Status.Success = true;
end


function [AD, PairInfo, Failed, InfoSub, InfoFind, InfoMatch, InfoFlag] = searchPairs(AD, PairInfo, Args, GaiaCatName, InjectedSrcs)
    % Blocks 7-10: subtraction, candidates, matching to known objects, flags;
    % the pairs whose subtraction failed are dropped and PairInfo.iAD renumbered
    [AD, InfoSub] = imProc.sub.subtractPairs(AD, ...
                        'subtractionDArgs',{'DumpComplexPath',Args.DumpComplexPath}, ...
                        'subtractionSArgs',{'smearTemplateArgs',{'StarCatName',GaiaCatName, 'StarCone',Args.GaiaCone, ...
                                                                 'StarProperMotion',Args.GaiaProperMotion}}, ...
                        'PrecompKxKySize',Args.PrecompKxKySize, Args.subtractPairsArgs{:});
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
        [AD, InfoFind]  = imProc.sub.findCandidates(AD, 'PairInfo',PairInfo, 'Owned',Args.Owned, ...
                                                    Args.findCandidatesArgs{:});
        [AD, InfoMatch] = pipeline.last.transients.matchKnown(AD, ...
                              'GaiaCatName',GaiaCatName, 'GaiaProperMotion',Args.GaiaProperMotion, 'PixScale',Args.PixScale, ...
                              'INPOP',Args.INPOP, 'OrbEl',Args.OrbEl, 'GeoPos',Args.GeoPos, ...
                              'AsteroidLimMag',Args.AsteroidLimMag, 'AsteroidSearchRad',Args.AsteroidSearchRad, ...
                              'CometSearchRad',Args.CometSearchRad, Args.matchKnownArgs{:});
        [AD, InfoFlag]  = pipeline.last.transients.flagCandidates(AD, ...
                              'FilterConfigFile',Args.FilterConfigFile, 'InjectedSrcs',InjectedSrcs, ...
                              'AddMeta',Args.AddMeta, 'ApplyCalibration',Args.ApplyCalibration, Args.flagCandidatesArgs{:});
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
