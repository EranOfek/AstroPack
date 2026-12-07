function [AD, ADc, TCL1, TCL2, Status, Info] = pipelineIIm(VisitData, Args)
    % The modular PipelineII: image subtraction and transient search of a visit, as a chain of blocks.
    %   The same algorithm as pipeline.last.pipes.pipelineII, split into
    %   blocks; the wrapper holds the selection rules, the decisions and
    %   the Status, and each block reports in its own Info:
    %    1. pipeline.last.reference.findRefsForNew - the reference(s) of each New.
    %    2. pipeline.last.reference.readRefs - read the references.
    %    3. pipeline.generic.prepSubImage - Back/Var, PSF, PSF photometry
    %       and calibration, for the references and the New images.
    %    4. pipeline.generic.makeDiffPairs - one AstroZOGY per (New, Ref) pair.
    %    5. pipeline.generic.registerPairs - Back/Var, Fn/Fr, registration.
    %    7. pipeline.generic.subtractPairs - D, Gabor, S, Scorr, Z2.
    %    8. pipeline.generic.findCandidates - the candidates.
    %    9. pipeline.last.transients.matchKnown - galaxies, stars, asteroids, comets.
    %   10. pipeline.generic.flagCandidates - measure, flag, meta data, calibrate.
    %   12. pipeline.last.transients.buildTCL - TCL1, cutouts, TCL2.
    %   Blocks 6 (injection) and 13 (injection evaluation) are not
    %   written yet. With several references per New ('RefMode','all'),
    %   each pair owns a part of its New (block 4) and keeps only the
    %   candidates in it (block 8), so the lists of the pairs do not
    %   overlap and block 11 is not needed.
    %   With 'RefMode','nearest' and the arguments of pipelineII (in
    %   particular 'NewZP' and 'RefZP' 'PH_ZP'), the result is the same as
    %   that of pipelineII.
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
    %                   pipeline.generic.makeDiffPairs. Default is 'centerorder'.
    %            'MinOwnedPix' - The minimum owned area [pix] of a pair, see
    %                   pipeline.generic.makeDiffPairs. Default is 1e5.
    %            'SameTelOnly' - Default is false.
    %            'MaximumCenterOffset' - The maximum distance between the
    %                   New and Ref centers [deg]. Default is 0.86.
    %            'MinimumNCoadd' - A New with fewer coadded images is not
    %                   searched. Default is 18.
    %            'CropIDs' - If not empty, search only these crops.
    %                   Default is [].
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
    %            'FallbackZP' - See pipeline.generic.registerPairs.
    %                   Default is 'PH_ZP'.
    %            'DumpComplexPath' - See AstroZOGY.subtractionD. Default is ''.
    %            'PrecompKxKySize' - See pipeline.generic.subtractPairs.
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
    %            'InjectedSrcs' - Default is [].
    %            'AddMeta' - Default is true.
    %            'KillDuplicates' - Default is true.
    %            'SubselectionFalse' - The FLAGS_TRANSIENT bits that remove
    %                   a candidate from TCL2. Default is {'BadPixelHard',
    %                   'LIMMAG', 'Negative', 'Overdensity', 'PVDist',
    %                   'Streak', 'PSFShape'}.
    %            'findRefsForNewArgs', 'readRefsArgs', 'prepRefArgs',
    %            'prepNewArgs', 'makeDiffPairsArgs', 'registerPairsArgs',
    %            'subtractPairsArgs', 'findCandidatesArgs', 'matchKnownArgs',
    %            'flagCandidatesArgs', 'buildTCLArgs' - Cell arrays of
    %                   additional arguments to pass to each block; they
    %                   come last, so they override the arguments above.
    %                   Default is {}.
    % Output : - The AstroZOGY object array of the searched pairs.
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
    %            .Match, .Flag, .TCL, and .GaiaCatName.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [AD, ADc, TCL1, TCL2, Status, Info] = pipeline.last.pipes.pipelineIIm(VisitPath);
    %          % as pipelineII:
    %          [AD, ADc, TCL1, TCL2, Status] = pipeline.last.pipes.pipelineIIm(VisitPath, 'NewZP','PH_ZP', 'RefZP','PH_ZP');

    arguments
        VisitData

        Args.RefPath                       = '';
        Args.RefLayout                     = 'field';
        Args.RefMode                       = 'nearest';
        Args.OwnerRule                     = 'centerorder';
        Args.MinOwnedPix                   = 1e5;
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
        Args.AddMeta logical               = true;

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
            [Ref(Iref), ~, PrepRef{Iref}] = pipeline.generic.prepSubImage(Ref(Iref), ...
                    'IsBackgroundSubtracted',Info.ReadRefs.RefIsBackgroundSubtracted(Iref), ...
                    'RePopPSF',Args.RePopRefPSF, 'populatePSFArgs',Args.RefPopulatePSFArgs, ...
                    'PsfPhotMethod',Args.PsfPhotMethod, 'ShiftMethod',Args.ShiftMethod, ...
                    'CatName',GaiaCatName, 'GaiaCone',Args.GaiaCone, 'GaiaProperMotion',Args.GaiaProperMotion, ...
                    'Calibrate',Args.ApplyCalibration, Args.prepRefArgs{:});
        end
    end
    Info.PrepRef = PrepRef;
    INewRef = unique(RefMap.iNew);
    [New(INewRef), ~, Info.PrepNew] = pipeline.generic.prepSubImage(New(INewRef), ...
            'RePopPSF',Args.RePopNewPSF, 'populatePSFArgs',Args.NewPopulatePSFArgs, ...
            'PsfPhotMethod',Args.PsfPhotMethod, 'ShiftMethod',Args.ShiftMethod, ...
            'CatName',GaiaCatName, 'GaiaCone',Args.GaiaCone, 'GaiaProperMotion',Args.GaiaProperMotion, ...
            'Calibrate',Args.ApplyCalibration, Args.prepNewArgs{:});

    % ----- 4-5. pairs and registration -----
    [AD, PairInfo, Info.MakePairs] = pipeline.generic.makeDiffPairs(New, Ref, RefMap, ...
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
    [AD, PairInfo] = pipeline.generic.registerPairs(AD, PairInfo, ...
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

    % ----- 7. subtraction -----
    [AD, Info.Sub] = pipeline.generic.subtractPairs(AD, ...
                         'subtractionDArgs',{'DumpComplexPath',Args.DumpComplexPath}, ...
                         'subtractionSArgs',{'smearTemplateArgs',{'StarCatName',GaiaCatName, 'StarCone',Args.GaiaCone, ...
                                                                  'StarProperMotion',Args.GaiaProperMotion}}, ...
                         'PrecompKxKySize',Args.PrecompKxKySize, Args.subtractPairsArgs{:});
    Status.NSubFailed = sum(Info.Sub.Failed);
    AD = AD(~Info.Sub.Failed);
    % renumber the pairs in PairInfo
    NewIAD = nan(numel(Info.Sub.Failed),1);
    NewIAD(~Info.Sub.Failed) = (1:numel(AD))';
    InAD = isfinite(PairInfo.iAD);
    PairInfo.iAD(InAD) = NewIAD(PairInfo.iAD(InAD));
    Info.PairInfo = PairInfo;
    if isempty(AD)
        Status.Msg = 'The subtraction failed for all pairs.';
        AD = AstroZOGY();
        return
    end

    % ----- 8-10. candidates -----
    [AD, Info.Find]  = pipeline.generic.findCandidates(AD, 'PairInfo',PairInfo, Args.findCandidatesArgs{:});
    [AD, Info.Match] = pipeline.last.transients.matchKnown(AD, ...
                           'GaiaCatName',GaiaCatName, 'GaiaProperMotion',Args.GaiaProperMotion, 'PixScale',Args.PixScale, ...
                           'INPOP',Args.INPOP, 'OrbEl',Args.OrbEl, 'GeoPos',Args.GeoPos, ...
                           'AsteroidLimMag',Args.AsteroidLimMag, 'AsteroidSearchRad',Args.AsteroidSearchRad, ...
                           'CometSearchRad',Args.CometSearchRad, Args.matchKnownArgs{:});
    [AD, Info.Flag]  = pipeline.generic.flagCandidates(AD, ...
                           'FilterConfigFile',Args.FilterConfigFile, 'InjectedSrcs',Args.InjectedSrcs, ...
                           'AddMeta',Args.AddMeta, 'ApplyCalibration',Args.ApplyCalibration, Args.flagCandidatesArgs{:});

    % ----- 12. output products -----
    [TCL1, ADc, TCL2, Info.TCL] = pipeline.last.transients.buildTCL(AD, ...
                                      'KillDuplicates',Args.KillDuplicates, 'SubselectionFalse',Args.SubselectionFalse, ...
                                      Args.buildTCLArgs{:});
    Status.NCutouts = Info.TCL.NCutouts;

    Status.Msg = sprintf('Succesful exit, %d transient(s) found.', Status.NCutouts);
    if Status.NnoCatalog>0
        Status.Msg = sprintf('%s %d New image(s) without a catalog skipped (issue #1364).', Status.Msg, Status.NnoCatalog);
    end
    Status.Success = true;
end
