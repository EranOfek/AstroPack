function P = pipelineIImDefaults()
    % The default arguments of the modular PipelineII (pipelineIIm), in one place.
    %   pipeline.last.pipes.pipelineIIm starts from this structure and
    %   passes to each block its complete set of arguments, so a block is
    %   never run on a default of its own: every value that pipelineIIm
    %   uses is set here, and only here. The meaning of each argument is
    %   in the help of its block.
    %   The arguments of the functions called inside a block (the cells
    %   named '<function>Args', e.g. 'findTransientsArgs') are passed as
    %   they are; their own defaults are those of the called function.
    %   A value used by several blocks (e.g. the pixel scale) is set once
    %   at the top and copied to each block.
    % Input  : null
    % Output : - A structure with the fields:
    %            .Wrapper - The options used by the wrapper itself:
    %                   RefPath, MinimumNCoadd, CropIDs, RefCatName,
    %                   Injection, InjectionList, SaveProducts.
    %            .findRefsForNew, .readRefs, .prepRef, .prepNew,
    %            .makeDiffPairs, .registerPairs, .subtractPairs,
    %            .findCandidates, .matchKnown, .flagCandidates, .buildTCL,
    %            .pairProducts, .saveProducts, .makeInjectionList,
    %            .injectSources, .evalInjection - One structure per block
    %                   call, with all the arguments of the block (prepRef
    %                   and prepNew are the two calls of
    %                   imProc.sub.prepSubImage). A nested argument cell
    %                   is a cell of key,val pairs, as the block takes it.
    %            .RuntimeArgs - The block arguments set by the wrapper at
    %                   run time and so not listed here, as 'block.Arg'
    %                   (the Gaia catalog of the visit, PairInfo, and the
    %                   injection mode).
    %            .Shortcuts - The keys of pipelineIIm that set a value
    %                   here: Shortcuts.<Key> is a cell of the paths it
    %                   sets, 'Wrapper.<Name>' or '<block>.<Arg>[.<Arg>...]'
    %                   (the path goes into the nested key,val cells).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: P = pipeline.last.pipes.pipelineIImDefaults;
    %          P.makeDiffPairs.Margin = 32;
    %          [AD, ADc, TCL1, TCL2] = pipeline.last.pipes.pipelineIIm(VisitPath, 'Defaults',P);

    % ----- values shared by several blocks -----
    GaiaProperMotion  = true;
    ApplyCalibration  = true;
    PsfPhotMethod     = '2DGN';
    ShiftMethod       = 'fft';
    NoOverlapBit      = 'NaN';
    PixScale          = 1.25;                  % [arcsec/pix]
    GeoPos            = [35.05 30.04 415];     % [deg deg m]
    TransientBitDict  = 'BitMask.TransientsFilter.Default';
    SubselectionFalse = {'BadPixelHard', 'LIMMAG', 'Negative', 'Overdensity', 'PVDist', 'Streak', 'PSFShape'};
    % the Back/Var of prepSubImage, the same for the references and the New images
    BackVar = struct('FillBackVar',true, 'UseHeaderBackVar',true, 'HeaderBackKey','MEDBCK', 'HeaderVarKey','MEDVAR', ...
                     'BackFun',@imUtil.background.modeVar_LogHist, 'BackFunPar',{{'MinVal',30, 'MaxVal',7000}}, ...
                     'BackFunSub',@imUtil.background.modeVar_Hist, 'BackFunParSub',{{'Range',[-50,50]}}, ...
                     'BackBlock',[], 'BackOverlap',16);

    % ----- the wrapper -----
    P.Wrapper.RefPath       = '';           % '' -> /<computer name>/data/references
    P.Wrapper.MinimumNCoadd = 18;           % a New with fewer coadded images is not searched
    P.Wrapper.CropIDs       = [];           % [] -> all crops
    P.Wrapper.RefCatName    = 'GAIADR3';    % if the New images have no usable AST_CAT
    P.Wrapper.Injection     = 'none';       % 'none' | 'realtime' | 'parallel'
    P.Wrapper.InjectionList = table();      % empty -> made by makeInjectionList
    P.Wrapper.SaveProducts  = false;

    % ----- 1-2. references -----
    P.findRefsForNew = struct('Layout','field', 'Mode','nearest', 'MaximumCenterOffset',0.86, 'MinOverlapFrac',0, ...
                              'SameTelOnly',false, 'RefTable',[], 'RefTableName','LAST_RefIm_Grid_v3.mat', ...
                              'GridFileTemplate','*_sci_*_Image_1.fits');
    P.readRefs = struct('AddProduct',{{'Mask','Cat','PSF'}}, 'KeyZP','PT_ZP', 'Warn',false);

    % ----- 3. preparation of the references and the New images -----
    Prep = struct('IsBackgroundSubtracted',false, 'RePopPSF',true, 'PsfPhotMethod',PsfPhotMethod, ...
                  'ShiftMethod',ShiftMethod, 'GaiaCone',[], 'GaiaProperMotion',GaiaProperMotion, ...
                  'Calibrate',ApplyCalibration, 'KeyZP','PT_ZP', 'RecalibrateNoZP',true);
    Prep = mergeStruct(BackVar, Prep);
    % the references: the uniPSF defaults (IsBackgroundSubtracted is set per reference by readRefs)
    P.prepRef = Prep;
    P.prepRef.populatePSFArgs = {'Method','new'};
    % the New images: the pinned pre-uniPSF recipe of pipelineII
    P.prepNew = Prep;
    P.prepNew.populatePSFArgs = {'SmoothWings', false, 'SuppressWidth', 3, 'RadiusPSF', 8, ...
                                 'CropByQuantile', true, 'Quantile', 0.99999, 'Method', 'new', ...
                                 'WingsMethod', 'empirical', 'Annulus', [10 12], 'WingsPowerLaw', 2, ...
                                 'EllipticalWings', false, 'SkipEllipticityFallback', false};

    % ----- 4-5. pairs and registration -----
    P.makeDiffPairs = struct('RejectNewIsRef',true, 'RejectIncompleteRef',true, 'CopyShared',true, ...
                             'OwnerRule','centerorder', 'MinOwnedPix',1e5, 'DropUnowned',true, ...
                             'OwnerStep',16, 'Margin',64);
    P.registerPairs = struct('estimateBackVarArgs',{{}}, 'NewZP','PT_ZP', 'RefZP','PT_ZP', 'FallbackZP','PH_ZP', ...
                             'registerArgs',{{}}, 'NoOverlapBit',NoOverlapBit, 'MinimumOverlapFraction',0.5, ...
                             'RejectLowOverlap',true, 'RejectNoFnFr',true, 'RejectNoPSF',true);

    % ----- 6. injection (with 'Injection' 'realtime' or 'parallel') -----
    P.makeInjectionList = struct('Nsrc',50, 'Brightness','mag', 'MagRange',[-3 0.5], 'SNRRange',[3 30], ...
                                 'Placement','clean', 'EdgeDist',[], ...
                                 'BadBits',{{'NaN','Interpolated','NearEdge','Hole','Negative','Saturated','DarkHighVal','CR_DeltaHT'}}, ...
                                 'RefBadBits',{{'NaN','Interpolated','NearEdge','Hole','Negative','Saturated'}}, ...
                                 'BadRadius',3, 'MinSepFWHM',3, 'NoOverlapBit',NoOverlapBit, 'KeyLimMag','LIMMAG', ...
                                 'MaxTrials',50, 'Seed',[]);
    P.injectSources = struct('AddNoise',false, 'Gain','GAIN', 'Seed',[], 'RecenterMethod','lanczos');

    % ----- 7. subtraction (StarCatName and StarCone of smearTemplate are set at run time) -----
    % Scorr with the ZOGY astrometric noise term (off in pipelineII): the New-Ref offsets of the stars
    % (~0.06 px per axis, mostly chromatic refraction) leave ~10-25 sigma in Scorr at every star with
    % S/N >= 100 without it; sigma 0.1 px per image is the AstroZOGY.subtractionScorr default
    ScorrArgs = {'IncludeAstromNoise',true, 'SigmaAstNew',0.1, 'SigmaAstRef',0.1};
    P.subtractPairs = struct('subtractionDArgs',{{'DumpComplexPath',''}}, 'ThresholdSubAssymSigma',3, ...
                             'RetryFr',false, 'RetryCriterion','OptMedianD', 'subAsFunFnArgs',{{'RangeFr',(0.8:0.02:1.2)}}, ...
                             'DoGabor',true, 'matchfilterGaborArgs',{{}}, ...
                             'subtractionSArgs',{{'smearTemplateArgs',{'StarCone',[], 'StarProperMotion',GaiaProperMotion}}}, ...
                             'DoScorr',true, 'subtractionScorrArgs',{ScorrArgs}, 'DoTranslient',true, ...
                             'PrecompKxKySize','image', 'translientArgs',{{}}, 'DoDSDF',false);

    % ----- 8-10. candidates, known objects, flags (GaiaCatName of matchKnown is set at run time) -----
    P.findCandidates = struct('findTransientsArgs',{{}}, 'Owned','flag', 'NoOverlapBit',NoOverlapBit, ...
                              'ColX','XPEAK', 'ColY','YPEAK');
    P.matchKnown = struct('MatchGalaxies',true, 'match2GalaxiesArgs',{{}}, 'MatchStars',true, ...
                          'GaiaProperMotion',GaiaProperMotion, 'StarConeMargin',300, ...
                          'StarCols',{{'RA','Dec','Epoch','Plx','ErrPlx','PMRA','ErrPMRA','PMDec','ErrPMDec', ...
                                       'radial_velocity','astrometric_excess_noise', ...
                                       'phot_bp_mean_mag','phot_rp_mean_mag','in_qso_candidates','in_galaxy_candidates'}}, ...
                          'match2StarsArgs',{{}}, 'PixScale',PixScale, 'MatchAsteroids',true, 'MatchComets',true, ...
                          'INPOP',[], 'OrbEl',[], 'GeoPos',GeoPos, 'AsteroidLimMag',21.5, ...
                          'AsteroidSearchRad',10, 'CometSearchRad',90);
    % the New PSF hard limit of the PSFShape filter also in the pairs without a PSF-residual template,
    % where flagNonTransients skips it (issue #1583); the limit is the flagNonTransients default
    P.flagCandidates = struct('measureTransientsArgs',{{}}, 'FilterConfigFile','', 'InjectedSrcs',[], ...
                              'PSFHardLimNoTemplate',true, 'SecondMomHardLim',[3.0 4.5 5.0], ...
                              'BitDictName',TransientBitDict, ...
                              'AddMeta',true, 'ApplyCalibration',ApplyCalibration);

    % ----- 12-15. output products -----
    P.buildTCL = struct('KillDuplicates',true, 'removeDuplicatesArgs',{{}}, 'MakeCutouts',true, ...
                        'cutoutTransientsArgs',{{}}, 'SubselectionFalse',{SubselectionFalse}, ...
                        'OwnedCol','OWNED', 'BitDictName',TransientBitDict);
    P.evalInjection = struct('MatchRadius',3, 'ColX','XPEAK', 'ColY','YPEAK', ...
                             'EvalCols',{{'SCORE','SN','S_CORR','FLUX_PSF','MAG_PSF','MAGERR_PSF','FLAGS_TRANSIENT'}}, ...
                             'SubselectionFalse',{SubselectionFalse}, 'BitDictName',TransientBitDict, ...
                             'BinCol','Mag', 'BinEdges',[]);
    P.pairProducts = struct('NoOverlapBit',NoOverlapBit, 'ZeroUncovered',true, 'AddHeader',true);
    P.saveProducts = struct('Path','', 'Level','coadd.zogyD', 'RefIDKey','REFID', 'SaveImage',true, ...
                            'SaveMask',true, 'SavePSF',true, 'SaveTCL1',true, 'write1Args',{{}});

    % ----- the block arguments set by the wrapper at run time -----
    P.RuntimeArgs = {'prepRef.CatName', 'prepNew.CatName', 'matchKnown.GaiaCatName', ...
                     'subtractPairs.subtractionSArgs.smearTemplateArgs.StarCatName', ...
                     'findCandidates.PairInfo', 'injectSources.CreateNewObj', 'evalInjection.RemoveInjected'};

    % ----- the keys of pipelineIIm and the values they set -----
    S.RefPath                = {'Wrapper.RefPath'};
    S.RefLayout              = {'findRefsForNew.Layout'};
    S.RefMode                = {'findRefsForNew.Mode'};
    S.SameTelOnly            = {'findRefsForNew.SameTelOnly'};
    S.MaximumCenterOffset    = {'findRefsForNew.MaximumCenterOffset'};
    S.MinimumNCoadd          = {'Wrapper.MinimumNCoadd'};
    S.CropIDs                = {'Wrapper.CropIDs'};
    S.OwnerRule              = {'makeDiffPairs.OwnerRule'};
    S.MinOwnedPix            = {'makeDiffPairs.MinOwnedPix'};
    S.Margin                 = {'makeDiffPairs.Margin'};
    S.Owned                  = {'findCandidates.Owned'};
    S.MinimumOverlapFraction = {'registerPairs.MinimumOverlapFraction'};
    S.RefCatName             = {'Wrapper.RefCatName'};
    S.GaiaCone               = {'prepRef.GaiaCone', 'prepNew.GaiaCone', ...
                                'subtractPairs.subtractionSArgs.smearTemplateArgs.StarCone'};
    S.GaiaProperMotion       = {'prepRef.GaiaProperMotion', 'prepNew.GaiaProperMotion', 'matchKnown.GaiaProperMotion', ...
                                'subtractPairs.subtractionSArgs.smearTemplateArgs.StarProperMotion'};
    S.RePopRefPSF            = {'prepRef.RePopPSF'};
    S.RePopNewPSF            = {'prepNew.RePopPSF'};
    S.RefPopulatePSFArgs     = {'prepRef.populatePSFArgs'};
    S.NewPopulatePSFArgs     = {'prepNew.populatePSFArgs'};
    S.PsfPhotMethod          = {'prepRef.PsfPhotMethod', 'prepNew.PsfPhotMethod'};
    S.ShiftMethod            = {'prepRef.ShiftMethod', 'prepNew.ShiftMethod'};
    S.ApplyCalibration       = {'prepRef.Calibrate', 'prepNew.Calibrate', 'flagCandidates.ApplyCalibration'};
    S.NewZP                  = {'registerPairs.NewZP'};
    S.RefZP                  = {'registerPairs.RefZP'};
    S.FallbackZP             = {'registerPairs.FallbackZP'};
    S.DumpComplexPath        = {'subtractPairs.subtractionDArgs.DumpComplexPath'};
    S.PrecompKxKySize        = {'subtractPairs.PrecompKxKySize'};
    S.IncludeAstromNoise     = {'subtractPairs.subtractionScorrArgs.IncludeAstromNoise'};
    S.SigmaAst               = {'subtractPairs.subtractionScorrArgs.SigmaAstNew', 'subtractPairs.subtractionScorrArgs.SigmaAstRef'};
    S.GeoPos                 = {'matchKnown.GeoPos'};
    S.INPOP                  = {'matchKnown.INPOP'};
    S.OrbEl                  = {'matchKnown.OrbEl'};
    S.AsteroidSearchRad      = {'matchKnown.AsteroidSearchRad'};
    S.AsteroidLimMag         = {'matchKnown.AsteroidLimMag'};
    S.CometSearchRad         = {'matchKnown.CometSearchRad'};
    S.PixScale               = {'matchKnown.PixScale'};
    S.FilterConfigFile       = {'flagCandidates.FilterConfigFile'};
    S.InjectedSrcs           = {'flagCandidates.InjectedSrcs'};
    S.AddMeta                = {'flagCandidates.AddMeta'};
    S.Injection              = {'Wrapper.Injection'};
    S.InjectionList          = {'Wrapper.InjectionList'};
    S.ZeroUncovered          = {'pairProducts.ZeroUncovered'};
    S.SaveProducts           = {'Wrapper.SaveProducts'};
    S.ProductPath            = {'saveProducts.Path'};
    S.KillDuplicates         = {'buildTCL.KillDuplicates'};
    S.SubselectionFalse      = {'buildTCL.SubselectionFalse', 'evalInjection.SubselectionFalse'};
    P.Shortcuts = S;
end


function S = mergeStruct(S, Add)
    % Copy the fields of Add into S
    Names = fieldnames(Add);
    for I=1:1:numel(Names)
        S.(Names{I}) = Add.(Names{I});
    end
end
