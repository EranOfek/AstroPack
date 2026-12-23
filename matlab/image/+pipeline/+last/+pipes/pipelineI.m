function [Status, TableRaw, AllSI, MS, Coadd, OnlyMP, JD, GaiaCone] = pipelineI(RawImageList, CI, Args)
    %
    % Output : ..., GaiaCone - A structure array (1 x sub image) of the raw
    %            Gaia cones searched by the astrometry, kept for the other
    %            Gaia consumers of the visit (issue #1348) - see the 4th
    %            output of imProc.cat.getAstrometricCatalog. [] if pipelineI
    %            failed before the astrometry.
    % Example: D.loadCalib();
    %          [AllSI, MS, Coadd, OnlyMP]=pipeline.last.pipes.pipelineI([],D.CI);

    arguments
        RawImageList                       = [];
        CI                                 = [];   
        Args.DefScale                      = 1.25;  % Default scale if WCS is empty
        Args.UseParfor                     = true;
        Args.Nworkers                      = 8;   % measured optimum for the LAST nodes: two demons
                                                  % (one per DataDir) share 64 cores, and at 8 workers
                                                  % each demon runs within 3% of its solo speed while
                                                  % only 30 cores are busy; at 16 each they saturate
                                                  % the machine and lose 35%. See issue #1263.
        Args.TempName                      = 'LAST*.fit*';
        Args.prePrepArgs                   = {}; % e.g., {'AstroImageReadArgs',{'UseMex', true}};
        Args.histAnomalyArgs               = {'CCDSEC',[1 6388 25 9600], 'OverscanSec',[6389 6422 1 9600]};
                                                 % args for prePrep's histogram-anomaly check
                                                 % (imUtil.image.histAnomaly); appended to prePrepArgs
                                                 % as {'histAnomalyArgs',...}.
                                                 % Default restricts the histogram to the LIGHTSEC
                                                 % region: the overscan strip's bias-level peak
                                                 % otherwise falsely triggers the bi-modality detector
                                                 % on dark-sky nights (issue #1216).
                                                 % Pass {'CCDSEC',[]} to restore the full-frame
                                                 % (overscan-included) histogram.
                                                 % OverscanSec: the bin width scales with the sky
                                                 % level above the overscan (issue #1179).
        Args.basicCalibArgs                = {'maskSaturatedArgs',{'DefSatLevel',60000, 'DefNonLinLevel',50000}};
                                                 % Fallback saturation/non-linearity levels [ADU] for raw
                                                 % frames whose SATURVAL/NONLIN keywords are blank (early
                                                 % 2022): without them every pixel is flagged (issue #1452).
        Args.KeyMidJD                      = 'MIDJD';

        % Sub image partitioning
        Args.SubSizeXY                     = [1716 1716]; % tested using: RR=imUtil.filter.fft_size_timing([Size Size],false,10000);
        Args.EdgesCCDSEC                   = [];
        Args.NoOverlapCCDSEC               = [];
        Args.ListCenters                   = [];
        Args.NewNoOverlap                  = [];
        Args.ExclusiveCCDSEC               = [];   % single-coverage sections in the full image frame (ORIGESEC header keyword)
        Args.NewExclusive                  = [];   % single-coverage sections (sub image frame); the Overlap bit marks their complement, i.e. the full overlap region, in all the crops covering it (issue #1180)
        Args.AddPrimary logical            = true; % add the 'primary' ownership column (imProc.cat.addPrimary) to the sub image and coadd catalogs

        %Args.backVarArgs                   = {'Method',@imUtil.background.modeVar_LogHist, 'Block',[256 256], 'MethodArgs',{{'MinVal',10, 'MaxVal',7000},{}}}; % both for single epoch and coadd
        %Args.backVarArgs                   = {'Method',@imUtil.background.modeVar_LeftHist, 'Block',[256 256], 'PoissVar',true, 'Ncoadd',1, 'RN2',13, 'MethodArgs',{{'MinVal',10, 'MaxVal',7000},{}},{}}}; % both for single epoch and coadd
        %Args.backVarArgs                   = {'Method',@imUtil.background.modeVar_LogHist, 'Block',[256 256], 'PoissVar',true, 'Ncoadd',1, 'RN2',13, 'MethodArgs',{{'MinVal',10, 'MaxVal',7000},{}}}; % both for single epoch and coadd
        Args.backVarArgs                   = {'Method',@imUtil.background.modeVar_LogHist, 'Block',[512 512], 'ExtrapMethod','linear', 'PoissVar',true, 'Ncoadd',1, 'RN2',13, 'MethodArgs',{{'MinVal',10, 'MaxVal',7000},{}}}; % both for single epoch and coadd
        %Args.backVarCoaddArgs              = {'Method',@imUtil.background.modeVar_LogHist, 'Block',[256 256], 'MethodArgs',{{'MinVal',10, 'MaxVal',7000},{}}}; % both for single epoch and coadd
        %Args.backVarCoaddArgs              = {'Method',@imUtil.background.modeVar_LeftHist, 'Block',[256 256], 'PoissVar',true, 'RN2',13, 'MethodArgs',{{'VarianceRatio',1},{}}}; % both for single epoch and coadd
        %Args.backVarCoaddArgs              = {'Method',@imUtil.background.modeVar_LogHist, 'Block',[256 256], 'PoissVar',true, 'Ncoadd',1, 'RN2',13, 'MethodArgs',{{'MinVal',10, 'MaxVal',7000},{}}}; % both for single epoch and coadd
        Args.backVarCoaddArgs              = {'Method',@imUtil.background.modeVar_LogHist, 'Block',[512 512], 'ExtrapMethod','linear', 'PoissVar',true, 'Ncoadd',1, 'RN2',13, 'MethodArgs',{{'MinVal',10, 'MaxVal',7000},{}}}; % both for single epoch and coadd

        Args.Threshold                     = [500 50 4]; %[500 50 20 4];
        Args.ColCell                       = {'XPEAK','YPEAK',...
                                              'X1', 'Y1',...
                                              'X2','Y2','XY',...
                                              'SN','BACK_IM','VAR_IM',...
                                              'BACK_ANNULUS', 'STD_ANNULUS', ...
                                              'FLUX_APER', 'FLUXERR_APER',...
                                              'MAG_APER', 'MAGERR_APER',...
                                              'FLUX_XYPEAK', 'FORCED'};
        Args.AperRadius                    = [3, 5, 6, 7];
        Args.Annulus                       = [10 12];
        Args.MomentsMethod                 = 'mex'; %'mex'; %'mex';  %'legacy'|'mex'
        Args.AperPhotMethod                = 'simple'; % 'interp';  % 'simple'|'interp'

        Args.ShiftMethod                   = 'lanczos3'; %'lanczos3';  % 'fft'|'lanczos3'
        Args.PsfPhotMethod                 = '2DGN';    % 'legacy'/'old' |'1D'|'2D'|'2DGN'

        Args.BitName       = 'Streak';
        Args.SemiWidth     = 3;
        Args.AddCurvature  = true; % false: straight mask between streak ends; true: follow St.Curve

        Args.image2subimagesArgs           = {};
        Args.multiIterExtractorArgs        = {}; %{'psfFitPhotArgs',{'Method','exp'}};
        % PSF-fit arguments of the epoch and coadd extraction. The PSF fit takes
        % its background from the median of the same ring as the aperture
        % photometry (keep BackAnnulus equal to Annulus) and its noise from the
        % variance image, instead of the background image, which sits a few
        % tenths of ADU above the local sky at faint stars (issue #1442).
        % A 'psfFitPhotArgs' given in multiIterExtractorArgs overrides this.
        Args.psfFitPhotArgs                = {'BackFromAnnulus',true, 'BackAnnulus',[10 12]};
        Args.VisitLevelWings               = false; % Phase 1 of the single-PSF scheme: measure ONE
                                                    % empirical PSF-wing shape per crop for the whole
                                                    % visit (imProc.psf.visitWingProfile pre-pass) and
                                                    % share it across the epochs' PSFs (each epoch keeps
                                                    % its own core; buildPSF re-anchors the shape onto
                                                    % it). Removes the per-epoch wing-estimation noise
                                                    % from the PSF normalization (measured ~9 mmag on the
                                                    % bright end, issue #1178 thread). Default false =
                                                    % legacy per-epoch wing calibration.
        Args.visitWingProfileArgs          = {};    % extra args for imProc.psf.visitWingProfile
        Args.SearchStreaksEpoch            = true;  % search streaks in epoch images
        Args.maskCR_Args                   = {'RemoveFromCat',true}; % <-- remove CR
        Args.MaskHole                      = true;
        Args.maskHolesArgs                 = {};
        Args.astrometryVisitSubImageArgs   = {};
        Args.AstRetryFieldID logical       = true;  % if no sub image is solved, retry the astrometry once at the FIELDID grid pointing (issue #1350)
        Args.AstRetryMinDist               = 0.3;   % [deg] retry only if the header mount pointing is farther than this from the FIELDID grid centre
        Args.FieldGridN                    = [88 30];  % celestial.grid.tile_the_sky of the LAST fields (row = FIELDID)
        Args.KeyFieldID                    = 'OBJECT';  % header keyword holding the FIELDID, possibly with a '.' extension
        Args.RefCatName char               = 'GAIADR3'; % catsHTM Gaia catalog of the visit: astrometry and BP_RP colour; pipelineII reads it back from AST_CAT. A 'CatName' in astrometryVisitSubImageArgs/AddColorArgs must match it (issue #1348)
        Args.GaiaConeRadiusFactor          = 1.35;  % the astrometric Gaia cones are searched this much wider and kept (GaiaCone output) for the other Gaia consumers of the visit - colour here, and pipelineII (issue #1348); 1.35 so the cone also covers pipelineII's smear star cut (1.2 x the crop half-diagonal)
        Args.GaiaConeCols                  = {'RA','Dec','Epoch','Plx','ErrPlx','PMRA','ErrPMRA','PMDec','ErrPMDec', ...
                                              'astrometric_excess_noise','phot_g_mean_mag','phot_g_mean_flux_over_error', ...
                                              'phot_bp_mean_mag','phot_bp_mean_flux_over_error','phot_rp_mean_mag', ...
                                              'phot_rp_mean_flux_over_error','bp_rp','radial_velocity', ...
                                              'in_qso_candidates','in_galaxy_candidates'}; % columns kept in GaiaCone (memory); a consumer needing another column searches itself
        Args.MinFracIsolated               = 0.5;   % minimum fraction of isolated reference sources - see imProc.cat.getAstrometricCatalog
        Args.AddColor logical              = true;  % attach the Gaia colour BP_RP to the epoch and coadd catalogs (issue #1289), for the colour-dependent photometric calibration of issues #1287/#1270
        Args.AddColorArgs                  = {};    % extra args for imProc.cat.addColor
        Args.AddColorEpochs logical        = false; % (AddColor only) also attach the colour to every EPOCH catalog. Default false: the colour is needed for the coadd's photometric calibration, and on the epochs it costs ~22 ms per crop per visit (4 ms inserting, 18 ms writing) plus ~4 MB, for a column nothing downstream consumes. Turning it on also puts BP_RP into the matched-sources product.
        Args.AddColorForced logical        = false; % (AddColor only) also re-attach the colour after forced photometry, so the appended forced rows carry BP_RP instead of the NaN that forcedPhotNew leaves. Costs one extra pass over the sub images that gained forced sources.
        Args.AddColorComplete logical      = true;  % (AddColor only) query Gaia directly instead of reusing the astrometric reference, which is magnitude limited (RefRangeMag + isolation cut) and leaves BP_RP empty outside that range. Costs one catsHTM cone search per sub image (~0.07 s), reused across the epochs of that sub image.
        Args.PsfRefStars logical           = true;  % build the coadd PSF only from sources at the positions of Gaia stars, in addition to the usual criteria: false sources in the halo of a very bright star make the PSF too wide (issue #1514). Uses GaiaCone, ~3 ms per sub image.
        Args.PsfRefMaxMag                  = 18;    % [G mag] (PsfRefStars only) faint limit of these stars
        % NOTE: PsfRefStars is applied to the coadds only, not to the epochs.
        % The epoch PSF is built by multiIterExtractor before the astrometry:
        % only the sources measured with it are matched to Gaia, to solve the
        % astrometry. So when the PSF stars of an epoch are selected, it has no
        % WCS yet and the pixel positions of the Gaia stars are unknown. The
        % coadd inherits the WCS of the epochs, so there they are known.
        % Applying it to the epochs requires to rebuild the PSF and to repeat
        % the source extraction after the astrometry; it can not help an epoch
        % whose astrometry failed because of the bad PSF (issue #1514).
        % The blend-screening columns of issue #1306 (BP_RP_NEAR / GAIA_DIST /
        % GAIA_NSRC) are OFF by default. To produce them, widen the match and
        % name the colour for what it then is, e.g.
        %   'AddColorArgs', {'Radius',5, 'OutCols',{'BP_RP_NEAR'}, 'AddNeighborCols',true}
        % which applies to the coadd catalogs.
        Args.forcedPhotArgs                = {};
        % Matched filters for the SN_1, SN_2 (and SN_ITER1) columns of the
        % forced rows: must be the detection filters of multiIterExtractor
        % (FindWithEmpiricalPSF=true: a Gaussian of sigma InitPsfArgs{1}(1)
        % and the PSF). {} - these columns stay NaN in forced rows.
        Args.ForcedSNTemplate cell         = {0.1, 'psf'};
        Args.ForcedSNIter1Template         = 2;   % filter of SN_ITER1 (the detection PSF)
        %--- pipeline.generic.proc2MatchedSources args ---
        Args.proc2MatchedSourcesArgs       = {};


        Args.MatchedCols                   = {'RA','Dec',...
                                              'X','Y',...
                                              'X1','Y1','X2','Y2','XY',...
                                              'SN','SN_1','SN_2','SN_ITER1',...
                                              'MAG_PSF','MAGERR_PSF','PSF_CHI2DOF','FLUX_PSF',...
                                              'MAG_APER_2','MAGERR_APER_2',...
                                              'MAG_APER_3','MAGERR_APER_3',...
                                              'MAG_APER_4','MAGERR_APER_4',...
                                              'FLUX_APER_3',...
                                              'FLAGS',...
                                              'BACK_IM','VAR_IM','BACK_ANNULUS','STD_ANNULUS',...
                                              'primary',...
                                              'FORCED'};
        Args.ColUse                        = 'FORCED';
        Args.AddUnUse                      = true;
        

        Args.matchExternal_Indiv           = true;
        Args.matchExternalArgs_Indiv       = {};
        Args.procCoaddArgs                 = {};
        Args.StackMethod                   = 'wrobust';  % 'sigmaclip';
        Args.EqualizeBack logical          = true;  % visit coadd: bring all epochs to the same sky level before the rejection (issue #1355). See pipeline.generic.procCoadd.
        Args.coadd_WRobustArgs             = {};
        Args.generateImageIDArgs           = {};
        Args.fitPhotCalibTransArgs         = {};
        Args.MagType char {mustBeMember(Args.MagType, {'lup','mag'})} = 'lup'  % flux->mag conversion for EVERY MAG_* column produced by this pipeline - the instrumental ones from the extractors (and hence the MatchedSources light curves) and the calibrated ones from fitPhotCalibTrans/applyPhotCalibShifts: 'lup' convert.luptitude (default) | 'mag' convert.magnitude (NaN for non-positive flux). PipelineDemon sets 'mag'.
        Args.NaNUncalibMag logical         = false;  % if true, NaN-fill the MAG_*/MAGERR_* columns of crops whose photometric calibration did not run (no coadd, or a crop with no relative-ZP fit), instead of leaving uncalibrated instrumental values in the products. PipelineDemon sets true.
        
        %Args.PoissVar                      = true;
        %Args.RN2                           = 12;

        Args.photometricZPArgs             = {};

        Args.LimMagArgs                    = {};
        Args.BackMagArgs                   = {};
        Args.KeyZP                         = 'PT_ZP'; % photometric ZP from fitPhotCalibTrans (propagated to AllSI via applyPhotCalibShifts)

        Args.ForcedPhotCat               = 'ForcedPhotList'; %'WDEDR3';  % UPDATE
        Args.CornersRA                   = {'RA1','RA2','RA3','RA4'};
        Args.CornersDec                  = {'DEC1','DEC2','DEC3','DEC4'};
        Args.MinNstars                   = 50;
        Args.MaxFracGrad                 = 1.5; % normal visits reach ~1.45 (issue #1372)

        Args.AddMergedCat                = true;
        Args.AddKnownAst                 = true;
        Args.GeoPos                      = [];
        Args.OrbEl                       = [];
        Args.INPOP                       = celestial.INPOP.init;
        Args.AsteroidSearchRadius        = 10;

        Args.KeysGlobalMotion            = {'GM_RATEX', 'GM_STDX', 'GM_RATEY', 'GM_STDY'};
        Args.KeyRelPhotRMS               = {'RP_MRMS','RP_MMRMS'};
        Args.KeyIDProc                   = {'ID_PROCF','ID_PROCL'}; % ID of the first and last proc images that were used to create the visit - will be written into the Coadd header

        Args.Header_addAirMassArgs       = {};
        Args.Cat_addAirMassArgs          = {};
        Args.AddSrcAM                    = true;
        
        Args.AddNdet                     = true;
        Args.NdetSearchRadius            = 1.5;  % [arcsec]
        Args.AddSpatialDensity logical   = true; % write the SPATQ* source-density quantiles to the coadd header (issue #1274)
        Args.SpatialDensityArgs          = {};   % extra args for imProc.cat.starsSpatialDensity


        Args.Logger                      = [];
        %Args.Sa

        % 
        Args.UseMex                      = true;
        
        Args.DBobj                       = [];
        Args.DB_Table_Raw                = [];

        Args.MatchMethod                 = 'mex'; % 'old'|'mex'

        Args.Status                      = [];
    end
    RAD        = 180./pi;
    ARCSEC_DEG = 3600;

    if ~isempty(Args.Status)
        Status = Args.Status;
    end
    
    Status.PipeI   = true;
    Status.ME      = [];
    Status.NfailedBack = 0;   % sub images whose background estimation failed (#1226)
    Status.NbadShiftXY = 0;   % sub image groups whose ShiftXY was unusable and were registered by WCS (#1162)
    Status.NnoPSF       = 0;  % per sub image group: epochs for which no PSF was built (#1318)
    Status.CoaddSkipped = false;  % per sub image group: too few good epochs, no coadd made (#1318)
    Status.NgoodEpoch   = 0;  % per sub image group: number of good epochs (#1318)
    Status.Nepoch       = 0;  % number of epochs in the visit (#1318)
    Status.NoRelZP      = false;  % per sub image group: relative photometric ZP could not be fitted (#1339)
    Status.NnoWCS       = 0;  % per sub image group: epochs whose astrometry failed, no-PSF/failed-background ones excluded (#1350)
    Status.AstRetry     = [];  % astrometry retry at the FIELDID grid pointing, if made (#1350)
    Status.CoaddNoWCS   = false;  % per sub image group: coadd with sources but failed astrometry, catalog dropped (#1364)
    Status.KnownAstFailed = '';   % error message if the known-asteroid matching failed; the visit is saved without it (#1410)
    %ProcessingStep = 11;

    if isempty(RawImageList)
        % mainly for debuging/manual purposses - read file from current dir:
        Files = dir(Args.TempName);
        Nfile = numel(Files);
        if Nfile==0 || Nfile>40
            % critical error [in manual mode] - stop
            error('Number of files (%d) is too small or too larege',Nfile);
        end
        RawImageList = {Files.name};
    end
    % Normalize to a column: downstream code (e.g. line 192,
    % RawImageList(FlagGoodImages,:)) uses 2-D logical indexing that
    % assumes RawImageList is [Nepoch x 1]. A row-oriented RawImageList
    % (a natural, common construction - the manual-mode fallback right
    % above builds one itself via {Files.name}) previously reached that
    % indexing unreshaped, since row-position-1 has size 1, not Nepoch,
    % throwing "logical indices ... contain a true value outside of the
    % array bounds" for any FlagGoodImages(k>1)==true. See issue #1213.
    RawImageList    = RawImageList(:);
    RawImageListAll = RawImageList;

    %ProcessingStep = 21;
    Nepoch = numel(RawImageList);

    % load images and check quality
    % AI putput is of size [Nimages x 1]
    % Fold the dedicated histAnomalyArgs into prePrepArgs; appended AFTER the
    % caller's prePrepArgs so on a duplicate 'histAnomalyArgs' name-value pair
    % the dedicated argument wins (last occurrence prevails in NV parsing).
    PrePrepArgs = Args.prePrepArgs(:).';
    if ~isempty(Args.histAnomalyArgs)
        PrePrepArgs = [PrePrepArgs, {'histAnomalyArgs', Args.histAnomalyArgs}];
    end

    % Carry the Gaia colour into the matched-sources product only when it is
    % actually attached to the EPOCH catalogs: the matcher fetches every name in
    % MatchedCols by name and errors on a missing column.
    if Args.AddColor && Args.AddColorEpochs && ~any(strcmp(Args.MatchedCols, 'BP_RP'))
        Args.MatchedCols = [Args.MatchedCols(:).', {'BP_RP'}];
    end
    % Likewise for the first-iteration S/N column (issue #1113): follow a
    % renamed multiIterExtractor 'ColSNIter1', drop it if disabled
    IndColSN1 = find(strcmp(Args.multiIterExtractorArgs(1:2:end), 'ColSNIter1'), 1, 'last');
    if ~isempty(IndColSN1)
        ColSN1 = Args.multiIterExtractorArgs{2*IndColSN1};
        if isempty(ColSN1)
            Args.MatchedCols = Args.MatchedCols(~strcmp(Args.MatchedCols, 'SN_ITER1'));
        else
            Args.MatchedCols(strcmp(Args.MatchedCols, 'SN_ITER1')) = {ColSN1};
        end
    end

    % One Gaia catalog for the whole visit (issue #1348): a 'CatName' in the
    % sub-function args may only repeat Args.RefCatName.
    SubArgs     = {Args.astrometryVisitSubImageArgs, Args.AddColorArgs};
    SubArgsName = {'astrometryVisitSubImageArgs', 'AddColorArgs'};
    for Iargs=1:1:numel(SubArgs)
        IndCatName = find(strcmpi(SubArgs{Iargs}(1:2:end), 'CatName'));
        for Ind=IndCatName(:).'
            SubCatName = imProc.cat.catalogNameStr(SubArgs{Iargs}{2*Ind});
            if ~strcmp(SubCatName, Args.RefCatName)
                error('pipelineI:RefCatNameConflict', ...
                      '%s sets CatName=%s but RefCatName=%s - set the Gaia catalog via RefCatName only', ...
                      SubArgsName{Iargs}, SubCatName, Args.RefCatName);
            end
        end
    end

    % Coadd catalogs get their colour inside astrometryRefine. Its reference
    % is chosen by 'AddColorRefCat' of procCoadd, set after the astrometry
    % (issue #1348); the catalog name is for the case addColor searches.
    AddColorArgsCoadd = [{'CatName', Args.RefCatName}, Args.AddColorArgs(:).'];
    GaiaCone          = [];
    try
        [AI, TableForDB, TableHeader, JD_AI, FlagGoodImages, ExpTime_AI] = pipeline.generic.prePrep(RawImageList, PrePrepArgs{:});  %5.9s
        % Note that AI may be shorter than TableRaw
        % It contains only: TableRaw.SelectedImages

        TableRaw = [TableHeader, TableForDB];
        TableRaw.PrePrepOK = true(size(TableRaw,1), 1);

        if isempty(AI)
            % No useful RAW images survived prePrep quality checks. This is a
            % normal observing condition (e.g., clouds, closed shutter), not an
            % error: unwind peacefully so the caller records the status and
            % moves the raw images to the failed/ directory.
            Status.PipeI        = false;
            Status.NoGoodImages = true;
            Status.Msg          = sprintf('No useful RAW images in visit - all %d images rejected by prePrep quality checks', numel(RawImageList));

            TableRaw.PrePrepOK  = false(size(TableRaw,1), 1);
            TableRaw.Exception  = false(size(TableRaw,1), 1); % rejected, not an exception

            AllSI    = [];
            MS       = [];
            Coadd    = [];
            OnlyMP   = [];
            JD       = [];
            GaiaCone = [];
        else
            RawImageList = RawImageList(FlagGoodImages,:);

            % Images without a pointing (blank RA/DEC: the mount did not
            % report its position) cannot be solved, nor retried at their
            % field, and would pass the blank pointing to the coadd header:
            % drop them from the visit like images rejected by prePrep, and
            % reject the visit peacefully when fewer than MinNim images are
            % left, instead of failing in the astrometry (issue #1485).
            % Skipped when the caller gives the coordinates.
            UserCoo = any(strcmpi(Args.astrometryVisitSubImageArgs(1:2:end), 'RA'));
            NoPointing = arrayfun(@(Im) ~all(isfinite([toDouble(Im.HeaderData.getValSimple('RA')), toDouble(Im.HeaderData.getValSimple('DEC'))])), AI);
            Nim        = numel(AI);
            if ~UserCoo && any(NoPointing)
                Isel = find(TableRaw.SelectedImages);
                TableRaw.SelectedImages(Isel(NoPointing)) = false;
                AI           = AI(~NoPointing);
                JD_AI        = JD_AI(~NoPointing);
                ExpTime_AI   = ExpTime_AI(~NoPointing);
                RawImageList = RawImageList(~NoPointing);
            end
            Iarg   = find(strcmpi(PrePrepArgs(1:2:end), 'MinNim'), 1, 'last');
            MinNim = 5;    % prePrep's default
            if ~isempty(Iarg)
                MinNim = PrePrepArgs{2*Iarg};
            end
            if ~UserCoo && any(NoPointing) && numel(AI) < MinNim
                Status.PipeI        = false;
                Status.NoGoodImages = true;
                if all(NoPointing)
                    Status.Msg      = sprintf('No pointing in visit - all %d images have no RA/DEC in their headers', Nim);
                else
                    Status.Msg      = sprintf('No pointing in visit - %d of %d images have no RA/DEC in their headers, fewer than MinNim=%d left', sum(NoPointing), Nim, MinNim);
                end

                TableRaw.PrePrepOK  = false(size(TableRaw,1), 1);
                TableRaw.Exception  = false(size(TableRaw,1), 1); % rejected, not an exception

                AllSI    = [];
                MS       = [];
                Coadd    = [];
                OnlyMP   = [];
                JD       = [];
                GaiaCone = [];
            end
        end

    catch ME
        Status.PipeI   = false;
        Status.ME      = ME;
        TableRaw.FileName   = string(RawImageList(:));
        TableRaw.PrePrepOK  = false(numel(RawImageList), 1);
        TableRaw.Exception  = true(numel(RawImageList), 1); % Exception in this stage will have PrePrepOK = false

        AllSI    = [];
        MS       = [];
        Coadd    = [];
        OnlyMP   = [];
        JD       = [];
        GaiaCone = [];
    end

    if Status.PipeI
        try
            
            % basic calibration (bias, flat,...) 
            % FixJD false, since already done in prePrep
            %ProcessingStep = 31;
            AI = pipeline.generic.basicCalib(AI, CI, Args.basicCalibArgs{:}, 'UpdateJD',false); %31.2s

            TableRaw.BasicCalib(TableRaw.SelectedImages) = true(numel(AI),1);  % basic calib success
        
            %ProcessingStep = 41;
            % Add MIDJD to header % 0.03s
            Nepoch = numel(AI);
            for Iepoch=1:1:Nepoch
                AI(Iepoch).HeaderData.insertKey({Args.KeyMidJD, JD_AI(Iepoch)});
            end
        
            % break images into sub images
            % 1st dim is epoch; 2nd dim is sub image
            % include sub image partitioning
            %ProcessingStep = 51;
            if isempty(Args.EdgesCCDSEC)
                SizeXY = fliplr(size(AI(1).ImageData.Data));
                [Args.EdgesCCDSEC, ~, Args.NoOverlapCCDSEC, Args.NewNoOverlap, Args.ListCenters, Args.ExclusiveCCDSEC, Args.NewExclusive] = imUtil.cut.gridSubImage(SizeXY, Args.SubSizeXY);  % 0.01s
            end
            % No WCS/PSF/Cat so no need to update them
            %ProcessingStep = 61;
            AllSI=imProc.image.images2subImages(AI, 'SubSizeXY',Args.SubSizeXY, 'EdgesCCDSEC',Args.EdgesCCDSEC, 'ListCenters',Args.ListCenters, 'NoOverlapCCDSEC',Args.NoOverlapCCDSEC, 'NewNoOverlap',Args.NewNoOverlap, 'NewExclusive',Args.NewExclusive, 'ExclusiveCCDSEC',Args.ExclusiveCCDSEC,...
                                                    'UpdateWCS',false, 'UpdatePSF',false, 'UpdateCat',false, 'UpdateXY',false);  % 6.6s
            % the full-frame images are not used after the cut: free them (issue #1367)
            clear AI
            [Nepoch, Nsub] = size(AllSI);
            Nobj = numel(AllSI);
        
            
            % get JD of all epoch - once
            %ProcessingStep = 71;
            JD = repmat(JD_AI(:), 1, Nsub); % faster than getting the JD for AllSI
            ExpTime = repmat(ExpTime_AI(:), 1, Nsub);

            % Visit-level PSF wing profiles: one wing SHAPE per crop, pooled
            % from bright stars of several epochs, shared by all the epochs'
            % PSFs (per-epoch cores are kept; see Args.VisitLevelWings).
            % WingArgCell{Iobj} is spliced into each extractor call: {} when
            % disabled (bit-identical legacy behavior), or
            % {'WingProfile', <this crop's profile>} when enabled. AllSI is
            % [Nepoch x Nsub], so linear object Iobj maps to crop
            % ceil(Iobj/Nepoch).
            WingArgCell   = repmat({{}}, 1, Nobj);
            WingArgSerial = {};
            if Args.VisitLevelWings
                WingProf = imProc.psf.visitWingProfile(AllSI, Args.visitWingProfileArgs{:});
                for Iwp = 1:Nobj
                    WingArgCell{Iwp} = {'WingProfile', WingProf(ceil(Iwp./Nepoch))};
                end
                % whole-array (serial) form: one profile per linear object
                WingArgSerial = {'WingProfile', WingProf(ceil((1:Nobj)./Nepoch))};
            end

            % initiate parpool if needed
            %ProcessingStep = 81;
            PP = [];
            if Args.UseParfor
                PP = gcp('nocreate');
                if isempty(PP)
                    % no parpool exist
                    % create new parpool
                    PP = parpool(localCluster(Args.Nworkers), Args.Nworkers);
                end
            else
                PP = [];
            end
        
            % Add ImageID to individual cropped images: in ID_PROC
            % epoch images are proc level, also in ID_PROC (issue #1412)
            replaceVal([AllSI.HeaderData], {'LEVEL'}, {'proc'});
            %ProcessingStep = 91;
            [AllSI, ~, ID_Epoch_Str] = imProc.db.generateImageID(AllSI, 'JD',JD, Args.generateImageIDArgs{:}); % 0.5 s
           
            
            % measure background, PSF, search for stars in all images
            if isempty(PP)
                %ProcessingStep = 101;
                [AllSI] = imProc.sources.multiIterExtractor(AllSI, 'psfFitPhotArgs',Args.psfFitPhotArgs, Args.multiIterExtractorArgs{:},...
                                                            WingArgSerial{:},...
                                                            'JD',JD,...
                                                            'ColCell',Args.ColCell,...
                                                            'MagType',Args.MagType,...
                                                            'UseMex',Args.UseMex,...
                                                            'backVarArgs',Args.backVarArgs,...
                                                            'AperRadius',Args.AperRadius,...
                                                            'AperPhotMethod',Args.AperPhotMethod,...
                                                            'Annulus',Args.Annulus,...
                                                            'MomentsMethod',Args.MomentsMethod,...
                                                            'ShiftMethod',Args.ShiftMethod,...
                                                            'PsfPhotMethod',Args.PsfPhotMethod,...
                                                            'maskCR_Args',Args.maskCR_Args,...
                                                            'SearchStreaks',Args.SearchStreaksEpoch,...
                                                            'Threshold',Args.Threshold,...
                                                            'AddSkyCoo',false);  % 466 s (with UseMex=false)
               
            else
                %ProcessingStep = 102;
                %tic;
                % parfor (Iobj=1:1:Nobj, 0)  % no par for!
                % maskHoles runs here too, on the worker that has just made the
                % image's background and variance, instead of serially after
                % the parfor (issue #1256)
                parfor Iobj=1:1:Nobj
                    SI = imProc.sources.multiIterExtractor(AllSI(Iobj), 'psfFitPhotArgs',Args.psfFitPhotArgs, Args.multiIterExtractorArgs{:},...
                                                            WingArgCell{Iobj}{:},...
                                                            'JD',JD(Iobj),...
                                                            'ColCell',Args.ColCell,...
                                                            'MagType',Args.MagType,...
                                                            'UseMex',Args.UseMex,...
                                                            'backVarArgs',Args.backVarArgs,...
                                                            'AperRadius',Args.AperRadius,...
                                                            'AperPhotMethod',Args.AperPhotMethod,...
                                                            'Annulus',Args.Annulus,...
                                                            'MomentsMethod',Args.MomentsMethod,...
                                                            'ShiftMethod',Args.ShiftMethod,...
                                                            'PsfPhotMethod',Args.PsfPhotMethod,...
                                                            'maskCR_Args',Args.maskCR_Args,...
                                                            'SearchStreaks',Args.SearchStreaksEpoch,...
                                                            'Threshold',Args.Threshold,...
                                                            'AddSkyCoo',false);  % 119 s (on 16 cores): 169s -> 135s (with UseMex=true)
                    if Args.MaskHole
                        SI = imProc.mask.maskHoles(SI, Args.maskHolesArgs{:});
                    end
                    AllSI(Iobj) = SI;
                end
                %toc
            end

            % Consider update TableRaw - No PSF, etc?
            %TableRaw.BasicCalib(TableRaw.SelectedImages) = true(numel(AI),1); 
        
            
            % Mask holes (done in the source-extraction parfor when it is used)
            if Args.MaskHole && isempty(PP)
                AllSI = imProc.mask.maskHoles(AllSI, Args.maskHolesArgs{:}); % 9s
            end

            % solve astrometry of all images
            %ProcessingStep = 301;
            % GaiaCone: the raw Gaia cones searched, reused by the other Gaia
            % consumers of the visit instead of searching again (issue #1348)
            RawConeArgs = {'RawConeRadiusFactor',Args.GaiaConeRadiusFactor, 'RawConeCols',Args.GaiaConeCols};
            [ResFit, AllSI, CatName, GaiaCone] = imProc.astrometry.astrometryVisitSubImage(AllSI, 'MatchMethod',Args.MatchMethod, 'JD',JD, 'MinFracIsolated',Args.MinFracIsolated, 'CatName',Args.RefCatName, ...
                                                                                          'RawConeArgs',RawConeArgs, Args.astrometryVisitSubImageArgs{:}); % 22s
        
            % Retry at the FIELDID grid pointing (issue #1350). The header
            % pointing is at times frozen at an earlier field while the
            % telescope moves on, and then no sub image is solved. Done here,
            % before CatName/GaiaCone are used, as the retry replaces them.
            % A failed retry is not worth the visit, hence the catch: the
            % sub images are then saved without WCS, as without the retry.
            UserCoo = any(strcmpi(Args.astrometryVisitSubImageArgs(1:2:end), 'RA'));
            if Args.AstRetryFieldID && ~UserCoo && ~any(imProc.astrometry.isSuccessWCS(AllSI(1,:)))
                Retry = fieldGridPointing(AllSI(1,1).HeaderData, Args);
                if ~isempty(Retry)
                    Retry.Error = '';
                    try
                        [ResFit, AllSI, CatName, GaiaCone] = imProc.astrometry.astrometryVisitSubImage(AllSI, 'MatchMethod',Args.MatchMethod, 'JD',JD, 'MinFracIsolated',Args.MinFracIsolated, 'CatName',Args.RefCatName, ...
                                                                                                      'RawConeArgs',RawConeArgs, 'RA',Retry.RA, 'Dec',Retry.Dec, Args.astrometryVisitSubImageArgs{:});
                    catch ME
                        Retry.Error = ME.message;
                    end
                    Retry.Nsolved   = sum(imProc.astrometry.isSuccessWCS(AllSI), 'all');
                    Retry.Nsub      = numel(AllSI);
                    Status.AstRetry = Retry;
                    for Iobj=1:1:Nobj
                        AllSI(Iobj).HeaderData.insertKey({'AST_RTRY', 'FIELDID', 'Astrometry retried at the FIELDID grid pointing (#1350)'; ...
                                                          'AST_HOFF', Retry.Offset, 'Header to FIELDID-grid camera pointing [deg]'});
                    end
                end
            end

            % add coordinates to catalogs
            %ProcessingStep = 401;
            AllSI = imProc.astrometry.addCoordinates2catalog(AllSI, 'UpdateCoo',true, 'OutUnits','deg');  % 0.8s

            % Attach the Gaia colour (BP_RP) to every epoch catalog (issue
            % #1289). Done here, immediately after the sky coordinates exist,
            % and per sub image, so that a single Gaia reference serves all the
            % epochs of that sub image (one Dec-sort). With AddColorComplete
            % the reference is the raw Gaia cone of the astrometry, if it
            % covers the epoch footprints, else a fresh search by addColor
            % (issue #1348) - the astrometric catalog is magnitude limited, so
            % the colour column would be empty outside RefRangeMag.
            % Catalogs whose astrometry failed get a NaN column.
            ReuseRefCat = isa(CatName, 'AstroCatalog') && numel(CatName)==Nsub;
            if Args.AddColor && Args.AddColorEpochs
                for Isub=1:1:Nsub
                    if ~Args.AddColorComplete && ReuseRefCat
                        RefCatSub = CatName(Isub);
                    else
                        RefCatSub = gaiaConeRefCat(GaiaCone, Isub, AllSI(:,Isub), true);
                    end
                    AllSI(:,Isub) = imProc.cat.addColor(AllSI(:,Isub), 'RefCat',RefCatSub, 'CatName',Args.RefCatName, ...
                                                        'SharedRefCat',true, Args.AddColorArgs{:});
                end
            end

            % Add JD, RA, Dec, IsEdge to streaks data:
            AllSI=imProc.streaks.addSkyCoo(AllSI, 'PopJD',true, 'JD',JD, 'ExpTime',ExpTime);
            % populate streak mask:
            AllSI = imProc.streaks.addStreak2Mask(AllSI, 'BitName', Args.BitName, 'SemiWidth',Args.SemiWidth, 'AddCurvature',Args.AddCurvature);

            % Args.DistEdgeStreak = 10;
            % for Iobj=1:1:Nobj
            %     if ~isempty(AllSI(Iobj).Streaks) && ~isempty(AllSI(Iobj).Streaks.Segs)
            % 
            %         XY = fliplr(reshape(AllSI(Iobj).Streaks.Segs,2,2).');
            %         [S_RA, S_Dec] = AllSI(Iobj).WCS.xy2sky(XY(:,1),XY(:,2));
            %         AllSI(Iobj).Streaks.XY  = XY;
            %         AllSI(Iobj).Streaks.RA  = S_RA;
            %         AllSI(Iobj).Streaks.Dec = S_Dec;
            %         AllSI(Iobj).Streaks.IsEdge = [any(XY(1,:)<Args.DistEdgeStreak) || any(XY(1,:)>(SizeImage-Args.DistEdgeStreak)),...
            %                                       any(XY(2,:)<Args.DistEdgeStreak) || any(XY(2,:)>(SizeImage-Args.DistEdgeStreak))];
            % 
            %     end
            % end
        

            % add PSF FWHM to header - after astrometry, beacuse WCS is needed
            %ProcessingStep = 201;
            % This must be done after astrometry as the Scale is used
            FwhmArgs = {'AddMorphology',true, 'AddErr',true, 'UseLegacy',true, 'DefScale',Args.DefScale};
            if Args.UseParfor
                % Light copies (issue #1256): fwhm uses only the PSF, WCS and
                % header of each image, so only these go to the workers; the
                % PSF and the header are put back afterwards.
                PP = gcp('nocreate');
                if isempty(PP)
                    PP = parpool(localCluster(Args.Nworkers), Args.Nworkers);
                end
                PSFc = {AllSI.PSFData};
                Hc   = {AllSI.HeaderData};
                Wc   = {AllSI.WCS};
                parfor Iobj=1:1:Nobj
                    Light = AstroImage([1 1]);
                    Light.PSFData    = PSFc{Iobj};
                    Light.HeaderData = Hc{Iobj};
                    Light.WCS        = Wc{Iobj};
                    Light = imProc.psf.fwhm(Light, FwhmArgs{:});
                    PSFc{Iobj} = Light.PSFData;
                    Hc{Iobj}   = Light.HeaderData;
                end
                for Iobj=1:1:Nobj
                    AllSI(Iobj).PSFData    = PSFc{Iobj};
                    AllSI(Iobj).HeaderData = Hc{Iobj};
                end
            else
                AllSI = imProc.psf.fwhm(AllSI, FwhmArgs{:});
            end
                
            
            % Update Airmass header keyword to based on measured crop center
            % Need to precess coordinates to Equnnox of date
            % The Epoch difference within a visit is small and results in
            % 1e-10 difference in airmass and hence ignored
            [AllSI, AllImagesAirMass] = imProc.header.addAirMass(AllSI, 'JD',JD, 'HealpixType','nested', 'EquinoxJD',JD(1,1), Args.Header_addAirMassArgs{:}); % 0.4s for all images

            % Individual sub images : quality           
            % astrometry
            %ProcessingStep = 421;
            IsGoodWCS = imProc.astrometry.isSuccessWCS(AllSI);  % 1.3 s
            % Nstars
            Nstars    = AllSI.sizeCatalog;
            % background variations: the median of the background map,
            % sampled every 256 pixels, in each sub image. The median and not
            % the image mean, so that one very bright star does not reject
            % the whole epoch (issue #1437).
            MedBack      = reshape(arrayfun(@(SI) median(SI.BackData.Image(1:256:end,1:256:end), [1 2], 'omitnan'), AllSI), size(AllSI));
            MeanMedBack  = mean(MedBack, 2, 'omitnan'); % mean background over all sub images in each epoch
            MaxFracGrad  = (max(MedBack,[],2) - min(MedBack,[],2))./MeanMedBack; % max fractional background gradient per epoch
            TableRaw.MaxFracGrad(TableRaw.SelectedImages) = MaxFracGrad;

            % background estimation failures (issue #1226)
            % Such a crop is still written to disk, with blank background
            % keywords, but it must not take part in the coaddition, the
            % matched sources or the forced photometry. Today it is already
            % excluded by the two terms above - it extracts no sources and its
            % astrometry does not converge - but only as a side effect; the
            % term below makes it deliberate. MaxFracGrad does not catch it:
            % its background is NaN, which max/min/mean skip.
            IsFailedBack      = imProc.background.isFailedBack(AllSI);
            Status.NfailedBack = sum(IsFailedBack, 'all');
            if Status.NfailedBack>0
                warning('Background estimation failed for %d of %d sub images - they are saved but excluded from the coadd and the matched sources', Status.NfailedBack, numel(AllSI));
            end

            IsGood = IsGoodWCS & Nstars>Args.MinNstars & MaxFracGrad<Args.MaxFracGrad & ~IsFailedBack;

            % Why a sub image is not good, for the PSTATUS bit mask (issue
            % #1318). Two of the four terms above already have a status bit
            % of their own (NO_ASTR, NO_BKG); these two do not. The negated
            % form is used so that the reasons decompose IsGood exactly, also
            % when a quantity is NaN. MaxFracGrad is a property of the epoch -
            % it is the spread of the background over the sub images of that
            % epoch - so HIGH_BKGRAD marks all the sub images of the epoch.
            IsFewSrc      = ~(Nstars > Args.MinNstars);
            IsHighBkgGrad = repmat(~(MaxFracGrad < Args.MaxFracGrad), 1, Nsub);

            % Sub images for which no PSF was built (issue #1318) - e.g. too
            % few isolated PSF stars for a broad/multi-peaked PSF. No sources
            % are extracted without a PSF, so they are saved with an empty
            % catalogue and are already excluded by the Nstars term above.
            % Counted per sub image group, logged by PipelineDemon.
            % Failed-background sub images are counted in NfailedBack.
            IsEmptyPSF = reshape(isemptyPSF([AllSI.PSFData]), size(AllSI));
            IsNoPSF    = IsEmptyPSF & ~IsFailedBack;
            Status.NnoPSF     = sum(IsNoPSF, 1);
            % Sub images whose astrometry failed (issue #1350). The no-PSF and
            % failed-background ones fail it as a consequence and are counted
            % above. Recorded in the header by the NO_ASTR bit of PSTATUS.
            Status.NnoWCS     = sum(~IsGoodWCS & ~IsNoPSF & ~IsFailedBack, 1);
            Status.NgoodEpoch = sum(IsGood, 1);
            Status.Nepoch     = Nepoch;

            % Per raw image summary of its sub images, for the raw images
            % table (issue #1372): e.g. a field partly blocked by the
            % observatory wall gives sub images without a PSF and sources.
            % NsubNoPSF counts all sub images without a PSF, failed-background
            % ones included. Rows not processed keep NaN.
            TableRaw.NsubNoPSF(TableRaw.SelectedImages) = sum(IsEmptyPSF, 2);
            TableRaw.NsubNoSrc(TableRaw.SelectedImages) = sum(Nstars==0, 2);
            TableRaw.NsubGood(TableRaw.SelectedImages)  = sum(IsGood, 2);
            TableRaw.NsrcSum(TableRaw.SelectedImages)   = sum(Nstars, 2);

            % Photometric calibration of individual images:
            %[Result, PC, FitRes] = imProc.calib.fitPhotCalibTrans(AllSI);
        
        
        
            % write stat data to header: Nstars, PSF, Scale, Rotation,...
            % background, var: written as part of the background estimation
            %ProcessingStep = 431;
            AllSI = imProc.header.writeStat2Header(AllSI, 'WriteBack',false);  % 4.2s
        
            % ADD - IsGoodWCS, IsGood, MaxFracGrad to image header
        
        
            % forced photometry
            % forced photometry on pre-selected targets
            %ProcessingStep = 441;
            if ~isempty(Args.ForcedPhotCat)
                %tic;
                MidEpoch = ceil(Nepoch.*0.5);
                % select only images with good astrometry+ (IsGood)
                IsForcedPhot = IsGood(MidEpoch,:);

                if any(IsForcedPhot)
                    CatForcedPhot = imProc.cat.catsHTM_inImage(Args.ForcedPhotCat, AllSI(MidEpoch,IsForcedPhot));  % 0.2
                    
                    ColNamesFF = AllSI(find(IsGood==1,1)).CatData.ColNames;
            
                    %AllFP = AstroCatalog([Nepoch, Nsub]);
                        % for each sub image where IsForcedPhot is true, run over all the epochs
                        Ind = find(IsForcedPhot);
                        for IsubGood = 1:numel(Ind)                            
                            % May need to update the column names:
                            % Note that the exact JD doesn't matter much,
                            % therefore using JD(1).
                            [~, RA, Dec] = imProc.cat.applyProperMotionSimple(CatForcedPhot(IsubGood), JD(1), 'OutUnits','rad', 'OutEpochUnits','JD', 'InEpoch','Epoch', 'ColPMRA','PMRA', 'ColPMDec','PMDec', 'OutUnits','deg');
                            Coo = [RA, Dec];                            
                            %if strcmpi(Args.OutputType, 'concatai')       
                            if ~isempty(Coo)
                                IsGoodEpoch = IsGood(:,Ind(IsubGood));
                                AllSI(IsGoodEpoch,Ind(IsubGood)) = imProc.sources.forcedPhotNew(AllSI(IsGoodEpoch,Ind(IsubGood)), ...
                                    'OutputType','ConcatAI', ...
                                    'Coo',Coo, 'Moving',false, 'AddRefStarsDist',0, 'CatIsUniform',true, 'ColCell',ColNamesFF, ...
                                    'ReadColFromHeader',false, 'PsfPhotMethod',Args.PsfPhotMethod, 'ShiftMethod',Args.ShiftMethod, ...
                                    'UseMex',Args.UseMex, ...
                                    'SNTemplate',Args.ForcedSNTemplate, 'SNIter1Template',Args.ForcedSNIter1Template, ...
                                    Args.forcedPhotArgs{:}, 'MagType',Args.MagType);  % 8.3 s [for all in loop]

                                % Optionally re-attach the colour on the sub
                                % images that just gained forced rows (issue
                                % #1289): forcedPhotNew fills any column it
                                % does not measure with NaN, so without this
                                % the appended sources carry BP_RP=NaN. Off by
                                % default - only the affected sub images are
                                % re-matched when it is on.
                                if Args.AddColor && Args.AddColorEpochs && Args.AddColorForced
                                    if ~Args.AddColorComplete && ReuseRefCat
                                        RefCatFP = CatName(Ind(IsubGood));
                                    else
                                        RefCatFP = gaiaConeRefCat(GaiaCone, Ind(IsubGood), AllSI(IsGoodEpoch,Ind(IsubGood)), true);
                                    end
                                    AllSI(IsGoodEpoch,Ind(IsubGood)) = imProc.cat.addColor(AllSI(IsGoodEpoch,Ind(IsubGood)), ...
                                                                            'RefCat',RefCatFP, 'CatName',Args.RefCatName, 'SharedRefCat',true, Args.AddColorArgs{:});
                                end
                            end
                        end
                    %toc
                end
        
            else
                %AllForcedPhot = [];
            end

            % ownership column (issue #1180): primary=1 for the sources whose
            % exact X,Y is inside the crop unique section, 0 for the copies in
            % the overlapping neighbours. The Overlap FLAGS bit marks the full
            % overlap region in all the crops covering it, so de-duplication
            % of the concatenated crop catalogs uses this column.
            % Placed after the forced photometry, which appends rows at the
            % coadd positions, so that the forced rows get a value too
            % (addPrimary recomputes the whole column from X,Y and replaces
            % it in place).
            if Args.AddPrimary && ~isempty(Args.NewNoOverlap)
                for Isub=1:1:Nsub
                    IsecP = min(Isub, size(Args.NewNoOverlap,1));
                    imProc.cat.addPrimary(AllSI(:,Isub), Args.NewNoOverlap(IsecP,:));
                end
            end

            % Sort all catalogs by Dec
            %ProcessingStep = 451;
            for Iim=1:1:Nsub.*Nepoch
                AllSI(Iim).CatData.sortrows('Dec');  % 0.16s (for all in loop)
            end
        
            if Args.AddSrcAM
                AllSI = imProc.cat.addAirMass(AllSI, 'JD',JD, 'IsGood',IsGood, 'EquinoxJD',JD(1), Args.Cat_addAirMassArgs{:});
            end

            % Add XFULL/YFULL
            [~,AllSI] = imProc.cat.addXYfull(AllSI);

            
            % Add PSF fraction to header
            [~,AllSI] = imProc.psf.aperFrac(AllSI, 'AperRadius',Args.AperRadius);

            % match external / too expensive
            %if Args.matchExternal_Indiv
            %    % current default is true - do we want this?
            %    AllSI = pipeline.generic.matchExternal(AllSI, Args.matchExternalArgs_Indiv{:});
            %end
            %AllSI = imProc.match.match_catsHTMmerged(AllSI); % 240 s
        
            %ProcessingStep = 701;
            %tic;
            for Isub=1:1:Nsub
                % add old photometric calibration
                % do not add LimMag and BackMag to header
                [AllSI(:,Isub), ZP] = imProc.calib.photometricZP(AllSI(:,Isub), 'CatName',CatName(Isub),...
                                            'AddBackMag',false,...
                                            'LimMagSN',[],...
                                            'MinFracIsolated',Args.MinFracIsolated,...
                                            'UpdateMagCols',false, Args.photometricZPArgs{:});  % 10s for all in loop
                %[Coadd(Isub), ZP]   = imProc.calib.photometricZP(Coadd(Isub), 'CatName',CatName(Isub));  % 2.4s for all in loop
            end
            %toc

            % Merge catalogs
            %ProcessingStep = 501;
            [MS,ResRelZP] = pipeline.generic.proc2MatchedSources(AllSI, Args.proc2MatchedSourcesArgs{:}, 'FlagGood',IsGood, 'DimEpoch',1, 'ColUse',Args.ColUse, 'AddUnUse',Args.AddUnUse, 'MatchedCols',Args.MatchedCols);   % 9.6 s -> 1.3s (with MatchMethod='unify')

            % Sub image groups whose relative photometric ZP could not be
            % fitted - too few bright sources in every epoch (issue #1339).
            % Their matched-source magnitudes are left uncorrected. Groups
            % that never reached the fit (too few good epochs) have an empty
            % FitZP and are not counted. Logged by PipelineDemon.
            % The PSTATUS bit records the plain fact that the group has no
            % relative zero point, so unlike the counter above it also covers
            % the groups which never reached the fit (empty FitZP).
            NoRelZPbit = true(1, Nsub);
            if isstruct(ResRelZP) && isfield(ResRelZP, 'FitZP')
                Status.NoRelZP = arrayfun(@(R) ~isempty(R.FitZP) && all(isnan(R.FitZP)), ResRelZP(:).');
                NoRelZPbit     = arrayfun(@(R)  isempty(R.FitZP) || all(isnan(R.FitZP)), ResRelZP(:).');
            end

            % Stamp the flux->magnitude convention of the MAG_* fields onto the
            % MatchedSources, so that the saved product records whether its
            % magnitudes are luptitudes or magnitudes (issue #1161).
            % write1 stores it as the HDF5 root attribute 'MagType'.
            % Guarded: deal() on an empty [] would silently turn MS into a
            % struct rather than leaving it empty.
            if ~isempty(MS)
                [MS(1:numel(MS)).MagType] = deal(Args.MagType);
            end
        
            % calculate the photometric rms per crop
            
            PhotRMS = MS.calcRMS('FieldY','MAG_APER_3', 'FieldX','MAG_APER_3');
            Phot_MinRMS    = [PhotRMS.MinRMS];
            Phot_MagMinRMS = [PhotRMS.MagMinRMS];
            

            % Calculate drift between epochs
            % Note that MS is already filerted! I.e., some epochs may not
            % be included
            %ProcessingStep = 601;
            [GlobalMotion, ShiftInfo] = lcUtil.positionDrift(MS);
            
            
        
            % The following logic is applied:
            % MatchedSources and photometric calibration is done only after
            % the photometric calibration of the coadd image
            % Such that we can use the photometric calibration of the coadd
            % for the individual images.
           
            % coadd images 
            % Only coaddition: 56 s 
            % only multiIterationPSF: 35 s (UseMex=false)
            % coadd+multiIterPSF+astrometry+PhotCalibSimple : 95 s (UseMex=false)
            % (93 s with parfor)
            
            % 64 s
            %tic;
            % Phot calib is done later (after adding airmass columns):
            %ProcessingStep = 801;
            % If there is not ShiftInfo, the no poinmt of coadding images
            % Gaia reference of the coadd colour (issue #1348): with
            % AddColorComplete the raw Gaia cone of each sub image (an empty
            % element makes addColor search), else the astrometric catalog
            if Args.AddColor && Args.AddColorComplete
                CoaddColorRef = AstroCatalog([1, Nsub]);
                for Isub=1:1:Nsub
                    RefCatSub = gaiaConeRefCat(GaiaCone, Isub, AllSI(:,Isub), false);
                    if ~isempty(RefCatSub)
                        CoaddColorRef(Isub) = RefCatSub;
                    end
                end
            else
                CoaddColorRef = 'astrometric';
            end

            [Coadd, ResCoadd] = pipeline.generic.procCoadd(AllSI, Args.procCoaddArgs{:},...
                                                          'DefScale',Args.DefScale,...
                                                          'SubBack',false,...
                                                          'EqualizeBack',Args.EqualizeBack,...
                                                          'SetBackTo0',false,...
                                                          'ReMeasureBack',true,...                                                          
                                                          'CatName',CatName,...
                                                          'AddColor',Args.AddColor,...
                                                          'AddColorArgs',AddColorArgsCoadd,...
                                                          'AddColorRefCat',CoaddColorRef,...
                                                          'PsfRefStars',Args.PsfRefStars,...
                                                          'PsfRefMaxMag',Args.PsfRefMaxMag,...
                                                          'PsfRefCatName',Args.RefCatName,...
                                                          'ShiftXY',ShiftInfo,...
                                                          'IsGood',IsGood,...
                                                          'PropShiftXY','ShiftXY',...
                                                          'IsShiftXYfiltered',true,...
                                                          'UNIQSEC',Args.NewNoOverlap,...
                                                          'EXCLSEC',Args.NewExclusive,...
                                                          'AddPrimary',Args.AddPrimary,...
                                                          'StackMethod',Args.StackMethod,...
                                                          'UseMex',Args.UseMex,...
                                                          'PhotCalibSimple',false,...
                                                          'PhotCalibTrans',false,...
                                                          'MatchMethod',Args.MatchMethod,...
                                                          'backVarArgs',Args.backVarCoaddArgs,...
                                                          'AperRadius',Args.AperRadius,...
                                                          'Annulus',Args.Annulus,...
                                                          'MomentsMethod',Args.MomentsMethod,...
                                                          'AperPhotMethod',Args.AperPhotMethod,...
                                                          'ShiftMethod',Args.ShiftMethod,...
                                                          'PsfPhotMethod',Args.PsfPhotMethod,...
                                                          'maskCR_Args',Args.maskCR_Args,...
                                                          'WriteStatHeader',true,...
                                                          'photometricZP_UpdateMagCols',false,...
                                                          'MinFracIsolated',Args.MinFracIsolated,...
                                                          'Threshold',Args.Threshold,...
                                                          'multiIterExtractorArgs',[{'psfFitPhotArgs',Args.psfFitPhotArgs}, Args.multiIterExtractorArgs, {'MagType',Args.MagType}]);
            % Crops whose positionDrift ShiftXY was unusable were registered
            % by WCS instead (issue #1162). Counted here, logged by
            % PipelineDemon (no console warning by design).
            Status.NbadShiftXY = sum(strcmp({ResCoadd.RegisteredBy}, 'wcs-fallback'));
            % Sub image groups with too few good epochs, for which no coadd
            % was made (issue #1318). Logged by PipelineDemon.
            Status.CoaddSkipped = [ResCoadd.CoaddSkipped];
            % NOTE: multiIterExtractorArgs is passed as procCoadd's dedicated
            % pass-through (procCoadd forwards it to the coadd's own
            % multiIterExtractor call). Splatting the cell directly into the
            % procCoadd argument list (the previous form) crashed on any
            % extractor-specific name that procCoadd's arguments block does
            % not share (e.g. 'PsfAnnulus', 'populatePSFArgs', 'psfFitPhotArgs').
            
              
            %toc

            
        
            % A coadd with sources whose astrometric refine failed has no
            % RA/Dec in its catalog, and the catalog steps below (MergedCat,
            % Ndet, ZP, ...) would abort the whole visit (issue #1364). Its
            % catalog is dropped, so it follows the empty-catalog path; the
            % image is kept. Logged by PipelineDemon.
            Status.CoaddNoWCS = reshape(~Coadd.isemptyCatalog & ~imProc.astrometry.isSuccessWCS(Coadd), 1, []);
            for Isub=find(Status.CoaddNoWCS)
                Coadd(Isub).deleteProp('CatData');
            end

            % Add image ID to coadd images: in: ID_PROC
            NotIsEmptyCoadd = ~Coadd.isemptyImage;
            NotIsEmptyCat   = ~Coadd.isemptyCatalog;
            JD_Coadd = [ResCoadd(NotIsEmptyCoadd).WMeanJD];
            %Ncoadd   = numel(Coadd);
            %CoaddID  = nan(Ncoadd,1);
            %[Coadd(NotIsEmptyCoadd), CoaddID(NotIsEmptyCoadd)]
            [Coadd(NotIsEmptyCoadd)] = imProc.db.generateImageID(Coadd(NotIsEmptyCoadd), 'KeyID','ID_COADD', 'JD',JD_Coadd, Args.generateImageIDArgs{:});  % 0.05 s
        
    

            % Update header keywords:
            % Airmass, UPIX, relative photometry of epochs
            % header keyword to based on measured crop center
            AnyCoaddExist = any(NotIsEmptyCoadd);
            if AnyCoaddExist
                % Add airmass + UPIX to header
                % All Coadd images have the same epoch (roughly)
                [Coadd(NotIsEmptyCoadd)] = imProc.header.addAirMass(Coadd(NotIsEmptyCoadd), 'JD',JD_Coadd, 'HealpixType','nested', Args.Header_addAirMassArgs{:}, 'EquinoxJD',JD_Coadd(1)); % 0.3s


                % Add relphot rms to Coadd header:
                HCell = [Args.KeyRelPhotRMS(:); Args.KeyIDProc(:)];
                for Isub=1:1:Nsub
                    if NotIsEmptyCoadd(Isub)
                        % Add ID of first and last proc images
                        ID_Str = ID_Epoch_Str(IsGood(:,Isub), Isub);
                        
                        % Add relphot rms to Coadd header:
                        [HCell(1:4,2)] = {Phot_MinRMS(Isub); Phot_MagMinRMS(Isub); char(ID_Str(1)); char(ID_Str(end)) }';
                        %HCell(:,2) = num2cell([Phot_MinRMS(Isub); Phot_MagMinRMS(Isub); char(ID_Str(1)); char(ID_Str(end))]);
                        Coadd(Isub).HeaderData.insertKey(HCell,'end-1');
                    end
                end

            end

            % Add catsHTM MergedCat column to Coadd catalogs
            if Args.AddMergedCat && AnyCoaddExist
                %tic;
                if ~Args.UseParfor
                    Coadd(NotIsEmptyCoadd) = imProc.match.match_catsHTMmerged(Coadd(NotIsEmptyCoadd), 'SameField',false, 'CreateNewObj',false);  % 23 s
                else
                    PP = gcp('nocreate');
                    if isempty(PP)
                        PP = parpool(localCluster(Args.Nworkers), Args.Nworkers);
                    end
                    %tic;
                    parfor Isub=1:1:Nsub
                        if NotIsEmptyCoadd(Isub)
                            Coadd(Isub) = imProc.match.match_catsHTMmerged(Coadd(Isub), 'SameField',false, 'CreateNewObj',false);  % 8 s
                        end
                    end
                    %toc
                end
            end
        
            
        
            % write drifts to header
            %ProcessingStep = 941;
            for Isub=1:1:Nsub
                if NotIsEmptyCoadd(Isub)
                    if isempty(GlobalMotion(Isub).RateX)
                        GMvals = nan(4,1);
                    else
                        GMvals = [GlobalMotion(Isub).RateX; GlobalMotion(Isub).StdX; GlobalMotion(Isub).RateY; GlobalMotion(Isub).StdY];
                    end
                    DataGM = [Args.KeysGlobalMotion(:), num2cell(GMvals)];
                    Coadd(Isub).HeaderData.insertKey(DataGM,'end');
                end
            end
            
            
            %ProcessingStep = 951;
            %tic;
            if Args.AddSrcAM
                JD_CoaddPerSub = nan(1, Nsub);
                JD_CoaddPerSub(NotIsEmptyCoadd) = JD_Coadd;
                JD_Eq = mean(JD_CoaddPerSub,'all','omitnan');
                Coadd(NotIsEmptyCat) = imProc.cat.addAirMass(Coadd(NotIsEmptyCat), 'JD',JD_CoaddPerSub(NotIsEmptyCat), 'EquinoxJD',JD_Eq, Args.Cat_addAirMassArgs{:});

                %Coadd(NotIsEmptyCat) = imProc.cat.addAirMass(Coadd(NotIsEmptyCat), 'JD',JD_Coadd, 'EquinoxJD',JD_Coadd(1), Args.Cat_addAirMassArgs{:});
            end
            %toc
            if Args.AddNdet
                Coadd = imProc.cat.addNdet(Coadd, MS, 'NotIsEmptyImages',NotIsEmptyCat, 'SearchRadius',Args.NdetSearchRadius);
                %Coadd(NotIsEmptyCat) = imProc.cat.addNdet(Coadd(NotIsEmptyCat), MS, 'SearchRadius',Args.NdetSearchRadius);
            end
        
            % photometric calibration
            %ProcessingStep = 961;
            %tic;
            for Isub=1:1:Nsub
                %[AllSI(:,Isub), ZP] = imProc.calib.photometricZP(AllSI(:,Isub), 'CatName',CatName(Isub));  % 10s for all in loop
                if NotIsEmptyCat(Isub)
                    % do not add LimMag and BackMag to header
                    [Coadd(Isub), ZP]   = imProc.calib.photometricZP(Coadd(Isub), 'CatName',CatName(Isub), ...
                                            'AddBackMag',false,...
                                            'LimMagSN',[],...
                                            'MinFracIsolated',Args.MinFracIsolated,...
                                            'UpdateMagCols',false, Args.photometricZPArgs{:});  % 2.4s for all in loop
                end
            end
            %toc
        
            % Coadd images
            % Photometric calibration of coadd images:
            %ProcessingStep = 971;
            %tic;
            % Empty when there is no coadd at all - it is also the
            % photometric calibration input of the processing status below
            PC = [];
            if AnyCoaddExist
                if Args.UseParfor
                    % each coadd is calibrated independently: one coadd per
                    % parfor iteration (issue #1256)
                    PP = gcp('nocreate');
                    if isempty(PP)
                        PP = parpool(localCluster(Args.Nworkers), Args.Nworkers);
                    end
                    PCc     = cell(1, Nsub);
                    FitResc = cell(1, Nsub);
                    parfor Isub=1:1:Nsub
                        [CoaddI, PCc{Isub}, FitResc{Isub}] = imProc.calib.fitPhotCalibTrans(Coadd(Isub), 'MagType', Args.MagType, Args.fitPhotCalibTransArgs{:}, 'Verbose',false, 'AddMagErr', true);
                        Coadd(Isub) = CoaddI;
                    end
                    PC     = [PCc{:}];
                    FitRes = vertcat(FitResc{:});
                else
                    [Coadd, PC, FitRes] = imProc.calib.fitPhotCalibTrans(Coadd, 'MagType', Args.MagType, Args.fitPhotCalibTransArgs{:}, 'Verbose',false, 'AddMagErr', true); % 8.7s for all in loop
                end
            end
            %toc
        
        
            % propagate photometric calibration to individual images
            if AnyCoaddExist
                % tic;
                if Nepoch==1
                    % A single image (pipeline.last.pipes.singleImageI, issue
                    % #1335) is its own reference: no relative ZP is fitted,
                    % and the calibration of its one-image coadd applies as
                    % is. Not reached by visits: prePrep needs MinNim>=5.
                    GoodCrop = reshape(NotIsEmptyCat, 1, []);
                    if any(GoodCrop)
                        AllSI(:,GoodCrop) = PC(GoodCrop).applyPhotCalibShifts(AllSI(:,GoodCrop), 'DeltaZP',zeros(1, sum(GoodCrop)));
                    end
                else
                    GoodCrop = ~tools.cell.isempty_cell({ResRelZP.FitZP});
                    %DeltaZP = reshape([ResRelZP.FitZP], Nepoch, sum(GoodCrop));
                    DeltaZP = reshape([ResRelZP(GoodCrop).FitZP], Nepoch, sum(GoodCrop));
                    AllSI(:,GoodCrop) = PC(GoodCrop).applyPhotCalibShifts(AllSI(:,GoodCrop), 'DeltaZP',DeltaZP);
                end
                % toc
            else
                GoodCrop = false(1, size(AllSI,2));
            end

            % Crops for which the photometric calibration did not run keep the
            % instrumental magnitudes of the extractor (arbitrary ZP, no
            % relative-ZP correction) under calibrated column names. When
            % requested, NaN-fill them instead - see issue #1161.
            % Crops with an empty TransModel are already NaN-filled inside
            % applyPhotCalibShifts, so only the two branches below are left.
            if Args.NaNUncalibMag && ~all(GoodCrop)
                % An empty PhotCalibTrans (empty TransModel) writes the full
                % PT_* key set with NaN values; the mex header writers
                % serialize a non-finite value as a blank (FITS undefined)
                % card - the representation agreed in issue #1194 - so the
                % keywords are present but empty. Without this the crop would
                % carry no PT_* at all, and a consumer could not tell
                % "calibration did not run" from "no sources found".
                PCuncalib   = PhotCalibTrans;
                UncalibCrop = find(~GoodCrop);
                for Iuc=1:1:numel(UncalibCrop)
                    for Iep=1:1:size(AllSI,1)
                        try
                            AllSI(Iep,UncalibCrop(Iuc)).CatData = ...
                                PhotCalibTrans.nanFillMagCols(AllSI(Iep,UncalibCrop(Iuc)).CatData);
                            if ~isempty(AllSI(Iep,UncalibCrop(Iuc)).HeaderData)
                                AllSI(Iep,UncalibCrop(Iuc)).HeaderData = ...
                                    PCuncalib.photCalibTransToHeader(AllSI(Iep,UncalibCrop(Iuc)).HeaderData);
                            end
                        catch ME
                            fprintf('pipelineI: NaN-fill of uncalibrated epoch %d crop %d failed: %s\n', ...
                                    Iep, UncalibCrop(Iuc), ME.message);
                        end
                    end
                end
            end

            % Add LimMag and BackMag
            % LimMag is applied to all the crops, including those with an
            % empty catalog, so that LIMMAG is always present in the header
            % (undefined value when it can not be estimated)
            [Coadd] = imProc.calib.limmag(Coadd, Args.LimMagArgs{:});  
            [Coadd(NotIsEmptyCat)] = imProc.calib.backmag(Coadd(NotIsEmptyCat), 'KeyZP',Args.KeyZP, Args.BackMagArgs{:});   
            % Add LimMag and BackMag / AllSI (after propagation to all
            % images)
            [AllSI] = imProc.calib.limmag(AllSI, Args.LimMagArgs{:});  % 0.3s
            [AllSI] = imProc.calib.backmag(AllSI, 'KeyZP',Args.KeyZP, Args.BackMagArgs{:}); % 0.2s
            % Add XFULL/YFULL
            [~,Coadd(NotIsEmptyCat)] = imProc.cat.addXYfull(Coadd(NotIsEmptyCat));
            % Add PSF fraction to header
            [~,Coadd(NotIsEmptyCat)] = imProc.psf.aperFrac(Coadd(NotIsEmptyCat), 'AperRadius',Args.AperRadius);

            % Known asteroids: matched after the photometric calibration, so
            % that OnlyMP (the Asteroids.Known product) carries the calibrated
            % magnitudes of the coadd catalog (issue #1423).
            if Args.AddKnownAst && AnyCoaddExist
                % slower with parfor
                OnlyMP = AstroCatalog([1, Nsub]);
                % one call per sub image: a failure (e.g., a bad orbit, #1410)
                % must not lose the visit - that sub image gets no known-asteroid
                % matches (empty asteroid list: same NaN DistMP column as the others)
                for Isub=find(NotIsEmptyCoadd(:).')
                    try
                        [OnlyMP(Isub),~,Coadd(Isub)] = imProc.match.match2solarSystem(Coadd(Isub), 'JD',[], 'GeoPos',Args.GeoPos, 'OrbEl',Args.OrbEl, 'SearchRadius',Args.AsteroidSearchRadius, 'INPOP',Args.INPOP);  % 7 s for all sub images
                    catch ME_Ast
                        if isempty(Status.KnownAstFailed)
                            Status.KnownAstFailed = sprintf('crop %03d: %s / %s @ line %d', Isub, ME_Ast.message, ME_Ast.stack(1).name, ME_Ast.stack(1).line);
                        else
                            Status.KnownAstFailed = sprintf('%s; crop %03d', Status.KnownAstFailed, Isub);
                        end
                        [OnlyMP(Isub),~,Coadd(Isub)] = imProc.match.match2solarSystem(Coadd(Isub), 'JD',[], 'GeoPos',Args.GeoPos, 'AstCat',AstroCatalog, 'SearchRadius',Args.AsteroidSearchRadius);
                    end
                end
                if ~isempty(Status.KnownAstFailed)
                    warning('Known-asteroid matching failed - saved without known-asteroid matches: %s', Status.KnownAstFailed);
                end

                Nast = OnlyMP.sizeCatalog;
                if sum(Nast)>0
                    % add CropID, Node, Mount, Cam, ID_COADD:
                    Cols = {'NODENUMB', 'MOUNTNUM', 'CAMNUM', 'ID_COADD'};
                    StKey = Coadd.getStructKey(Cols);
                    
                    AllCols = {'CROPID', Cols{:}};
                    for Isub=1:1:Nsub
                        if Nast(Isub)>0
                            Vals  = struct2array(StKey(Isub));
                            Nrow = size(OnlyMP(Isub).Catalog,1);
                            OnlyMP(Isub).insertMultiCol(repmat([Isub, Vals], Nrow,1), AllCols, repmat({''},1, numel(AllCols)));
                        end
                    end
                    OnlyMP = OnlyMP.merge('IsTable',true);
                else
                    OnlyMP = AstroCatalog;
                end
            else
                OnlyMP = AstroCatalog;
            end

            % Spatial density of the detected sources (issue #1274).
            % Independent of the steps above; writes SPATQ50/75/90/95 and
            % SPATNBIN. Coadd images only - a single epoch has too few
            % sources per grid cell for the quantiles to mean anything.
            % ~0.4 ms per crop.
            if Args.AddSpatialDensity
                [~,Coadd(NotIsEmptyCat)] = imProc.cat.starsSpatialDensity(Coadd(NotIsEmptyCat), Args.SpatialDensityArgs{:});
            end

            % Give the source-less crops the column set of the visit (#1226).
            % A crop which extracted nothing - e.g. one whose background
            % estimation failed - ends with a catalogue that has neither rows
            % nor columns, and a catalogue without columns cannot be written as
            % a FITS binary table, so no data product would be saved for it at
            % all. With the columns in place it is saved as a zero-row
            % catalogue, whose header records why it is empty.
            % Done here, after every stage that adds columns, so that the empty
            % catalogues match the ones actually written for this visit.
            AllSI = imProc.cat.fillEmptyCatColumns(AllSI);

            % Processing status (issue #1318): the PSTATUS header keyword, a
            % bit mask of the steps which produced no result for that image.
            % Written last, when every product of the visit exists, so that
            % the sub image group bits are final. A header keyword is not
            % worth a visit, hence the catch.
            try
                [AllSI, Coadd] = imProc.quality.updateProcStatus(AllSI, Coadd, MS, PC, ...
                                        'IsGood',IsGood, 'FewSrc',IsFewSrc, ...
                                        'HighBkgGrad',IsHighBkgGrad, 'NoRelZP',NoRelZPbit);
            catch ME
                fprintf('pipelineI: processing status (PSTATUS) not written: %s\n', ME.message);
            end

            % Finish
            %ProcessingStep = 1000;
        catch ME
            Status.PipeI   = false;
            Status.ME      = ME;
                        
%             TableRaw.FileName   = strings(RawImageList(:));
            TableRaw.FileName   = RawImageListAll(:);
            TableRaw.Exception(TableRaw.SelectedImages)  = true(numel(RawImageList), 1); % Exception in this stage will have PrePrepOK = true

            % TableRaw is populated!
            AllSI    = [];
            MS       = [];
            Coadd    = [];
            OnlyMP   = [];
            JD       = [];
            GaiaCone = [];

        end
    end % if Status.Success
end


function RefCat = gaiaConeRefCat(GaiaCone, Isub, AI, MakeCopy)
    % The raw Gaia cone of a sub image, if it covers the sky footprints of
    % the given images (issue #1348); [] otherwise, which makes
    % imProc.cat.addColor search the catalog itself.
    % Input  : - The GaiaCone structure array (1 x sub image), or [].
    %          - Sub image index.
    %          - AstroImage array of that sub image. Images without sky
    %            coordinates (failed astrometry) are ignored.
    %          - Return a copy (true), or a handle to the cone (false) for a
    %            consumer that copies it at the point of use.
    % Output : - AstroCatalog or [].
    % Author : Alexander Gioffe (Sep 2026)

    RefCat = [];
    if isempty(GaiaCone) || numel(GaiaCone)<Isub || isempty(GaiaCone(Isub).Cat) || isemptyCatalog(GaiaCone(Isub).Cat)
        return;
    end

    % the footprint of each image: the bounding circle of its sources,
    % as addColor searches it
    Covers = true;
    Nim    = numel(AI);
    for Iim=1:1:Nim
        Cat = AI(Iim).CatData;
        if Covers && ~isemptyCatalog(Cat) && all(ismember({'RA','Dec'}, Cat.ColNames))
            [CircRA, CircDec, CircR] = Cat.boundingCircle('OutUnits','rad', 'CooType','sphere');
            if isfinite(CircRA) && isfinite(CircDec) && isfinite(CircR)
                Covers = imProc.cat.coneCovers(GaiaCone(Isub), CircRA, CircDec, CircR);
            end
        end
    end

    if Covers
        if MakeCopy
            RefCat = GaiaCone(Isub).Cat.copy;
        else
            RefCat = GaiaCone(Isub).Cat;
        end
    end
end


function Retry = fieldGridPointing(Header, Args)
    % The camera pointing at the FIELDID grid centre, for the astrometry retry (issue #1350)
    %   The camera offset from the mount is taken from the header itself
    %   (RA/DEC relative to M_JRA/M_JDEC), which stays consistent when the
    %   recorded pointing is frozen, and is applied at the grid centre.
    % Input  : - The AstroHeader of a sub image.
    %          - pipelineI Args (KeyFieldID, FieldGridN, AstRetryMinDist).
    % Output : - A structure with FieldID, HeaderRA, HeaderDec, RA, Dec
    %            (retry camera pointing) [deg], and Offset (header to retry
    %            camera pointing) [deg]. [] if the FIELDID is not a grid field,
    %            a pointing keyword is missing, or the header mount pointing
    %            is within AstRetryMinDist of the grid centre.
    RAD   = 180./pi;
    Retry = [];

    FieldID = Header.getValSimple(Args.KeyFieldID);
    if ~isnumeric(FieldID)
        FieldID = str2double(extractBefore([char(FieldID) '.'], '.'));  % strip a '.' extension, e.g. '1746.GBMTrigID...'
    end
    Grid = celestial.grid.tile_the_sky(Args.FieldGridN(1), Args.FieldGridN(2));  % [rad]

    Coo = cellfun(@(K) toDouble(Header.getValSimple(K)), {'RA','DEC','M_JRA','M_JDEC'})./RAD;
    if isscalar(FieldID) && FieldID==fix(FieldID) && FieldID>=1 && FieldID<=size(Grid,1) && all(isfinite(Coo))
        GridRA  = Grid(FieldID,1);
        GridDec = Grid(FieldID,2);
        if celestial.coo.sphere_dist(Coo(3), Coo(4), GridRA, GridDec).*RAD > Args.AstRetryMinDist
            [CamDist, CamPA] = celestial.coo.sphere_dist(Coo(3), Coo(4), Coo(1), Coo(2));
            [RA, Dec]        = celestial.coo.add_offset(GridRA, GridDec, CamDist, CamPA);
            Retry.FieldID   = FieldID;
            Retry.HeaderRA  = Coo(1).*RAD;
            Retry.HeaderDec = Coo(2).*RAD;
            Retry.RA        = RA.*RAD;
            Retry.Dec       = Dec.*RAD;
            Retry.Offset    = celestial.coo.sphere_dist(Coo(1), Coo(2), RA, Dec).*RAD;
        end
    end
end


function Val = toDouble(Val)
    % A header value as a double scalar (NaN if not numeric)
    if ~isnumeric(Val)
        Val = str2double(Val);
    end
    if ~isscalar(Val)
        Val = NaN;
    end
    Val = double(Val);
end


function C = localCluster(~)
    % A 'local' cluster with a job storage location private to this process.
    %   Two MATLAB clients on one machine (the two LAST demons, one per
    %   DataDir) cannot both start a pool from the shared default location:
    %   both fail with "Parallel pool failed to start ... validate the
    %   profile 'local'", pipelineI then throws, and the demon moves the
    %   whole visit to failed/.
    C = parcluster('local');
    JSL = fullfile(tempdir, sprintf('matlab_jsl_%d', feature('getpid')));
    if ~isfolder(JSL)
        mkdir(JSL);
    end
    C.JobStorageLocation = JSL;
end
