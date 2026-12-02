function [AllSI, Status, Info] = singleImageI(RawFile, Args)
    % Reduce a single LAST raw image into processed crops with pipelineI
    %   Runs pipeline.last.pipes.pipelineI on one raw image, as a visit of
    %   one epoch, and returns the epoch crops: calibrated images, masks,
    %   PSFs and catalogs with astrometry and photometric calibration, as
    %   in production. Nothing is written unless 'Write' is true.
    %   Calibration: the given 'CI', or the master dark and twilight flat
    %   nearest in time to the image, from 'CalibPath'.
    %   Photometry: PH_* keywords (simple Gaia ZP of each crop) and PT_*
    %   keywords with calibrated MAG_* columns (fitPhotCalibTrans of the
    %   one-image coadd, i.e. of the image itself).
    %   The coadd and the other visit products are made by pipelineI and
    %   discarded; the coadd-only steps are switched off by default.
    %   Takes ~2 min per image without parfor (2025 test: 24 crops).
    %
    % Input  : - Raw image file name, with path.
    %          * ...,key,val,...
    %            'CI' - A CalibImages object with the dark (Bias) and flat.
    %                   If empty, they are read from 'CalibPath'.
    %                   Default is [].
    %            'CalibPath' - Directory of the master calibration images.
    %                   If empty, the 'calib' directory of the camera, found
    %                   in the raw file path (.../LAST.NN.MM.CC/calib).
    %                   Default is ''.
    %            'DarkTemplate' - Dark file template in 'CalibPath'.
    %                   Default is '*dark_proc_Image*.fits'.
    %            'FlatTemplate' - Flat file template in 'CalibPath'.
    %                   Default is '*twflat_proc_Image*.fits'.
    %            'MaxCalibAgeDays' - Warn if the dark or flat read from
    %                   'CalibPath' is older or newer than this [day].
    %                   Default is 30.
    %            'CropID' - Crops to return (and write). Empty for all.
    %                   All crops are processed in any case.
    %                   Default is [].
    %            'Write' - Write the crops products. Default is false.
    %            'OutPath' - Directory for the written products.
    %                   Default is '' (current directory).
    %            'OutProduct' - Products to write.
    %                   Default is ["Image", "Mask", "PSF", "Cat"].
    %            'OverWrite' - Overwrite existing files. Default is false.
    %            'UseParfor' - Use parfor inside pipelineI. Default is false.
    %            'Nworkers' - Number of parfor workers. Default is 8.
    %            'MagType' - 'mag' | 'lup'. Default is 'mag' (as PipelineDemon).
    %            'NaNUncalibMag' - NaN-fill the magnitudes of crops that
    %                   were not calibrated. Default is true (as PipelineDemon).
    %            'pipelineIArgs' - Additional pipelineI key/val arguments;
    %                   they override the defaults above, e.g.
    %                   {'AddKnownAst',true}. 'prePrepArgs' given here are
    %                   kept, with MinNim=1 appended.
    %                   Default is {}.
    %            'Verbosity' - 0 silent, 1 report calibration and timing.
    %                   Default is 0.
    % Output : - AstroImage [1 x Ncrop] of the processed crops.
    %          - pipelineI Status structure.
    %          - Info structure: RawFile, DarkFile, FlatFile, DarkAgeDays,
    %            FlatAgeDays (NaN when 'CI' is given), CropID, OutFiles
    %            (written file names, [] if 'Write' is false), RunTime [s].
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % <Unknown Bugs>: The calibration search does not check the master
    %            quality; a camera calib directory may hold only old darks
    %            (e.g. LAST.01.01.01 in the archive: darks up to 2023) - the
    %            'MaxCalibAgeDays' warning reports it.
    % Example: AllSI = pipeline.last.pipes.singleImageI('/path/LAST.01.01.01_20250731.201518.288_clear_1454_001_001_001_sci_raw_Image_1.fits.fz');
    %          [AllSI,~,Info] = pipeline.last.pipes.singleImageI(File, 'CropID',[1 13], 'Write',true, 'OutPath','/tmp/out');
    %
    % Design note - planned replacement ("option C", issue #1335):
    %   This function is a thin wrapper: pipelineI runs the whole visit
    %   chain on one epoch, so the matched sources, the coadd of the one
    %   image and its photometric calibration are computed and thrown away
    %   (2025 test, one image, no parfor: 28 s per-image stage, 65 s visit
    %   stage, 25 s final steps). pipelineI needs one change for it: a
    %   single epoch takes the coadd calibration with zero relative ZP.
    %   The planned design, if the tool is to be run often:
    %   1. Move the per-image stage of pipelineI into a new function, e.g.
    %      pipeline.last.pipes.pipelineIEpoch(AI, CI, Args) -> [AllSI, Info]:
    %      basicCalib, MIDJD, images2subImages, generateImageID,
    %      multiIterExtractor (+maskHoles), astrometryVisitSubImage (+ the
    %      FIELDID retry), addCoordinates2catalog, addColor, streaks
    %      (addSkyCoo, addStreak2Mask), fwhm, header airmass, quality flags
    %      (IsGood, MaxFracGrad, IsFailedBack, no-PSF/no-WCS counts),
    %      writeStat2Header, forced photometry, addPrimary, sort by Dec,
    %      catalog airmass, addXYfull, aperFrac, photometricZP (PH_*).
    %      In pipelineI today: from basicCalib to photometricZP (lines
    %      ~395-845 as of Dec 2026). prePrep stays in the callers.
    %   2. pipelineI calls it and keeps the visit stage (matched sources,
    %      relative ZP, drift, coadd, coadd calibration, propagation to the
    %      epochs, limmag, known asteroids, PSTATUS).
    %   3. singleImageI calls prePrep (MinNim=1), the new function, then
    %      fitPhotCalibTrans on each epoch crop (PT_*), limmag/backmag,
    %      fillEmptyCatColumns and PSTATUS. Expected ~30-40 s per image.
    %      The crop selection can then be made before the extraction
    %      (images2subImages on the selected crops only).
    %   4. Acceptance: on a control visit, pipelineI before/after gives
    %      identical products (images, catalogs, headers except PIPEVER and
    %      times) and no longer run time.
    %   Differences to expect from this wrapper: PT_* from the crop itself
    %   instead of the coadd of the crop (the same pixels, re-extracted).

    arguments
        RawFile
        Args.CI                          = [];
        Args.CalibPath                   = '';
        Args.DarkTemplate                = '*dark_proc_Image*.fits';
        Args.FlatTemplate                = '*twflat_proc_Image*.fits';
        Args.MaxCalibAgeDays             = 30;
        Args.CropID                      = [];
        Args.Write logical               = false;
        Args.OutPath                     = '';
        Args.OutProduct                  = ["Image", "Mask", "PSF", "Cat"];
        Args.OverWrite logical           = false;
        Args.UseParfor logical           = false;
        Args.Nworkers                    = 8;
        Args.MagType                     = 'mag';
        Args.NaNUncalibMag logical       = true;
        Args.pipelineIArgs cell          = {};
        Args.Verbosity                   = 0;
    end

    Tstart  = tic;
    RawFile = char(RawFile);
    if ~isfile(RawFile)
        error('singleImageI:noFile', 'Raw file not found: %s', RawFile);
    end
    FN    = AstroFileName(RawFile);
    JDraw = FN.julday;

    Info = struct('RawFile',RawFile, 'DarkFile','', 'FlatFile','', ...
                  'DarkAgeDays',NaN, 'FlatAgeDays',NaN, 'CropID',[], ...
                  'OutFiles',[], 'RunTime',NaN);

    % calibration images
    if isempty(Args.CI)
        CalibPath = Args.CalibPath;
        if isempty(CalibPath)
            CalibPath = cameraCalibPath(RawFile, char(FN.ProjName(1)));
        end
        CI = CalibImages;
        [CI.Bias, Info.DarkFile, Info.DarkAgeDays] = nearestCalib(CalibPath, Args.DarkTemplate, JDraw, 'ID_DARK');
        [CI.Flat, Info.FlatFile, Info.FlatAgeDays] = nearestCalib(CalibPath, Args.FlatTemplate, JDraw, 'ID_FLAT');
        if abs(Info.DarkAgeDays) > Args.MaxCalibAgeDays
            showWarning('singleImageI:oldDark', 'Dark is %.0f days from the image: %s', Info.DarkAgeDays, Info.DarkFile);
        end
        if abs(Info.FlatAgeDays) > Args.MaxCalibAgeDays
            showWarning('singleImageI:oldFlat', 'Flat is %.0f days from the image: %s', Info.FlatAgeDays, Info.FlatFile);
        end
        if Args.Verbosity > 0
            fprintf('singleImageI: dark %s (%.1f d)\n', Info.DarkFile, Info.DarkAgeDays);
            fprintf('singleImageI: flat %s (%.1f d)\n', Info.FlatFile, Info.FlatAgeDays);
        end
    else
        CI = Args.CI;
    end

    % pipelineI arguments: one epoch allowed; coadd-only steps off
    UserArgs    = Args.pipelineIArgs;
    IndPrePrep  = find(strcmpi(UserArgs(1:2:end), 'prePrepArgs'), 1, 'last');
    PrePrepArgs = {};
    if ~isempty(IndPrePrep)
        PrePrepArgs = UserArgs{2*IndPrePrep};
        UserArgs(2*IndPrePrep-1:2*IndPrePrep) = [];
    end
    PipeArgs = [{'UseParfor',Args.UseParfor, 'Nworkers',Args.Nworkers, ...
                 'MagType',Args.MagType, 'NaNUncalibMag',Args.NaNUncalibMag, ...
                 'AddKnownAst',false, 'AddMergedCat',false, 'AddNdet',false, ...
                 'AddSpatialDensity',false}, ...
                UserArgs(:).', ...
                {'prePrepArgs', [PrePrepArgs(:).', {'MinNim',1}]}];

    [Status, ~, AllSI] = pipeline.last.pipes.pipelineI({RawFile}, CI, PipeArgs{:});

    if ~Status.PipeI
        if isfield(Status, 'Msg') && ~isempty(Status.Msg)
            Reason = Status.Msg;
        elseif ~isempty(Status.ME)
            Reason = sprintf('%s (%s, line %d)', Status.ME.message, Status.ME.stack(1).name, Status.ME.stack(1).line);
        else
            Reason = 'no reason given';
        end
        error('singleImageI:pipelineIFailed', 'pipelineI failed on %s: %s', RawFile, Reason);
    end

    % select crops
    Ncrop = size(AllSI, 2);
    if isempty(Args.CropID)
        CropID = 1:Ncrop;
    else
        CropID = Args.CropID(:).';
        if any(CropID < 1 | CropID > Ncrop | CropID ~= round(CropID))
            error('singleImageI:badCropID', 'CropID must be integers in 1..%d', Ncrop);
        end
    end
    AllSI       = AllSI(1, CropID);
    Info.CropID = CropID;

    % write products, with the LAST proc file names
    if Args.Write
        FNout = AstroFileName(RawFile);
        FNout.Level    = "proc";
        FNout.FileType = extractBefore(FNout.FileType + ".", ".");
        FNout.duplicateCrop(Ncrop);
        FNout.reorderEntries(CropID);
        FNout.JD = FNout.julday;
        OutPath = Args.OutPath;
        if isempty(OutPath)
            OutPath = pwd;
        end
        [~, FNout] = imProc.io.saveProductImage(AllSI, FNout, 'Path',OutPath, 'AddSubDir',false, ...
                                               'OutProduct',Args.OutProduct, 'OverWrite',Args.OverWrite, ...
                                               'WriteEmptyCat',true);
        Info.OutFiles = FNout;
    end

    Info.RunTime = toc(Tstart);
    if Args.Verbosity > 0
        fprintf('singleImageI: %d crops in %.0f s\n', numel(CropID), Info.RunTime);
    end
end


function CalibPath = cameraCalibPath(RawFile, ProjName)
    % The camera directory in the raw file path, e.g. .../LAST.01.01.01/,
    % holds calib/ in both the node and the archive layouts.
    Parts = strsplit(fileparts(RawFile), filesep);
    Icam  = find(strcmp(Parts, ProjName), 1, 'last');
    if isempty(Icam)
        error('singleImageI:noCalibPath', ...
              'No %s directory in the path of %s - give ''CalibPath'' or ''CI''', ProjName, RawFile);
    end
    CalibPath = fullfile(strjoin(Parts(1:Icam), filesep), 'calib');
end


function [AI, FileName, AgeDays] = nearestCalib(CalibPath, Template, JD, KeyID)
    % Master calibration image nearest in time to JD, as
    % PipelineDemon.loadCalib with 'BiasNearJD'/'FlatNearJD'.

    PWD     = pwd;
    Cleanup = onCleanup(@() cd(PWD));   % AstroFileName cd's to 'Path'
    FNc = AstroFileName(Template, 'Path',CalibPath);
    if FNc.nFiles==0
        error('singleImageI:noCalib', 'No files matching %s in %s', Template, CalibPath);
    end
    [~, NearJD, FNc] = FNc.selectNearest2JD(JD);
    FNc.Path = CalibPath;
    AI       = AstroImage.readFileNamesObj(FNc, 'AddProduct',{'Mask'});
    FileName = char(fullfile(CalibPath, FNc.genFile));
    AgeDays  = JD - NearJD;

    % old masters have no image ID (as PipelineDemon.loadCalib)
    if isnan(AI.HeaderData.getVal(KeyID))
        SpProjName = split(char(FNc.ProjName(1)), '.');
        AI.HeaderData.deleteKey('CROPID');
        AI.HeaderData.insertKey({'NODENUMB', str2double(SpProjName{2}), ''; ...
                                 'MOUNTNUM', str2double(SpProjName{3}), ''; 'CROPID', 0, ''});
        AI = imProc.db.generateImageID(AI, 'KeyID',KeyID);
    end
end


function showWarning(Id, varargin)
    % A warning shown even when startup.m has switched all warnings off
    % (its default, issue #1521); the warning state is restored.
    State = warning('on', Id);
    warning(Id, varargin{:});
    warning(State);
end
