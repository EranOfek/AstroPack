function Result = coaddOnDemand(Request, Args)
    % Coadd of the LAST visit coadds around one sky position, for an on-demand job
    %   The science part of an on-demand coadd:
    %   1. The pixel grid is that of the reference grid cell nearest to
    %      the position (pipeline.last.coadd.onDemandWindow), so that the
    %      coadd is pixel-aligned with the grid reference.
    %   2. The visits are those whose crops cover the circle of 'radius'
    %      around the position (pipeline.last.coadd.selectOnDemandVisits),
    %      in the JD range, or from the list of image IDs (then only the
    %      listed crops), passing the quality limits, at most max_nepoch,
    %      the sharpest first.
    %   3. The coadd is built by pipeline.last.reference.buildRefImages on
    %      a window of at least 1716 x 1716 pix, so that the source
    %      extraction never takes the FFT filtering of small images, and
    %      the output window is cut from it. A visit may cover only part of
    %      the window: the edges are then shallower.
    %   4. Before stacking, the visits are scaled by their PT_ZP to a
    %      common zero point of 25 (imProc.stack.getFluxMatch). The coadd is
    %      calibrated from its own catalog (PT_ZP); if that fails, see
    %      pipeline.last.coadd.onDemandZeroPoint.
    %   5. The files, named by the job ID, are written to the output
    %      directory: <job_id>_Image.fits, _Mask.fits, _PSF.fits (product
    %      'image'), <job_id>_Cat.<format> (product 'catalog'), and the
    %      summary <job_id>.json. The difference image (product 'diff') is
    %      not made yet: a warning says so.
    %   The header is that of buildRefImages, with LEVEL = 'coadd', without
    %   ID_REF and REFGRID, and with ZPSOURCE ('calib', 'input' or 'none'),
    %   GRIDCELL (REFID of the grid cell of the pixel grid) and JOBID.
    % Input  : - A request structure (e.g., the decoded request.json), see
    %            pipeline.last.queryDB.readOnDemandRequest:
    %            ra_deg, dec_deg - J2000.0 position [deg].
    %            jd_start, jd_end - Optional JD range of the visits.
    %            image_ids - Optional list of crop IDs (id_coadd, as text),
    %                   instead of the JD range.
    %            job_id - The job name, a UUID; names the output files.
    %            output_dir - The directory of the output files.
    %            params - Optional structure of options, see
    %                   pipeline.last.coadd.readOnDemandCoaddOptions:
    %                   radius, size_pix, stack_method, max_nepoch,
    %                   products; and max_fwhm (per visit), min_limmag,
    %                   max_airmass (per crop), output_format (of the
    %                   catalog: 'parquet' (default) | 'csv').
    %          * ...,key,val,...
    %            'DB' - A client of the LAST database (see
    %                   pipeline.last.queryDB.onDemandDB): the native client
    %                   db.mex.ClickHouseClient; db.Db is not accepted. If
    %                   empty, then a native client is opened. Default is [].
    %            'BasePath' - Base paths of the LAST data, searched in order
    %                   for each input file. Default is pipeline.last.path.dataBasePaths.
    %            'RefPath' - Directory of the grid references, for the
    %                   difference image (not made yet). Default is "/Data/refs_pII/out".
    %            'RefTable' - The reference grid table (see
    %                   pipeline.last.coadd.onDemandWindow). If empty, then
    %                   loaded from 'RefTableName'. Default is [].
    %            'RefTableName' - File of the reference grid table.
    %                   Default is 'LAST_RefIm_Grid_v3.mat'.
    %            'BuildFun' - The function that builds the coadd, called
    %                   with the arguments of buildRefImages (to be
    %                   replaced in unit tests only).
    %                   Default is @pipeline.last.reference.buildRefImages.
    % Output : - A structure with the fields:
    %            Coadd - An AstroImage of the output window (Image, Mask,
    %                   PSF, Back, Var, catalog); empty if no visit is used.
    %            Window - The pixel grid (see onDemandWindow).
    %            Selection - The visit selection (see selectOnDemandVisits).
    %            Info - The Info output of buildRefImages.
    %            Nepoch - Number of stacked visits.
    %            ZPSource - "calib", "input" or "none".
    %            Warnings - A cell array of warning texts.
    %            Files - The files written (string array).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: Req = struct('ra_deg',260.5709627, 'dec_deg',58.8638455, 'jd_start',2461167, 'jd_end',2461187, ...
    %                       'job_id','123e4567-e89b-12d3-a456-426614174000', 'output_dir','/tmp/od');
    %          R = pipeline.last.coadd.coaddOnDemand(Req);
    %          Req.params = struct('radius',120, 'size_pix',512, 'max_fwhm',4, 'products',{{'image','catalog'}});
    %          R = pipeline.last.coadd.coaddOnDemand(Req);

    arguments
        Request struct
        Args.DB           = [];
        Args.BasePath     = pipeline.last.path.dataBasePaths();
        Args.RefPath      = "/Data/refs_pII/out";
        Args.RefTable     = [];
        Args.RefTableName = 'LAST_RefIm_Grid_v3.mat';
        Args.BuildFun     = @pipeline.last.reference.buildRefImages;
    end
    % pixel scale [arcsec] and the smallest build window [pix] (the size of a reference image)
    PixScale = 1.25;
    MinBuild = 1716;

    % the request and the options of this function
    ErrId      = 'pipeline:last:coadd:coaddOnDemand:request';
    [Par, Opt] = pipeline.last.queryDB.readOnDemandRequest(Request, ...
                     'ExtraParams',["radius","size_pix","stack_method","max_nepoch","products"], 'ErrorId',ErrId);
    Par = pipeline.last.coadd.readOnDemandCoaddOptions(Par, Opt, 'PixScale',PixScale, 'ErrorId',ErrId);

    % the database client: the native one, never the Java client db.Db
    DB = pipeline.last.queryDB.onDemandDB(Args.DB);

    % the pixel grid: build window of at least MinBuild pix, output window cut from it
    BuildSize = max(Par.OutSize, MinBuild);
    Window    = pipeline.last.coadd.onDemandWindow(Par.RA, Par.Dec, BuildSize, Par.OutSize, ...
                                                   'RefTable',Args.RefTable, 'RefTableName',Args.RefTableName, 'PixScale',PixScale);

    % the visits: the FWHM limit per visit, the other limits per crop
    IsFWHM  = strcmp(Par.Constraints(:,1), 'fwhm');
    MaxFWHM = Inf;
    if any(IsFWHM)
        MaxFWHM = Par.Constraints{IsFWHM,2}(2);
    end
    ParCrop = Par;
    ParCrop.Constraints = Par.Constraints(~IsFWHM,:);
    Selection = pipeline.last.coadd.selectOnDemandVisits(ParCrop, DB, Window, Par.Radius, ...
                    'MaxFWHM',MaxFWHM, 'MaxNepoch',Par.MaxNepoch, 'PixScale',PixScale);

    Result.Window    = Window;
    Result.Selection = Selection;
    Result.Coadd     = AstroImage.empty;
    Result.Info      = [];
    Result.Nepoch    = 0;
    Result.ZPSource  = "none";
    Result.Warnings  = {};
    Result.Files     = strings(0,1);
    if ~isempty(Selection.NotFound)
        Result.Warnings{end+1} = sprintf('%d of the requested images not found or not passing the quality limits', numel(Selection.NotFound));
    end

    if isempty(Selection.Visits)
        Result.Warnings{end+1} = 'No visit covers the circle around the position';
    else
        % the input crops for buildRefImages: those of the selected visits (only the
        % listed ones with a list of image IDs), with the limits per crop
        Filter = db.util.genInClause(Selection.GroupByFields, Selection.Visits);
        if ~isempty(Selection.CropIds)
            Filter = Filter + " AND " + db.util.genInClause("id_coadd", arrayfun(@(S) sscanf(S,'%lu'), Selection.CropIds));
        end
        if ~isempty(ParCrop.Constraints)
            Filter = Filter + " AND " + string(db.Db.genWhereClause(ParCrop.Constraints, 'AddWhere',false));
        end

        % build the coadd on the build window: every selected visit, also if it covers only part of it
        [Coadd, Result.Info] = Args.BuildFun(1, 'DB',DB, 'RefTable',Window.RefTable, 'RefWCS',Window.WCS, ...
                        'RefName',Par.JobId, 'Naxis1',BuildSize, 'Naxis2',BuildSize, 'PixScale',PixScale, ...
                        'QueryFilter',Filter, 'MinCoverage',0, 'MaxEpochFWHM',Inf, 'MaxNepoch',Inf, ...
                        'MinEpoch',1, 'MinEpochAction','skip', 'StackMethod',Par.Method, 'BasePath',cellstr(Args.BasePath), ...
                        'Write2Disk',false, 'Write2DB',false, 'StopOnError',true, 'Verbose',0);

        if isempty(Coadd) || isempty(Coadd.Image)
            Result.Warnings{end+1} = 'The coadd could not be built from the selected visits';
        else
            Result.Nepoch = Coadd.HeaderData.getVal('NEPOCH');

            % the zero point: own calibration, else that of the input scaling (wrobust only)
            [Coadd, Result.ZPSource, ZPWarning] = pipeline.last.coadd.onDemandZeroPoint(Coadd, Par.Method);
            Result.Warnings = [Result.Warnings, ZPWarning];

            % the output window, cut from the build window (image, masks, catalog, WCS)
            if Par.OutSize<BuildSize
                Coadd = Coadd.crop(Window.OutSec);
            end

            % mark the product as an on-demand coadd, not a reference
            Coadd.HeaderData = deleteKey(Coadd.HeaderData, {'ID_REF','REFGRID'});
            Coadd.HeaderData = replaceVal(Coadd.HeaderData, {'LEVEL','ZPSOURCE','GRIDCELL','JOBID'}, ...
                                          {'coadd', char(Result.ZPSource), Window.GridRefId, char(Par.JobId)});
            Result.Coadd = Coadd;

            % the image and catalog files
            Result.Files = pipeline.last.coadd.writeOnDemandCoadd(Coadd, Par.Products, Par.OutputDir, Par.JobId, Par.OutputFormat);
        end
    end
    if ismember("diff", Par.Products)
        Result.Warnings{end+1} = 'The difference image is not made yet';
    end

    % the summary of the job
    Result.Files(end+1,1) = pipeline.last.onDemand.writeSummary(summary(Result, Par, Args.RefPath), Par.OutputDir, Par.JobId);
end

%% Local functions

function S = summary(Result, Par, RefPath)
    % The summary of the job, for <job_id>.json
    Sel = Result.Selection;
    S.job_id              = Par.JobId;
    S.product             = "coadd";
    S.status              = "ok";
    if Result.Nepoch==0
        S.status = "no_coadd";
    end
    S.ra_deg              = Par.RA;
    S.dec_deg             = Par.Dec;
    S.radius_arcsec       = Par.Radius;
    S.size_pix            = Par.OutSize;
    S.build_size_pix      = Result.Window.BuildSize;
    S.grid_cell           = Result.Window.GridRefId;
    S.stack_method        = Par.Method;
    S.jd_range            = Par.RangeJD;
    S.image_ids_requested = numel(Par.ImageIds);
    S.image_ids_not_found = Sel.NotFound;
    S.max_nepoch          = Par.MaxNepoch;
    S.crops_found         = Sel.CropsFound;
    S.visits_found        = Sel.VisitsFound;
    S.visits_rejected     = struct('coverage',Sel.RejectedCoverage, 'fwhm',Sel.RejectedFWHM, 'max_nepoch',Sel.RejectedCap);
    S.visits_selected     = height(Sel.Visits);
    S.nepoch              = Result.Nepoch;
    S.zp_source           = Result.ZPSource;
    S.zp                  = NaN;
    S.limmag              = NaN;
    S.covered_fraction    = 0;
    if ~isempty(Result.Coadd)
        S.zp     = double(Result.Coadd.HeaderData.getVal('PT_ZP'));
        S.limmag = double(Result.Coadd.HeaderData.getVal('LIMMAG'));
        % the fraction of the output pixels with data (visits may cover part of the image)
        S.covered_fraction = mean(isfinite(Result.Coadd.Image(:)));
    end
    S.products            = Par.Products;
    S.ref_path            = string(RefPath);
    S.warnings            = Result.Warnings;
    S.files               = Result.Files;
    S.created_utc         = pipeline.last.onDemand.utcNow();
end
