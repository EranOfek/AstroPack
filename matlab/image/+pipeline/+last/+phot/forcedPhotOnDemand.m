function Result = forcedPhotOnDemand(Request, Args)
    % Forced photometry at one sky position in the LAST coadd images, for an on-demand job
    %   The science part of the on-demand forced photometry service
    %   (ultrasat.services.on_demand.forced_photometry): finds the coadd
    %   images (visit crops) that cover the position in last1.image_visit,
    %   in a JD range, or takes a list of images; measures them with
    %   pipeline.last.phot.forcedPhotFiles (image cutouts); writes a table
    %   with a line per image, <job_id>.<format>, and the summary of the
    %   job, <job_id>.json, to the output directory of the request.
    %   Nothing is written to the database.
    %   The magnitudes use PT_ZP only: an image without PT_ZP gets NaN
    %   magnitudes and calibrated fluxes, so that a light curve does not mix
    %   two calibrations.
    % Input  : - A request structure (e.g., the decoded request.json), see
    %            pipeline.last.queryDB.readOnDemandRequest:
    %            ra_deg, dec_deg - J2000.0 position [deg].
    %            jd_start, jd_end - Optional JD range of the images.
    %            image_ids - Optional list of image IDs (id_coadd, as
    %                   text), instead of the JD range. With neither, all
    %                   the images of the position are measured.
    %            job_id - The job name, a UUID; names the output files.
    %            output_dir - The directory of the output files.
    %            params - Optional structure of options:
    %                   fixed_pos - If true, then the PSF is fitted exactly at
    %                          the position. Default is true.
    %                   max_fwhm, min_limmag, max_airmass - Image quality
    %                          limits, applied also to a list of images.
    %                          Default is no limit.
    %                   output_format - 'parquet' (default) | 'csv'.
    %          * ...,key,val,...
    %            'DB' - A client of the LAST database with a query method:
    %                   the native client db.mex.ClickHouseClient (or
    %                   db.http.ClickHouseHttpClient). The Java client db.Db
    %                   is not accepted. If empty, then a native client is
    %                   opened with db.Db.connectLASTdb('Client','native'),
    %                   which takes the password of the entry 'last' in
    %                   ~/.astropack/Passwords.yml. Default is [].
    %            'BasePath' - Base paths of the LAST data, searched in order
    %                   for each visit folder (see pipeline.last.queryDB.table2path).
    %                   Default is pipeline.last.path.dataBasePaths.
    %            'Nworkers' - Maximum number of parallel workers of
    %                   forcedPhotFiles. Default is 0.
    % Output : - A structure with the fields:
    %            Table - A table with a line per measured image, sorted by jd:
    %                   image_id - id_coadd of last1.image_visit (string).
    %                   image_file - Image file name with its path.
    %                   jd - Middle of the observation.
    %                   exptime - Exposure time [s].
    %                   ra_deg, dec_deg - The requested position.
    %                   x, y - Position in the image [pix].
    %                   flux_psf, fluxerr_psf - PSF flux and its error [ADU].
    %                   sn - Signal to noise of the PSF flux.
    %                   chi2dof - chi^2 per degree of freedom of the PSF fit.
    %                   mag_psf, magerr_psf - PSF magnitude and its error
    %                          (NaN if the flux is not positive).
    %                   flux_cal, fluxerr_cal - PSF flux scaled to a zero
    %                          point of 25 (mag = 25-2.5*log10(flux_cal)).
    %                   flux_aper_1..4, back_annulus, std_annulus - Aperture
    %                          photometry [ADU] in radii of 3, 5, 6, 7 pix,
    %                          background annulus 10 to 12 pix. NaN if the
    %                          annulus is not in the image.
    %                   limmag - Limiting magnitude of the image.
    %                   zp - PT_ZP of the image.
    %                   flags - Mask bits around the position (uint32).
    %                   edge_dist - Distance from the nearest image edge [pix].
    %                   fwhm - FWHM of the image [arcsec].
    %                   airmass - Airmass.
    %                   fieldid, nodenumb, mountnum, camnum, cropid, pipever -
    %                          From last1.image_visit.
    %            Failed - A table of the images found but not measured:
    %                   image_id, image_file, message.
    %            ImagesFound - Number of images found.
    %            NotFound - The requested image IDs not found, or not
    %                   passing the quality limits (string array).
    %            Warnings - A cell array of warning texts.
    %            Files - The files written: the table and the summary.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: Req = struct('ra_deg',260.5709627, 'dec_deg',58.8638455, 'jd_start',2461167, 'jd_end',2461187, ...
    %                       'job_id','123e4567-e89b-12d3-a456-426614174000', 'output_dir','/tmp/od');
    %          R = pipeline.last.phot.forcedPhotOnDemand(Req);
    %          DB = db.mex.ClickHouseClient('10.150.28.18', 9000, 'last_user', Password);
    %          R = pipeline.last.phot.forcedPhotOnDemand(Req, 'DB',DB);
    %          T = R.Table;
    %          errorbar(T.jd, T.flux_cal, T.fluxerr_cal, '.')

    arguments
        Request struct
        Args.DB        = [];
        Args.BasePath  = pipeline.last.path.dataBasePaths();
        Args.Nworkers  = 0;
    end

    % the request, and the option fixed_pos of this function
    ErrId      = 'pipeline:last:phot:forcedPhotOnDemand:request';
    [Par, Opt] = pipeline.last.queryDB.readOnDemandRequest(Request, 'ExtraParams',"fixed_pos", 'ErrorId',ErrId);
    Par.FixedPos = true;
    if isfield(Opt, 'fixed_pos')
        if ~isscalar(Opt.fixed_pos) || ~(islogical(Opt.fixed_pos) || isnumeric(Opt.fixed_pos))
            error(ErrId, 'params.fixed_pos must be true or false');
        end
        Par.FixedPos = logical(Opt.fixed_pos);
    end

    % the database client: the native one, never the Java client db.Db
    Args.DB = pipeline.last.queryDB.onDemandDB(Args.DB);

    Select = ["filename", "id_coadd", "projname", "diryear", "dirmon", "dirday", "subdir", ...
              "fieldid", "nodenumb", "mountnum", "camnum", "cropid", "pipever", "midjd", "fwhm", "airmass", ...
              "ra1", "ra2", "ra3", "ra4", "dec1", "dec2", "dec3", "dec4"];
    % the images: by position and JD range, or the list of the request
    [Visits, Result.NotFound] = pipeline.last.queryDB.searchOnDemandImages(Par, Args.DB, 'SelectFields',Select);

    Result.ImagesFound = height(Visits);
    Result.Warnings    = {};
    if ~isempty(Result.NotFound)
        Result.Warnings{end+1} = sprintf('%d of the requested images not found or not passing the quality limits', ...
                                         numel(Result.NotFound));
    end
    if Result.ImagesFound==0
        Result.Table  = emptyTable();
        Result.Failed = table(strings(0,1), strings(0,1), strings(0,1), 'VariableNames',{'image_id','image_file','message'});
    else
        [~, Path] = pipeline.last.queryDB.table2path(Visits, 'BasePath',Args.BasePath);
        Files     = fullfile(Path, string(Visits.filename));
        ImageId   = string(Visits.id_coadd);

        Phot  = pipeline.last.phot.forcedPhotFiles(Files, Par.RA, Par.Dec, 'FixedPos',Par.FixedPos, ...
                       'Nworkers',Args.Nworkers, 'KeyZP',{'PT_ZP'});
        IsOk  = strcmp(Phot.Status, 'ok');

        Result.Failed = table(ImageId(~IsOk), Files(~IsOk), string(Phot.Status(~IsOk)), ...
                              'VariableNames',{'image_id','image_file','message'});
        Result.Table  = outputTable(Phot(IsOk,:), Visits(IsOk,:), ImageId(IsOk), Files(IsOk), Par);

        NoZP = sum(isnan(Result.Table.zp));
        if NoZP>0
            Result.Warnings{end+1} = sprintf('%d images without PT_ZP: no magnitudes and calibrated fluxes', NoZP);
        end
    end

    % the files of the job: the table, then the summary
    Result.Files      = pipeline.last.onDemand.writeTable(Result.Table, Par.OutputDir, Par.JobId, Par.OutputFormat);
    Result.Files(2,1) = pipeline.last.onDemand.writeSummary(summary(Result, Par), Par.OutputDir, Par.JobId);
end

%% Local functions

function S = summary(Result, Par)
    % The summary of the job, for <job_id>.json
    S.job_id              = Par.JobId;
    S.product             = "forced_photometry";
    S.status              = "ok";
    if height(Result.Table)==0
        S.status = "no_measurement";
    end
    S.ra_deg              = Par.RA;
    S.dec_deg             = Par.Dec;
    S.jd_range            = Par.RangeJD;
    S.image_ids_requested = numel(Par.ImageIds);
    S.fixed_pos           = Par.FixedPos;
    S.images_found        = Result.ImagesFound;
    S.images_measured     = height(Result.Table);
    S.images_failed       = table2struct(Result.Failed);
    S.image_ids_not_found = Result.NotFound;
    S.warnings            = Result.Warnings;
    S.table_file          = Result.Files(1);
    S.created_utc         = pipeline.last.onDemand.utcNow();
end

function T = outputTable(Phot, Visits, ImageId, Files, Par)
    % Output table of the measured images, sorted by jd

    N        = height(Phot);
    IsPos    = Phot.FLUX_PSF>0;
    Mag      = nan(N,1);
    MagErr   = nan(N,1);
    Mag(IsPos)    = Phot.ZP(IsPos) - 2.5.*log10(Phot.FLUX_PSF(IsPos));
    MagErr(IsPos) = 1.086.*Phot.FLUXERR_PSF(IsPos)./Phot.FLUX_PSF(IsPos);

    T = table(ImageId, Files, Phot.JD, Phot.EXPTIME, repmat(Par.RA,N,1), repmat(Par.Dec,N,1), ...
              Phot.X, Phot.Y, Phot.FLUX_PSF, Phot.FLUXERR_PSF, Phot.SN, Phot.PSF_CHI2DOF, Mag, MagErr, ...
              Phot.FLUX_CAL, Phot.FLUXERR_CAL, Phot.FLUX_APER_1, Phot.FLUX_APER_2, Phot.FLUX_APER_3, Phot.FLUX_APER_4, ...
              Phot.BACK_ANNULUS, Phot.STD_ANNULUS, Phot.LIMMAG, Phot.ZP, uint32(Phot.FLAGS), Phot.EdgeDist, ...
              double(Visits.fwhm), double(Visits.airmass), string(Visits.fieldid), double(Visits.nodenumb), ...
              double(Visits.mountnum), double(Visits.camnum), double(Visits.cropid), string(Visits.pipever), ...
              'VariableNames',columnNames());
    T = sortrows(T, 'jd');
end

function T = emptyTable()
    % Output table without lines

    Names = columnNames();
    Types = repmat({'double'}, 1, numel(Names));
    Types(ismember(Names, {'image_id','image_file','fieldid','pipever'})) = {'string'};
    Types(strcmp(Names, 'flags')) = {'uint32'};
    T = table('Size',[0 numel(Names)], 'VariableTypes',Types, 'VariableNames',Names);
end

function Names = columnNames()
    % Names of the columns of the output table

    Names = {'image_id', 'image_file', 'jd', 'exptime', 'ra_deg', 'dec_deg', ...
             'x', 'y', 'flux_psf', 'fluxerr_psf', 'sn', 'chi2dof', 'mag_psf', 'magerr_psf', ...
             'flux_cal', 'fluxerr_cal', 'flux_aper_1', 'flux_aper_2', 'flux_aper_3', 'flux_aper_4', ...
             'back_annulus', 'std_annulus', 'limmag', 'zp', 'flags', 'edge_dist', ...
             'fwhm', 'airmass', 'fieldid', 'nodenumb', 'mountnum', 'camnum', 'cropid', 'pipever'};
end
