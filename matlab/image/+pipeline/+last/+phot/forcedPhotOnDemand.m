function Result = forcedPhotOnDemand(Request, Args)
    % Forced photometry at one sky position in the LAST coadd images of a JD range, for an on-demand request
    %   The science part of the on-demand forced photometry service
    %   (ultrasat.services.on_demand.forced_photometry): finds the coadd
    %   images that cover the position in last1.image_visit, measures them
    %   with pipeline.last.phot.forcedPhotFiles (image cutouts), and returns
    %   a line per image. It writes no files and nothing to the database.
    %   The magnitudes use PT_ZP only: an image without PT_ZP gets NaN
    %   magnitudes and calibrated fluxes, so that a light curve does not mix
    %   two calibrations.
    % Input  : - A request structure (e.g., the decoded request.json) with the fields:
    %            ra_deg, dec_deg - J2000.0 position [deg].
    %            jd_start, jd_end - Range of the mid-exposure JD of the
    %                   images, inclusive.
    %            params - Optional structure of options (missing or empty
    %                   for the defaults). Other fields are an error:
    %                   fixed_pos - If true, then the PSF is fitted exactly at
    %                          the position. Default is true.
    %                   max_fwhm - Maximum FWHM of the image [arcsec].
    %                          Default is no limit.
    %                   min_limmag - Minimum limiting magnitude of the image.
    %                          Default is no limit.
    %                   max_airmass - Maximum airmass. Default is no limit.
    %            Other fields of the request (action, request_id, ...) are ignored.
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
    %                   Default is ["/bigdata3/projects/last/data",
    %                   "/bigdata2/projects/last/data", "/bigdata/projects/last/data",
    %                   "/mnt/euclid/last/data", "/euclid/last/data"]
    %                   (euclid's /bigdata is mounted on /mnt/euclid on
    %                   archimedes and on /euclid on other computers).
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
    %            Warnings - A cell array of warning texts.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: Req = struct('ra_deg',260.5709627, 'dec_deg',58.8638455, 'jd_start',2461167, 'jd_end',2461187);
    %          R = pipeline.last.phot.forcedPhotOnDemand(Req);
    %          DB = db.mex.ClickHouseClient('10.150.28.18', 9000, 'last_user', Password);
    %          R = pipeline.last.phot.forcedPhotOnDemand(Req, 'DB',DB);
    %          T = R.Table;
    %          errorbar(T.jd, T.flux_cal, T.fluxerr_cal, '.')

    arguments
        Request struct
        Args.DB        = [];
        Args.BasePath  = ["/bigdata3/projects/last/data", "/bigdata2/projects/last/data", "/bigdata/projects/last/data", ...
                          "/mnt/euclid/last/data", "/euclid/last/data"];
        Args.Nworkers  = 0;
    end

    Par = readRequest(Request);

    % the database client: the native one, never the Java client db.Db
    if isa(Args.DB, 'db.Db')
        error('pipeline:last:phot:forcedPhotOnDemand:DB', ...
              'The Java client db.Db is not used: give a db.mex.ClickHouseClient, or [] to open one');
    end
    if isempty(Args.DB)
        Args.DB = db.Db.connectLASTdb('Client','native');
    end

    Select = ["filename", "id_coadd", "projname", "diryear", "dirmon", "dirday", "subdir", ...
              "fieldid", "nodenumb", "mountnum", "camnum", "cropid", "pipever", "midjd", "fwhm", "airmass", ...
              "ra1", "ra2", "ra3", "ra4", "dec1", "dec2", "dec3", "dec4"];
    Visits = pipeline.last.queryDB.searchVisitsByCoo(Par.RA, Par.Dec, 'TableName',"last1.image_visit", ...
                       'QueryMethod','radec', 'SelectFields',Select, 'Constraints',Par.Constraints, ...
                       'RangeJD',[Par.JDstart Par.JDend], 'DB',Args.DB);
    Visits = Visits{1};

    Result.ImagesFound = height(Visits);
    Result.Warnings    = {};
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
end

function Par = readRequest(Request)
    % Position, JD range and options of a request; an error for a bad request

    Names = {'ra_deg', 'dec_deg', 'jd_start', 'jd_end'};
    for I=1:1:numel(Names)
        if ~isfield(Request, Names{I}) || ~isnumeric(Request.(Names{I})) || ~isscalar(Request.(Names{I})) || ~isfinite(Request.(Names{I}))
            error('pipeline:last:phot:forcedPhotOnDemand:request', '%s must be a number', Names{I});
        end
    end
    Par.RA      = double(Request.ra_deg);
    Par.Dec     = double(Request.dec_deg);
    Par.JDstart = double(Request.jd_start);
    Par.JDend   = double(Request.jd_end);
    if Par.RA<0 || Par.RA>360 || abs(Par.Dec)>90
        error('pipeline:last:phot:forcedPhotOnDemand:request', 'Position out of range: ra_deg %g, dec_deg %g', Par.RA, Par.Dec);
    end
    if Par.JDend<Par.JDstart
        error('pipeline:last:phot:forcedPhotOnDemand:request', 'jd_end is before jd_start');
    end

    Opt = struct();
    if isfield(Request, 'params') && ~isempty(Request.params)
        if ~isstruct(Request.params) || ~isscalar(Request.params)
            error('pipeline:last:phot:forcedPhotOnDemand:request', 'params must be a structure');
        end
        Opt = Request.params;
    end
    Known   = {'fixed_pos', 'max_fwhm', 'min_limmag', 'max_airmass'};
    Unknown = setdiff(fieldnames(Opt), Known);
    if ~isempty(Unknown)
        error('pipeline:last:phot:forcedPhotOnDemand:request', 'Unknown params: %s', strjoin(Unknown, ', '));
    end

    Par.FixedPos = true;
    if isfield(Opt, 'fixed_pos')
        if ~isscalar(Opt.fixed_pos) || ~(islogical(Opt.fixed_pos) || isnumeric(Opt.fixed_pos))
            error('pipeline:last:phot:forcedPhotOnDemand:request', 'params.fixed_pos must be true or false');
        end
        Par.FixedPos = logical(Opt.fixed_pos);
    end

    % quality limits, as constraints of the image search
    Limits = {'max_fwhm', 'fwhm', 'max'; 'min_limmag', 'limmag', 'min'; 'max_airmass', 'airmass', 'max'};
    Par.Constraints = cell(0,2);
    for I=1:1:size(Limits,1)
        if isfield(Opt, Limits{I,1})
            Val = Opt.(Limits{I,1});
            if ~isnumeric(Val) || ~isscalar(Val) || ~isfinite(Val)
                error('pipeline:last:phot:forcedPhotOnDemand:request', 'params.%s must be a number', Limits{I,1});
            end
            if strcmp(Limits{I,3}, 'max')
                Par.Constraints(end+1,:) = {Limits{I,2}, [0 double(Val)]};
            else
                Par.Constraints(end+1,:) = {Limits{I,2}, [double(Val) 99]};
            end
        end
    end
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
