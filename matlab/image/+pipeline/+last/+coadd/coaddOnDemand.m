function Result = coaddOnDemand(Request, Args)
    % Coadd of the LAST visit coadds around one sky position in a JD range, for an on-demand request
    %   The science part of an on-demand coadd: the visit coadds of
    %   last1.image_visit, taken in the JD range, that cover a square
    %   image around the position are resampled to a common grid
    %   (North up, 1.25 arcsec/pix, centered on the position), stitched
    %   when the image falls on several crops of a visit, and stacked, by
    %   pipeline.last.reference.buildRefImages (its ad hoc sky point mode).
    %   Before stacking, the visits are scaled by their PT_ZP to a common
    %   zero point of 25 (imProc.stack.getFluxMatch). The coadd is then
    %   calibrated from its own catalog (PT_ZP). A small image may have too
    %   few calibrators for that fit; then for 'wrobust', whose weighted
    %   mean keeps the scale of its inputs, the zero point 25 of the input
    %   scaling is used (the catalog magnitudes and LIMMAG are computed from
    %   it), and a warning is given. For 'rproper', whose scale depends on
    %   the number and noise of the inputs, the coadd then has no zero
    %   point and no magnitudes.
    %   The header is that of buildRefImages, with LEVEL = 'coadd' instead
    %   of 'ref', without the reference keywords ID_REF and REFGRID, and
    %   with ZPSOURCE: 'calib' (own calibration), 'input' (zero point of
    %   the input scaling) or 'none'.
    % Input  : - A request structure (e.g., the decoded request.json) with the fields:
    %            ra_deg, dec_deg - J2000.0 position [deg].
    %            jd_start, jd_end - Range of the mid-exposure JD of the
    %                   visits, inclusive.
    %            params - Optional structure of options (missing or empty
    %                   for the defaults). Other names are an error:
    %                   size_pix - Size of the square coadd [pix], an
    %                          integer from 64 to 1716. Default is 512.
    %                   stack_method - 'wrobust' | 'rproper'.
    %                          Default is 'wrobust'.
    %                   max_nepoch - Maximum number of visits to stack, the
    %                          sharpest first. Default is no limit.
    %                   max_fwhm - Maximum FWHM of a visit [arcsec]: the
    %                          median of its crops that cover the coadd.
    %                          Default is no limit.
    %                   min_limmag - Minimum limiting magnitude of a crop.
    %                          Default is no limit.
    %                   max_airmass - Maximum airmass of a crop.
    %                          Default is no limit.
    %            Other fields of the request (action, request_id, ...) are ignored.
    %          * ...,key,val,...
    %            'DB' - A client of the LAST database with a query method
    %                   (see pipeline.last.queryDB.onDemandDB): the native
    %                   client db.mex.ClickHouseClient; db.Db is not accepted.
    %                   If empty, then a native client is opened. Default is [].
    %            'BasePath' - Base paths of the LAST data, searched in order
    %                   for each input file. Default is pipeline.last.path.dataBasePaths.
    %            'OutputDir' - If not empty, then the Image, Mask, PSF and
    %                   Cat files of the coadd are written to this
    %                   directory, with LAST file names of level 'coadd'.
    %                   Default is [] (nothing is written).
    %            'FileTag' - The field part of the file names.
    %                   Default is "ondemand".
    %            'BuildFun' - The function that builds the coadd, called
    %                   with the arguments of buildRefImages (to be
    %                   replaced in unit tests only).
    %                   Default is @pipeline.last.reference.buildRefImages.
    % Output : - A structure with the fields:
    %            Coadd - An AstroImage of the coadd (Image, Mask, PSF,
    %                   Back, Var, catalog); empty if no visit covers the
    %                   whole coadd in the JD range.
    %            Nepoch - Number of stacked visits.
    %            ZPSource - "calib", "input" or "none" (see above).
    %            Warnings - A cell array of warning texts.
    %            Info - The Info output of buildRefImages (counters of the
    %                   visits found and rejected).
    %            Files - String array of the files written (empty if none).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: Req = struct('ra_deg',260.5709627, 'dec_deg',58.8638455, 'jd_start',2461167, 'jd_end',2461187);
    %          R = pipeline.last.coadd.coaddOnDemand(Req);
    %          R = pipeline.last.coadd.coaddOnDemand(Req, 'OutputDir','/tmp/od');
    %          Req.params = struct('size_pix',1024, 'max_fwhm',4);
    %          R = pipeline.last.coadd.coaddOnDemand(Req);

    arguments
        Request struct
        Args.DB        = [];
        Args.BasePath  = pipeline.last.path.dataBasePaths();
        Args.OutputDir = [];
        Args.FileTag   = "ondemand";
        Args.BuildFun  = @pipeline.last.reference.buildRefImages;
    end
    % the zero point to which imProc.stack.getFluxMatch scales the visits (its default ZP0)
    InputZP = 25;

    % the request and the options of this function
    ErrId      = 'pipeline:last:coadd:coaddOnDemand:request';
    [Par, Opt] = pipeline.last.queryDB.readOnDemandRequest(Request, ...
                     'ExtraParams',["size_pix","stack_method","max_nepoch"], 'ErrorId',ErrId);
    Par = readOptions(Par, Opt, ErrId);

    % the database client: the native one, never the Java client db.Db
    DB = pipeline.last.queryDB.onDemandDB(Args.DB);

    % the image search: the JD range and the per-crop limits; the FWHM limit is applied per visit
    IsFWHM  = strcmp(Par.Constraints(:,1), 'fwhm');
    MaxFWHM = Inf;
    if any(IsFWHM)
        MaxFWHM = Par.Constraints{IsFWHM,2}(2);
    end
    Filter = string(db.Db.genWhereClause([{'midjd', [Par.JDstart Par.JDend]}; Par.Constraints(~IsFWHM,:)], 'AddWhere',false));

    % build the coadd: at least one visit, no fallback to visits outside the limits, nothing written
    [Coadd, Info] = Args.BuildFun([], 'DB',DB, 'RA',Par.RA, 'Dec',Par.Dec, 'RefName',string(Args.FileTag), ...
                        'Naxis1',Par.Size, 'Naxis2',Par.Size, 'QueryFilter',Filter, ...
                        'MaxEpochFWHM',MaxFWHM, 'MaxNepoch',Par.MaxNepoch, 'MinEpoch',1, 'MinEpochAction','skip', ...
                        'StackMethod',Par.Method, 'BasePath',cellstr(Args.BasePath), ...
                        'Write2Disk',false, 'Write2DB',false, 'StopOnError',true, 'Verbose',0);

    Result.Coadd    = Coadd;
    Result.Info     = Info;
    Result.Warnings = {};
    Result.Files    = strings(0,1);
    % no visit covers the coadd
    if isempty(Coadd) || isempty(Coadd.Image)
        Result.Nepoch   = 0;
        Result.ZPSource = "none";
        Result.Warnings{end+1} = 'No visit in the JD range covers the whole coadd';
    else
        Result.Nepoch = Coadd.HeaderData.getVal('NEPOCH');

        % the zero point: own calibration, else that of the input scaling (wrobust only)
        if isfinite(double(Coadd.HeaderData.getVal('PT_ZP')))
            Result.ZPSource = "calib";
        elseif Par.Method=="wrobust"
            Result.ZPSource = "input";
            Coadd = setZeroPoint(Coadd, InputZP);
            Result.Warnings{end+1} = sprintf(['The calibration of the coadd failed (too few calibrators): ' ...
                                              'PT_ZP = %g from the scaling of the visits'], InputZP);
        else
            Result.ZPSource = "none";
            Coadd = setZeroPoint(Coadd, NaN);
            Result.Warnings{end+1} = 'The calibration of the coadd failed (too few calibrators): no zero point and no magnitudes';
        end

        % mark the product as a coadd, not a reference
        Coadd.HeaderData = deleteKey(Coadd.HeaderData, {'ID_REF','REFGRID'});
        Coadd.HeaderData = replaceVal(Coadd.HeaderData, {'LEVEL','ZPSOURCE'}, {'coadd', char(Result.ZPSource)});
        Result.Coadd     = Coadd;

        % write the files
        if ~isempty(Args.OutputDir)
            Result.Files = writeProducts(Coadd, Args.OutputDir, Args.FileTag);
        end
    end
end

%% Local functions

function Par = readOptions(Par, Opt, ErrId)
    % Size, stacking method and maximum number of visits of a request; an error for a bad value

    % size of the coadd [pix]
    Par.Size = 512;
    if isfield(Opt, 'size_pix')
        Val = Opt.size_pix;
        if ~isnumeric(Val) || ~isscalar(Val) || Val~=round(Val) || Val<64 || Val>1716
            error(ErrId, 'params.size_pix must be an integer from 64 to 1716');
        end
        Par.Size = double(Val);
    end

    % stacking method
    Par.Method = "wrobust";
    if isfield(Opt, 'stack_method')
        Val = Opt.stack_method;
        if ~(ischar(Val) || (isstring(Val) && isscalar(Val))) || ~ismember(string(Val), ["wrobust","rproper"])
            error(ErrId, 'params.stack_method must be ''wrobust'' or ''rproper''');
        end
        Par.Method = string(Val);
    end

    % maximum number of visits
    Par.MaxNepoch = Inf;
    if isfield(Opt, 'max_nepoch')
        Val = Opt.max_nepoch;
        if ~isnumeric(Val) || ~isscalar(Val) || Val~=round(Val) || Val<1
            error(ErrId, 'params.max_nepoch must be a positive integer');
        end
        Par.MaxNepoch = double(Val);
    end
end

function Coadd = setZeroPoint(Coadd, ZP)
    % Set PT_ZP, and compute the catalog magnitudes and LIMMAG from it (NaN for ZP = NaN)
    %   Each MAG_<x> column with a FLUX_<x> column gets ZP - 2.5*log10(FLUX_<x>),
    %   NaN for a flux that is not positive.

    Coadd.HeaderData = replaceVal(Coadd.HeaderData, 'PT_ZP', ZP);
    % catalog magnitudes from the fluxes
    Names = string(Coadd.CatData.ColNames);
    for Mag = Names(startsWith(Names, "MAG_"))
        Flux = "FLUX_" + extractAfter(Mag, "MAG_");
        if ismember(Flux, Names)
            F = Coadd.CatData.getCol(char(Flux));
            M = ZP - 2.5.*log10(F);
            M(~(F>0)) = NaN;
            Coadd.CatData.replaceCol(M, {char(Mag)});
        end
    end
    % limiting magnitude from the new magnitudes (NaN without a zero point)
    if isfinite(ZP)
        Coadd = imProc.calib.limmag(Coadd);
    else
        Coadd.HeaderData = replaceVal(Coadd.HeaderData, 'LIMMAG', NaN);
    end
end

function Files = writeProducts(Coadd, OutputDir, FileTag)
    % Write the Mask, PSF, Cat and Image files of the coadd; return their names

    % a LAST file name of level 'coadd', with the time of the mean JD of the visits
    AF = AstroFileName;
    AF.ProjName = "LAST.01.00.00";
    AF.FieldID  = string(FileTag);
    AF.JD       = Coadd.HeaderData.getVal('MIDJD');
    AF.julday2time;
    AF.Counter  = 0;
    AF.CCDID    = 1;
    AF.CropID   = 0;
    AF.Level    = "coadd";

    % the Image last, so that FILENAME in the header in memory is that of the Image
    imProc.io.saveProductImage(Coadd, AF, 'Path',OutputDir, 'OutProduct',["Mask","PSF","Cat","Image"], ...
                               'WriteHeader',[false, true, true, true], 'AddSubDir',false, ...
                               'OverWrite',true, 'SanifyPath',true);
    % the names of the files written
    Files = strings(0,1);
    for Product = ["Image","Mask","PSF","Cat"]
        AF.Product = Product;
        Files(end+1,1) = string(fullfile(OutputDir, AF.genFile())); %#ok<AGROW>
    end
end
