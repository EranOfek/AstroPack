function [Par, Opt] = readOnDemandRequest(Request, Args)
    % Read and check an on-demand request: position, images, quality limits, job and output
    %   The request format of the on-demand service
    %   (ultrasat.services.on_demand), shared by the on-demand science
    %   functions (e.g., pipeline.last.phot.forcedPhotOnDemand,
    %   pipeline.last.coadd.coaddOnDemand). A bad request is an error.
    % Input  : - A request structure (e.g., the decoded request.json) with the fields:
    %            ra_deg, dec_deg - J2000.0 position [deg].
    %            jd_start, jd_end - Optional range of the mid-exposure JD
    %                   of the images, inclusive. Both or none.
    %            image_ids - Optional list of images: their id_coadd in
    %                   last1.image_visit, as text (a JSON number can not
    %                   hold all the digits of a UInt64); a number is
    %                   accepted below 2^53. Not with jd_start/jd_end.
    %                   Without both, all the images are searched.
    %            job_id - The job name, a UUID (e.g.,
    %                   '123e4567-e89b-12d3-a456-426614174000'); the
    %                   output files are named by it.
    %            output_dir - The directory of the output files.
    %            params - Optional structure of options (missing or empty
    %                   for the defaults). Names not listed below or in
    %                   'ExtraParams' are an error:
    %                   max_fwhm - Maximum FWHM of the image [arcsec].
    %                   min_limmag - Minimum limiting magnitude of the image.
    %                   max_airmass - Maximum airmass.
    %                   output_format - Format of the output table:
    %                          'parquet' (default) | 'csv'.
    %            Other fields of the request (action, ...) are ignored.
    %          * ...,key,val,...
    %            'ExtraParams' - Names of the other params allowed by the
    %                   caller. They are returned in the second output
    %                   without a check. Default is strings(1,0).
    %            'ErrorId' - Error identifier of a bad request.
    %                   Default is 'pipeline:last:queryDB:readOnDemandRequest:request'.
    % Output : - A structure with the fields:
    %            RA, Dec - The position [deg].
    %            RangeJD - [jd_start jd_end], or [] if not given.
    %            ImageIds - Column string array of the image IDs (empty
    %                   if not given).
    %            Constraints - Two-column cell array of the quality limits
    %                   as constraints of the image search (see
    %                   db.Db.genWhereClause): {'fwhm',[0 Max]},
    %                   {'limmag',[Min 99]}, {'airmass',[0 Max]}; only
    %                   those given.
    %            JobId - The job name (string).
    %            OutputDir - The output directory (string).
    %            OutputFormat - "parquet" | "csv".
    %          - A structure of the 'ExtraParams' given in the request.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: Req = struct('ra_deg',260.57, 'dec_deg',58.86, 'jd_start',2461167, 'jd_end',2461187, ...
    %                       'job_id','123e4567-e89b-12d3-a456-426614174000', 'output_dir','/tmp/od', ...
    %                       'params',struct('max_fwhm',4));
    %          [Par, Opt] = pipeline.last.queryDB.readOnDemandRequest(Req, 'ExtraParams',"fixed_pos");

    arguments
        Request struct
        Args.ExtraParams string = strings(1,0);
        Args.ErrorId            = 'pipeline:last:queryDB:readOnDemandRequest:request';
    end
    ErrId = Args.ErrorId;

    % position: finite numbers in range
    Par.RA  = readNumber(Request, 'ra_deg', ErrId);
    Par.Dec = readNumber(Request, 'dec_deg', ErrId);
    if Par.RA<0 || Par.RA>360 || abs(Par.Dec)>90
        error(ErrId, 'Position out of range: ra_deg %g, dec_deg %g', Par.RA, Par.Dec);
    end

    % JD range: both ends or none, in order
    HasJD = [isfield(Request, 'jd_start'), isfield(Request, 'jd_end')];
    if xor(HasJD(1), HasJD(2))
        error(ErrId, 'jd_start and jd_end must be given together');
    end
    Par.RangeJD = [];
    if all(HasJD)
        Par.RangeJD = [readNumber(Request, 'jd_start', ErrId), readNumber(Request, 'jd_end', ErrId)];
        if Par.RangeJD(2)<Par.RangeJD(1)
            error(ErrId, 'jd_end is before jd_start');
        end
    end

    % image IDs: decimal integers, not with a JD range
    Par.ImageIds = strings(0,1);
    if isfield(Request, 'image_ids') && ~isempty(Request.image_ids)
        if all(HasJD)
            error(ErrId, 'Give either jd_start/jd_end or image_ids, not both');
        end
        Par.ImageIds = readImageIds(Request.image_ids, ErrId);
    end

    % job name (a UUID) and output directory
    Par.JobId = readText(Request, 'job_id', ErrId);
    if isempty(regexp(Par.JobId, '^[0-9a-fA-F]{8}(-[0-9a-fA-F]{4}){3}-[0-9a-fA-F]{12}$', 'once'))
        error(ErrId, 'job_id must be a UUID, e.g. 123e4567-e89b-12d3-a456-426614174000');
    end
    Par.OutputDir = readText(Request, 'output_dir', ErrId);

    % params: a structure with known names only
    Params = struct();
    if isfield(Request, 'params') && ~isempty(Request.params)
        if ~isstruct(Request.params) || ~isscalar(Request.params)
            error(ErrId, 'params must be a structure');
        end
        Params = Request.params;
    end
    Limits  = {'max_fwhm', 'fwhm', 'max'; 'min_limmag', 'limmag', 'min'; 'max_airmass', 'airmass', 'max'};
    Unknown = setdiff(fieldnames(Params), [Limits(:,1); {'output_format'}; cellstr(Args.ExtraParams(:))]);
    if ~isempty(Unknown)
        error(ErrId, 'Unknown params: %s', strjoin(Unknown, ', '));
    end

    % quality limits, as constraints of the image search
    Par.Constraints = cell(0,2);
    for I=1:1:size(Limits,1)
        if isfield(Params, Limits{I,1})
            Val = readNumber(Params, Limits{I,1}, ErrId);
            if strcmp(Limits{I,3}, 'max')
                Par.Constraints(end+1,:) = {Limits{I,2}, [0 Val]};
            else
                Par.Constraints(end+1,:) = {Limits{I,2}, [Val 99]};
            end
        end
    end

    % format of the output table
    Par.OutputFormat = "parquet";
    if isfield(Params, 'output_format')
        Par.OutputFormat = lower(readText(Params, 'output_format', ErrId));
        if ~ismember(Par.OutputFormat, ["parquet","csv"])
            error(ErrId, 'params.output_format must be ''parquet'' or ''csv''');
        end
    end

    % the caller's own params, unchecked
    Opt = struct();
    for Name = intersect(string(fieldnames(Params)).', Args.ExtraParams)
        Opt.(Name) = Params.(Name);
    end
end

%% Local functions

function Val = readNumber(S, Name, ErrId)
    % A finite numeric scalar field of a structure, as double; an error otherwise
    if ~isfield(S, Name) || ~isnumeric(S.(Name)) || ~isscalar(S.(Name)) || ~isfinite(S.(Name))
        error(ErrId, '%s must be a number', Name);
    end
    Val = double(S.(Name));
end

function Val = readText(S, Name, ErrId)
    % A non-empty text field of a structure, as a string scalar; an error otherwise
    if ~isfield(S, Name) || ~(ischar(S.(Name)) || (isstring(S.(Name)) && isscalar(S.(Name)))) || strlength(string(S.(Name)))==0
        error(ErrId, '%s must be a text', Name);
    end
    Val = string(S.(Name));
end

function Ids = readImageIds(Val, ErrId)
    % Image IDs as a column string array of decimal digits; an error otherwise

    if iscellstr(Val) || isstring(Val) || ischar(Val)
        % text: the exact digits
        Ids = strtrim(string(Val(:)));
        if ischar(Val)
            Ids = strtrim(string(Val));
        end
    elseif isnumeric(Val) && all(Val(:)==round(Val(:)) & Val(:)>=0 & Val(:)<flintmax)
        % numbers below 2^53 are exact
        Ids = compose("%d", Val(:));
    else
        error(ErrId, 'image_ids must be a list of texts of decimal digits');
    end
    if any(cellfun(@isempty, regexp(cellstr(Ids), '^\d{1,20}$', 'once')))
        error(ErrId, 'image_ids must be a list of texts of decimal digits');
    end
    Ids = unique(Ids, 'stable');
end
