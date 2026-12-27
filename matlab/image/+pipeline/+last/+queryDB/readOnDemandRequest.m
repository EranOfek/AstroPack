function [Par, Opt] = readOnDemandRequest(Request, Args)
    % Read and check an on-demand request: position, JD range, image quality limits and other options
    %   The request format of the on-demand service
    %   (ultrasat.services.on_demand), shared by the on-demand science
    %   functions (e.g., pipeline.last.phot.forcedPhotOnDemand,
    %   pipeline.last.coadd.coaddOnDemand). A bad request is an error.
    % Input  : - A request structure (e.g., the decoded request.json) with the fields:
    %            ra_deg, dec_deg - J2000.0 position [deg].
    %            jd_start, jd_end - Range of the mid-exposure JD of the
    %                   images, inclusive.
    %            params - Optional structure of options (missing or empty
    %                   for the defaults). Names not listed below or in
    %                   'ExtraParams' are an error. The image quality limits:
    %                   max_fwhm - Maximum FWHM of the image [arcsec].
    %                   min_limmag - Minimum limiting magnitude of the image.
    %                   max_airmass - Maximum airmass.
    %            Other fields of the request (action, request_id, ...) are ignored.
    %          * ...,key,val,...
    %            'ExtraParams' - Names of the other params allowed by the
    %                   caller. They are returned in the second output
    %                   without a check. Default is strings(1,0).
    %            'ErrorId' - Error identifier of a bad request.
    %                   Default is 'pipeline:last:queryDB:readOnDemandRequest:request'.
    % Output : - A structure with the fields:
    %            RA, Dec - The position [deg].
    %            JDstart, JDend - The JD range.
    %            Constraints - Two-column cell array of the quality limits
    %                   as constraints of the image search (see
    %                   db.Db.genWhereClause): {'fwhm',[0 Max]},
    %                   {'limmag',[Min 99]}, {'airmass',[0 Max]}; only
    %                   those given.
    %          - A structure of the 'ExtraParams' given in the request.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: Req = struct('ra_deg',260.57, 'dec_deg',58.86, 'jd_start',2461167, 'jd_end',2461187, 'params',struct('max_fwhm',4));
    %          [Par, Opt] = pipeline.last.queryDB.readOnDemandRequest(Req, 'ExtraParams',"fixed_pos");

    arguments
        Request struct
        Args.ExtraParams string = strings(1,0);
        Args.ErrorId            = 'pipeline:last:queryDB:readOnDemandRequest:request';
    end
    ErrId = Args.ErrorId;

    % position and JD range: finite numbers
    Names = {'ra_deg', 'dec_deg', 'jd_start', 'jd_end'};
    for I=1:1:numel(Names)
        if ~isfield(Request, Names{I}) || ~isnumeric(Request.(Names{I})) || ~isscalar(Request.(Names{I})) || ~isfinite(Request.(Names{I}))
            error(ErrId, '%s must be a number', Names{I});
        end
    end
    Par.RA      = double(Request.ra_deg);
    Par.Dec     = double(Request.dec_deg);
    Par.JDstart = double(Request.jd_start);
    Par.JDend   = double(Request.jd_end);
    % ranges of the position and order of the JD range
    if Par.RA<0 || Par.RA>360 || abs(Par.Dec)>90
        error(ErrId, 'Position out of range: ra_deg %g, dec_deg %g', Par.RA, Par.Dec);
    end
    if Par.JDend<Par.JDstart
        error(ErrId, 'jd_end is before jd_start');
    end

    % params: a structure with known names only
    Params = struct();
    if isfield(Request, 'params') && ~isempty(Request.params)
        if ~isstruct(Request.params) || ~isscalar(Request.params)
            error(ErrId, 'params must be a structure');
        end
        Params = Request.params;
    end
    Limits  = {'max_fwhm', 'fwhm', 'max'; 'min_limmag', 'limmag', 'min'; 'max_airmass', 'airmass', 'max'};
    Unknown = setdiff(fieldnames(Params), [Limits(:,1); cellstr(Args.ExtraParams(:))]);
    if ~isempty(Unknown)
        error(ErrId, 'Unknown params: %s', strjoin(Unknown, ', '));
    end

    % quality limits, as constraints of the image search
    Par.Constraints = cell(0,2);
    for I=1:1:size(Limits,1)
        if isfield(Params, Limits{I,1})
            Val = Params.(Limits{I,1});
            if ~isnumeric(Val) || ~isscalar(Val) || ~isfinite(Val)
                error(ErrId, 'params.%s must be a number', Limits{I,1});
            end
            if strcmp(Limits{I,3}, 'max')
                Par.Constraints(end+1,:) = {Limits{I,2}, [0 double(Val)]};
            else
                Par.Constraints(end+1,:) = {Limits{I,2}, [double(Val) 99]};
            end
        end
    end

    % the caller's own params, unchecked
    Opt = struct();
    for Name = intersect(string(fieldnames(Params)).', Args.ExtraParams)
        Opt.(Name) = Params.(Name);
    end
end
