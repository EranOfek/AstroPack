%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : ultrasat.services.on_demand.forced_photometry.validateRequest
% Author      : Chen Tishler <chen@tishler.dev>
% Created     : 2026-11-19
% Modified    : 2026-12-22
% Description : Validate request.json of forced_photometry: one position and
%               a JD range (docs/FORCED_PHOTOMETRY.md).
%==========================================================================

function validateRequest(WorkReq)
    % validateRequest Raise OnDemand:Validation on a bad request.
    %
    % Input  : WorkReq - decoded request.json
    % Output : -
    % Example: ultrasat.services.on_demand.forced_photometry.validateRequest(Req)

    if ~isfield(WorkReq, 'action') || ~strcmp(WorkReq.action, 'forced_photometry')
        fail('action must be forced_photometry');
    end
    if ~isfield(WorkReq, 'request_id') || isempty(WorkReq.request_id)
        fail('missing request_id');
    end

    % Each numeric field is one finite number
    Names = {'ra_deg', 'dec_deg', 'jd_start', 'jd_end'};
    for K = 1:numel(Names)
        Name = Names{K};
        if ~isfield(WorkReq, Name) || ~isnumeric(WorkReq.(Name)) ...
                || ~isscalar(WorkReq.(Name)) || ~isfinite(WorkReq.(Name))
            fail(sprintf('%s must be a number', Name));
        end
    end

    % Physical ranges, and the limit on the length of a light curve
    if WorkReq.ra_deg < 0 || WorkReq.ra_deg > 360
        fail('ra_deg must be within 0..360');
    end
    if abs(WorkReq.dec_deg) > 90
        fail('dec_deg must be within -90..90');
    end
    if WorkReq.jd_end < WorkReq.jd_start
        fail('jd_end is before jd_start');
    end
    if WorkReq.jd_end - WorkReq.jd_start >= 500
        fail('JD range is limited to 500 days');
    end
end

% -------------------------------------------------------------------------

function fail(Message)
    % fail Raise the common validation error.
    error('OnDemand:Validation', 'forced_photometry: %s', Message);
end
