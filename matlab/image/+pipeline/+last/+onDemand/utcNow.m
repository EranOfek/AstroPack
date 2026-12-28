function T = utcNow()
    % The current UTC time as an ISO 8601 text, for the summary of an on-demand job
    % Input  : null
    % Output : - A string, e.g. "2026-12-28T14:03:12Z".
    % Author : Dana Kovaleva (Dec 2026)
    % Example: T = pipeline.last.onDemand.utcNow()

    T = string(datetime('now', 'TimeZone','UTC', 'Format','yyyy-MM-dd''T''HH:mm:ss''Z'''));
end
