%% SYNCED from astro-clickhouse — edit SoT, then re-run sync
%==========================================================================
% Project     : AstroPack
% File        : db.object_matcher.debug.debug_api_client.m
% Author      : Chen Tishler
% Created     : 17/08/2026
% Updated     : 09/09/2026
% Description : HTTP client debug — health + small insert + waitJob or offline queue.
%==========================================================================

function debug_api_client(varargin)
%DEBUG_API_CLIENT  Console walkthrough for db.object_matcher.ApiClient.
%
%   Flow: config → health (best-effort) → insert → waitJob OR offline queue.
%   When the API is down, health warns but insert still runs and queues to outbox.
%
%   db.object_matcher.debug.debug_api_client()
%   db.object_matcher.debug.debug_api_client('RequireHealth', true)  % strict / CI
%
%   Env: US_BASE_URL, US_API_KEY, ASTROPACK_DATA_PATH (optional).

    db.object_matcher.debug.ensurePath_();

    p = inputParser;
    addParameter(p, 'RequireHealth', false, @islogical);
    parse(p, varargin{:});
    requireHealth = p.Results.RequireHealth;

    C = db.object_matcher.debug.debugConstants_();
    logFile = db.object_matcher.debug.debugSetupLog_('matlab_smoke');

    db.object_matcher.debug.debug_log('section', 'ApiClient debug (MATLAB)', logFile);

    baseUrl = db.object_matcher.debug.debugResolveBaseUrl_(logFile, true);
    db.object_matcher.debug.debug_log('info', sprintf('US_BASE_URL=%s', baseUrl), logFile);
    db.object_matcher.debug.debug_log('info', sprintf('ASTROPACK_DATA_PATH=%s', tools.os.getAstroPackDataPath()), logFile);
    db.object_matcher.debug.debug_log('info', sprintf('log_file=%s', logFile), logFile);

    client = db.object_matcher.debug.debugCreateClient_(baseUrl, logFile, C.SmokeClientTimeout);
    health = db.object_matcher.debug.debugCheckHealth_(client, baseUrl, requireHealth, logFile, 'smoke');
    if health.abort
        return;
    end

    db.object_matcher.debug.debug_log('section', 'Outbox (before insert)', logFile);
    db.object_matcher.debug.debugOutboxStatus_(logFile);

    db.object_matcher.debug.debug_log('section', 'Build sources table', logFile);
    tbl = buildSmokeTable_();
    db.object_matcher.debug.debug_log('ok', sprintf('%d rows, %d columns', height(tbl), width(tbl)), logFile);

    db.object_matcher.debug.debug_log('section', 'Insert sources', logFile);
    requestId = sprintf('debug-matlab-smoke-%s', datestr(now, 'yyyymmddTHHMMSS'));
    outcome = 'FAILED';
    try
        resp = client.insertSources(tbl, 'RequestId', requestId);
        [outcome, ~] = db.object_matcher.debug.debugHandleInsertResponse_(client, resp, requestId, logFile, ...
            'Mode', 'smoke', 'DoWait', true, ...
            'WaitTimeout', C.SmokeWaitTimeout, 'PollInterval', C.PollInterval, ...
            'ApiReachable', health.reachable);
    catch ME
        db.object_matcher.debug.debug_log('err', sprintf('insertSources failed: %s', ME.message), logFile);
        outcome = 'FAILED';
    end

    db.object_matcher.debug.debug_log('section', 'Summary', logFile);
    if health.reachable
        db.object_matcher.debug.debug_log('info', sprintf('API was reachable at start: yes  outcome: %s', outcome), logFile);
    else
        db.object_matcher.debug.debug_log('info', sprintf('API was reachable at start: no   outcome: %s', outcome), logFile);
    end
end


function tbl = buildSmokeTable_()
%BUILDSMOKETABLE_  Minimal 3-row table for smoke insert.

    n = 3;
    ra = [100.0; 100.1; 100.2];
    dec = [30.0; 30.1; 30.2];
    magnitude = single([15.0; 15.5; 16.0]);
    flux = single([100; 110; 120]);
    flags = uint32([0; 0; 0]);
    timestamp = int64(repmat(1700000000, n, 1));
    tbl = table(ra, dec, magnitude, flux, flags, timestamp);
end
