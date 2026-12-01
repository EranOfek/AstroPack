%% SYNCED from astro-clickhouse — edit SoT, then re-run sync
%==========================================================================
% Project     : AstroPack
% File        : db.object_matcher.debug.debugResolveBaseUrl_.m
% Author      : Chen Tishler
% Created     : 09/09/2026
% Description : Resolve OM_BASE_URL for debug walkthrough scripts.
%==========================================================================

function baseUrl = debugResolveBaseUrl_(logFile, warnIfDefault)
%DEBUGRESOLVEBASEURL_  Read OM_BASE_URL (or US_BASE_URL) or localhost default.
%
% Example:
%   baseUrl = db.object_matcher.debug.debugResolveBaseUrl_(logFile, true);

    arguments
        logFile (1,:) char = ''
        warnIfDefault (1,1) logical = false
    end

    C = db.object_matcher.debug.debugConstants_();
    baseUrl = getenv('OM_BASE_URL');
    if isempty(baseUrl)
        baseUrl = getenv('US_BASE_URL');
    end
    if isempty(baseUrl)
        baseUrl = C.DefaultBaseUrl;
        if warnIfDefault
            db.object_matcher.debug.debug_log('warn', sprintf('OM_BASE_URL not set — using %s', baseUrl), logFile);
        end
    end
end
