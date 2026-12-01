%% SYNCED from astro-clickhouse — edit SoT, then re-run sync
%==========================================================================
% Project     : AstroPack
% File        : db.object_matcher.debug.debugCreateClient_.m
% Author      : Chen Tishler
% Created     : 09/09/2026
% Description : Construct verbose ApiClient for debug scripts.
%==========================================================================

function client = debugCreateClient_(baseUrl, logFile, clientTimeout)
%DEBUGCREATECLIENT_  Build ApiClient with verbose logging enabled.
%
% Example:
%   client = db.object_matcher.debug.debugCreateClient_(baseUrl, logFile, 120.0);

    arguments
        baseUrl (1,:) char
        logFile (1,:) char
        clientTimeout (1,1) double
    end

    client = db.object_matcher.ApiClient(baseUrl, '', clientTimeout);
    client.Verbose = true;
    client.LogFile = logFile;
end
