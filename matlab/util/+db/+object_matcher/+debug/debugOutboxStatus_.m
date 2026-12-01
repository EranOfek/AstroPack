%% SYNCED from astro-clickhouse — edit SoT, then re-run sync
%==========================================================================
% Project     : AstroPack
% File        : db.object_matcher.debug.debugOutboxStatus_.m
% Author      : Chen Tishler
% Created     : 07/09/2026
% Updated     : 09/09/2026
% Description : Log offline outbox pending/failed folder summary for debug scripts.
%==========================================================================

function summary = debugOutboxStatus_(logFile)
%DEBUGOUTBOXSTATUS_  Print and return outbox pending/failed counts and paths.
%
% Example:
%   s = db.object_matcher.debug.debugOutboxStatus_(logFile);

    arguments
        logFile (1,:) char = ''
    end

    C = db.object_matcher.debug.debugConstants_();
    dataRoot = tools.os.getAstroPackDataPath();
    summary = struct();
    summary.pendingRoot = fullfile(dataRoot, 'sources', 'outbox', 'pending');
    summary.failedRoot = fullfile(dataRoot, 'sources', 'outbox', 'failed');
    summary.pendingCount = 0;
    summary.failedCount = 0;
    summary.pendingNames = {};
    summary.failedNames = {};

    if isfolder(summary.pendingRoot)
        entries = dir(summary.pendingRoot);
        names = {entries([entries.isdir] & ~ismember({entries.name}, {'.', '..'})).name};
        summary.pendingNames = sort(names);
        summary.pendingCount = numel(summary.pendingNames);
    end

    if isfolder(summary.failedRoot)
        entries = dir(summary.failedRoot);
        names = {entries([entries.isdir] & ~ismember({entries.name}, {'.', '..'})).name};
        summary.failedNames = sort(names);
        summary.failedCount = numel(summary.failedNames);
    end

    db.object_matcher.debug.debug_log('info', sprintf('outbox pending: %s', summary.pendingRoot), logFile);
    db.object_matcher.debug.debug_log('info', sprintf('outbox failed:  %s', summary.failedRoot), logFile);
    db.object_matcher.debug.debug_log('info', sprintf('pending folders: %d  failed folders: %d', ...
        summary.pendingCount, summary.failedCount), logFile);

    maxShow = C.OutboxPreviewMax;
    if summary.pendingCount > 0
        showNames = summary.pendingNames(1:min(maxShow, summary.pendingCount));
        db.object_matcher.debug.debug_log('info', sprintf('pending (up to %d): %s', ...
            numel(showNames), strjoin(showNames, ', ')), logFile);
        if summary.pendingCount > maxShow
            db.object_matcher.debug.debug_log('info', sprintf('... and %d more pending folder(s)', ...
                summary.pendingCount - maxShow), logFile);
        end
    end
end
