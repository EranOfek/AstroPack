function ingestPerf(Logger, Op, Seconds, CorrId, Attrs)
    % Send one performance measurement of an ingestion function to the ClickHouse central log
    %     The row goes to the ChLogger of an ingestion logger
    %     (pipeline.last.insertDB.util.ingestLogger) with perf_op = Op and
    %     perf_us = Seconds, so chlog.logs and chlog.perf_1m can be queried by
    %     stage. Nothing is written to the log file or the screen. Does nothing
    %     if the logger has no ClickHouse log; a failure never stops the run.
    % Input  : - A MsgLogger object. If empty, do nothing.
    %          - Name of the measured stage (perf_op).
    %          - Its duration [s].
    %          - Correlation id, e.g. the visit folder. Default is ''.
    %          - Struct of further values (attrs column). Default is [].
    % Output : null
    % Author : A.M. Krassilchtchikov (2026 Dec)
    % Example: pipeline.last.insertDB.util.ingestPerf(L, 'insertSourceCatalogs.readProc', 3.2, DataDir, struct('rows',1000))

    if nargin < 5
        Attrs = [];
    end
    if nargin < 4
        CorrId = '';
    end
    if isempty(Logger) || ~Logger.Enabled || isempty(Logger.ChLog)
        return
    end
    try
        Logger.ChLog.log('INF', sprintf('%s %.3f s', Op, Seconds), 'PerfOp', char(Op), ...
            'PerfUs', round(Seconds .* 1e6), 'CorrId', char(CorrId), 'Logger', 'insertDB.perf', 'Attrs', Attrs);
    catch ME
        warning('ingestPerf:chlog', 'Performance row not logged: %s', ME.message);
    end
end
