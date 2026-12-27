function DB = onDemandDB(DB)
    % The LAST database client of an on-demand calculation: the native client, never the Java client db.Db
    %   Used by the on-demand science functions (e.g.,
    %   pipeline.last.phot.forcedPhotOnDemand, pipeline.last.coadd.coaddOnDemand).
    % Input  : - A client with a query method (db.mex.ClickHouseClient,
    %            db.http.ClickHouseHttpClient, or any object or structure
    %            with a query function), or empty. A db.Db object is an error.
    % Output : - The client. If the input is empty, a native client
    %            opened with db.Db.connectLASTdb('Client','native'), which
    %            takes the password of the entry 'last' in
    %            ~/.astropack/Passwords.yml.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: DB = pipeline.last.queryDB.onDemandDB([]);

    arguments
        DB = [];
    end

    % the Java client is not used
    if isa(DB, 'db.Db')
        error('pipeline:last:queryDB:onDemandDB:java', ...
              'The Java client db.Db is not used: give a db.mex.ClickHouseClient, or [] to open one');
    end
    % open the native client
    if isempty(DB)
        DB = db.Db.connectLASTdb('Client','native');
    end
end
