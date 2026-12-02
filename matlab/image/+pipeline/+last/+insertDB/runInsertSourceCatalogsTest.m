function Result = runInsertSourceCatalogsTest(Args)
    % Run insertArchiveSourceCatalogs2DB on one sample visit from a development computer
    %     A DryRun by default: the tables are built, nothing is inserted or
    %     stamped. With 'DryRun',false the rows are inserted over HTTP (Route "db",
    %     not through the object matcher) into
    %     DbName.src_visit / src_proc; as the visits are not stamped by default,
    %     every such run inserts them again.
    % Input  : * ...,key,val,...
    %            'RootDir', 'ProcDirTemplate', 'Version', 'MaxVisits', 'DryRun',
    %            'DbHost', 'DbName', 'DbUser', 'RemoteUser', 'StampStatus',
    %            'TransferStamp', 'Spec' - as in insertArchiveSourceCatalogs2DB.
    %            'DbPort' - HTTP port. Default is 8123.
    %            'DbPass' - Password for a run with 'DryRun',false. If empty,
    %                   the environment variable CLICKHOUSE_PASSWORD.
    %            'Perf'   - Write the performance log. Default is true.
    % Output : - The Result structure of insertArchiveSourceCatalogs2DB.
    % Example: R = pipeline.last.insertDB.runInsertSourceCatalogsTest;
    %          R = pipeline.last.insertDB.runInsertSourceCatalogsTest('DryRun',false, 'DbName','my_test_db');

    arguments
        Args.RootDir           = '\\euclid\bigdata3\projects\last\data\LAST.01.01.01\2026\11\04';
        Args.ProcDirTemplate   = '/proc/154524v1*';
        Args.Version (1,1) double      = 1;
        Args.MaxVisits (1,1) double    = 1;
        Args.DryRun (1,1) logical      = true;
        Args.Spec              = [];
        Args.DbHost            = 'euclid';
        Args.DbPort (1,1) double       = 8123;
        Args.DbUser            = 'default';
        Args.DbName            = 'last_test';
        Args.DbPass            = '';
        Args.RemoteUser        = '';
        Args.StampStatus (1,1) logical = false;
        Args.TransferStamp     = "transfered";
        Args.Perf (1,1) logical        = true;
    end

    % host name for the banner of the performance log (not found by it on Windows)
    if ispc && isempty(getenv('INSERTDB_RUN_HOST'))
        setenv('INSERTDB_RUN_HOST', getenv('COMPUTERNAME'));
    end

    % log files only, nothing to the ClickHouse central log
    Logger = pipeline.last.insertDB.util.ingestLogger('ChLog', false);

    % the password is passed on directly, never written to a file
    if isempty(Args.DbPass)
        Args.DbPass = getenv('CLICKHOUSE_PASSWORD');
    end
    if ~Args.DryRun && isempty(Args.DbPass)
        error('runInsertSourceCatalogsTest:noPassword', ...
            'Give ''DbPass'' or set the environment variable CLICKHOUSE_PASSWORD');
    end

    Result = pipeline.last.insertDB.insertArchiveSourceCatalogs2DB(Args.RootDir, ...
        'ProcDirTemplate',Args.ProcDirTemplate, 'Version',Args.Version, 'MaxVisits',Args.MaxVisits, ...
        'DryRun',Args.DryRun, 'Spec',Args.Spec, 'Route',"db", 'DbConnector',"http", 'DbHost',Args.DbHost, ...
        'DbPort',Args.DbPort, 'DbUser',Args.DbUser, 'DbName',Args.DbName, 'DbPass',Args.DbPass, ...
        'RemoteUser',Args.RemoteUser, 'StampStatus',Args.StampStatus, ...
        'TransferStamp',Args.TransferStamp, 'Perf',Args.Perf, 'Logger',Logger);

    for Ir = 1:numel(Result)
        fprintf('  [%s] %s  Nvisit=%d Nproc=%d\n', Result(Ir).Status, Result(Ir).Dir, ...
            Result(Ir).Nvisit, Result(Ir).Nproc);
    end
end
