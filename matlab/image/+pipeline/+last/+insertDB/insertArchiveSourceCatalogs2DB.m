function [Result] = insertArchiveSourceCatalogs2DB(RootDir, Args)
    % Insert the source catalogues of archived LAST v1 visits into the src_visit / src_proc tables
    %     This is post-processing, not intended to be used in real time within the pipeline.
    %     Goes from visit to visit (proc/*v1 directories), reads the coadd and
    %     epoch catalogues, keeps and converts the columns selected in the
    %     table-design discussion #1411, adds the computed columns (id_coadd /
    %     id_proc, id_visit_src / id_proc_src, jd, bjd, baryvel,
    %     ingestion_time_jd, poisson_bias_mag), sends the rows to the object matcher
    %     (or inserts them, see 'Route') and writes a stamp
    %     line per table to the visit StampFile. The logic follows
    %     pipeline.last.insertDB.insertArchiveImageHeaders2DB.
    %     Stages: (1) load the column specifications, the ephemeris and, unless
    %     DryRun, set up the matcher client (or connect to the DB) and check the
    %     table columns; (2) find the visit dirs; (3) per visit: gate on .status
    %     and the stamps, read, convert, add bjd/baryvel, send, stamp; (4) log
    %     the totals.
    %     A visit without coadd catalogues is skipped for the source tables and not
    %     stamped for them: its epochs have no photometric calibration and no coadd
    %     sources to be matched to. It is counted in the totals, and taken when it has
    %     coadds (after a reprocessing).
    %     With 'ImageProcTable' the corrected epoch image headers of every visit, also of
    %     a visit without coadds, are inserted into that table of DbName (a table with the
    %     columns of image_proc), with the same rows as insertArchiveImageHeaders2DB
    %     builds (util.imageProcRows), directly into ClickHouse, not through the matcher.
    %     An error while reading a visit skips that visit; a DB or stamp error
    %     stops the run.
    %     - src_visit: the coadd catalogues (*coadd_Cat_1.fits), header from HDU 3
    %     - src_proc : the epoch catalogues, from the visit's *proc_Cat_1.mat and
    %                  *proc_Head_1.mat if there are such (issue #1417), else from
    %                  the *proc_Cat_1.fits files (header from HDU 3).
    %     bjd and baryvel are computed for every source from jd, ra and dec
    %     (celestial.time.barycentricJD, jd in UTC, geocentric, as in
    %     imProc.db.insertCatalog); rows without ra/dec keep NaN.
    %     With Route "matcher" (the default: sources are stored only through the
    %     object matcher) the tables are not inserted from here: each one is
    %     published as one matlab_table_dump batch into the folder queue of the
    %     object matcher (db.object_matcher.MatcherQueueClient), whose manager adds
    %     the object id, inserts the rows and answers; the run waits for the answer.
    %     It needs no DB connection, and the manager of MatcherDomain must run on
    %     this machine. A failed batch stops the run, like a DB error. The same
    %     visit sent again is not answered "duplicate": ingestion_time_jd differs,
    %     so the batch is rejected (BATCH_TAG_CONFLICT) and nothing is stored;
    %     'MatcherBatchSuffix' sends it again on purpose, as new detections.
    %     Route "db" inserts straight into ClickHouse, without object ids, for
    %     tables that have no matcher columns (e.g. test databases).
    % Input  : - Root directory from where to inject the data.
    %          * ...,key,val,...
    %            'ProcDirTemplate' - Template of the visit dirs under RootDir. Default is '/proc/*'.
    %            'Version'         - Visit dirs are named HHMMSSv<N>, where N counts the reductions.
    %                                Only the dirs of reduction N = Version are used; other
    %                                reductions of a visit are skipped. Default is 1.
    %            'ExcludeFolder'   - Skip visit dirs whose folder contains it. Default is '_re'.
    %            'ExcludeVisits'   - Visit dirs to skip (string array or cell of char), as paths
    %                                ending in <camera>/<yyyy>/<mm>/<dd>/proc/<visit>, e.g. the
    %                                visits to be reprocessed. Only these last six parts are compared,
    %                                so the disk does not matter. Default is strings(0,1) (none).
    %            'Tables'          - Source tables to fill. Default is ["src_visit", "src_proc"].
    %            'ImageProcTable'  - If not empty, also insert the epoch image headers, corrected
    %                                with CorrectEpochPhot, into this table of DbName (e.g. a
    %                                clone of image_proc, "image_proc_c"; the Db* arguments are
    %                                used with either Route). Default is "" (not done).
    %            'ImageProcSpec'   - Columns of ImageProcTable: [] - the columns file
    %                                config/image_tables_columns.csv of this package (table
    %                                image_proc), or another source as in 'Spec'. Default is [].
    %            'CoaddImageTemplate' - File template of the coadd images, whose headers give
    %                                id_coadd of ImageProcTable. Default is 'LAST*coadd_Image_1.fits'.
    %            'CoaddImageHDU'   - HDU of the coadd image header. Default is 1.
    %            'Spec'            - Source of the columns of the two tables:
    %                                [] - production: the columns file
    %                                     config/src_tables_columns.csv of this package;
    %                                a .csv file - another columns file;
    %                                a .md file - a saved discussion text;
    %                                a number - development only: the live GitHub
    %                                     discussion (needs gh and network).
    %                                Write a columns file with
    %                                pipeline.last.insertDB.util.discussion2csv.
    %                                Default is [].
    %            'VisitTemplate'   - File template of the coadd catalogues. Default is 'LAST*coadd_Cat_1.fits'.
    %            'ProcTemplate'    - File template of the epoch catalogues. Default is 'LAST*proc_Cat_1.fits'.
    %            'HeadHDU'         - HDU of the image header in the catalogue FITS files. Default is 3.
    %            'ProcCatMat'      - File template of the epoch catalogue MAT file. Default is '*_sci_proc_Cat_1.mat'.
    %            'ProcHeadMat'     - File template of the epoch header MAT file. Default is '*_sci_proc_Head_1.mat'.
    %            'Db*'             - Database parameters. DbName default is 'last_test'.
    %            'DbConnector'     - "mex": db.mex.ClickHouseClient, native protocol
    %                                (production, Linux); "http":
    %                                db.http.ClickHouseHttpClient (where there is no
    %                                MEX, e.g. Windows). Default is "mex".
    %            'DbPort'          - If empty, 9000 for "mex" and 8123 for "http".
    %                                'ConnectorOpts' is used by "mex" only. Default is [].
    %            'PassKey'         - Passwords.yml entry of the DB password. Default is 'last'.
    %            'DbPass'          - DB password. If not empty, it is used instead of
    %                                the Passwords.yml entry (never logged). Default is "".
    %            'StatusStamp*'    - Stamp lines of the two tables. If empty,
    %                                "Injected into <DbName>.src_visit" / ".src_proc"
    %                                (<MatcherDomain> instead of <DbName> with "matcher"). Default is "".
    %            'StatusStampImageProc' - Stamp line of ImageProcTable. If empty,
    %                                "Corrected epoch headers injected into <DbName>.image_proc",
    %                                whatever the name of ImageProcTable, so that it stays true
    %                                when a clone replaces image_proc. Default is "".
    %            'StampFile'       - File in the visit dir where the stamps are written and looked
    %                                for. Not .status: the daily last-backup --remove on the
    %                                nodes replaces the archive .status with the node's copy.
    %                                Default is '.ingested'.
    %            'RemoteUser'      - User with write permission to the archive dirs (stamps are
    %                                written with su - RemoteUser). If empty, write directly, as
    %                                the user running this function (on euclid: euclid, the owner
    %                                of the archive). Default is ''.
    %            'TransferStamp'   - Use only visits whose .status contains this text, written by
    %                                the transfer when all the files of the visit have arrived
    %                                (the .status arrives before the other files). Other visits
    %                                are skipped and counted as "transfer not finished"; a later
    %                                run takes them. "" = do not check. Default is "transfered".
    %            'StampStatus'     - If false, insert without writing the stamps (for tests on
    %                                real archive dirs; a later run inserts the visits again). Default is true.
    %            'DryRun'          - If true, build the tables but do not insert or stamp. Default is false.
    %            'Route'           - "matcher": publish to the object matcher folder queue
    %                                (the Db* arguments are not used);
    %                                "db": insert into ClickHouse (the Db* arguments).
    %                                Default is "matcher".
    %            'MatcherDomain'   - Matcher domain; it decides the target database. Default is 'last1'.
    %            'MatcherQueue'    - "auto" (shared memory while it has room, else disk),
    %                                "shm" or "disk". Default is "auto".
    %            'MatcherTimeout'  - Seconds to wait for room in the queue, and then for the
    %                                answer of each batch. Default is 600.
    %            'MatcherBatchSuffix' - If not empty, "_<suffix>" is added to the batch ids
    %                                (letters, digits, . _ -). The matcher then takes a visit
    %                                it has already stored as new data: its detections are
    %                                stored once more. Default is "".
    %            'CorrectEpochPhot' - If true, correct the epoch photometry of the affected
    %                                pipeline versions before the insertion: aperture correction
    %                                (#1535, #1552), sign of the relative zero point (#1561), PT_ZP and
    %                                BACKMAG (#1562), epochs without calibration or relative zero
    %                                point (#1563, #1565), offset between the epochs and the coadd in
    %                                visits with changing transparency; see util.correctEpochPhot. Use the same value in
    %                                insertArchiveImageHeaders2DB. Default is true: the source tables
    %                                are filled with corrected epoch photometry only; false is for tests.
    %            'RewriteEpochPhot' - With CorrectEpochPhot: if true, the corrected epoch catalogs and
    %                                headers also replace the proc_Cat and proc_Head MAT files of the
    %                                visit (as RemoteUser), before the insertion. Not with DryRun.
    %                                Each rewrite touches the empty file .photcorr of the visit.
    %                                Default is false.
    %            'KeepTables'      - If true, also return .Visit and .Proc (the tables built)
    %                                of an inserted visit. Default is false.
    %            'MaxVisits'       - Stop after this number of ingested visits. Default is Inf.
    %            'Perf'            - If true, also write the time of every stage to
    %                                ~/matlab/log/last/insertArchive/insertDB_perf.log
    %                                (pipeline.last.insertDB.perf.perfLog). A failure to
    %                                write it does not stop the run. Default is true.
    %            'Logger'          - A MsgLogger (pipeline.last.insertDB.util.ingestLogger) for the run
    %                                start and end, each visit and each error. If empty, create one:
    %                                ~/matlab/log/last/insertDB/<yyyy>/<yyyy-mm-dd>/insertDB_tables.log.
    %                                If it has a ClickHouse log, the times of the stages are also
    %                                sent there as performance rows (perf_op
    %                                'insertSourceCatalogs.<stage>', corr_id = visit dir), with row
    %                                numbers and the answer of the matcher in attrs.
    %                                Default is [].
    % Output : - Structure array, one element per processed visit: .Dir, .Nvisit, .Nproc,
    %            .NimageProc (numbers of rows), .NoCoadd (true for a visit without coadd
    %            catalogues), .Status, .Time (seconds per stage: ReadVisit, ReadProc, EpochPhot
    %            (correctEpochPhot), ConvertVisit, ConvertProc, BjdVisit, BjdProc,
    %            ReadCoaddImage, ConvertImageProc, InsertVisit, InsertProc, InsertImageProc, Stamp),
    %            and with DryRun or KeepTables also .Visit, .Proc and .ImageProc (the tables built).
    %            With Route "matcher" .Matcher.Visit and .Matcher.Proc are the answers of
    %            the manager (batch_id, status, n_rows, n_new, n_matched, n_unmatched, ...).
    % Author : A.M. Krassilchtchikov (2026 Oct)
    % Example: R = pipeline.last.insertDB.insertArchiveSourceCatalogs2DB('/bigdata3/projects/last/data/LAST.01.04.02/2026/10/20/', 'DryRun',true, 'MaxVisits',1);
    %          pipeline.last.insertDB.insertArchiveSourceCatalogs2DB(RootDir, 'Tables',"src_visit")
    %          pipeline.last.insertDB.insertArchiveSourceCatalogs2DB(RootDir, 'Route',"db", 'DbName','my_test_db', 'StampStatus',false)

    arguments
        RootDir                = '/mnt/marvin/LAST.01*/';
        Args.ProcDirTemplate   = '/proc/*';
        Args.Version           = 1;
        Args.ExcludeFolder     = '_re';
        Args.ExcludeVisits     = strings(0,1);
        Args.Tables            = ["src_visit", "src_proc"];
        Args.ImageProcTable    = "";
        Args.ImageProcSpec     = [];
        Args.CoaddImageTemplate = 'LAST*coadd_Image_1.fits';
        Args.CoaddImageHDU     = 1;

        Args.Spec              = [];
        Args.VisitTemplate     = 'LAST*coadd_Cat_1.fits';
        Args.ProcTemplate      = 'LAST*proc_Cat_1.fits';
        Args.HeadHDU           = 3;
        Args.ProcCatMat        = '*_sci_proc_Cat_1.mat';
        Args.ProcHeadMat       = '*_sci_proc_Head_1.mat';

        Args.DbHost            = 'euclid';
        Args.DbName            = 'last_test';
        Args.DbUser            = 'default';
        Args.DbPort            = [];
        Args.DbConnector       = "mex";
        Args.PassKey           = 'last';
        Args.DbPass            = "";
        Args.AstroDBPassFile   = '~/.astropack/Passwords.yml';
        Args.ConnectorOpts     = struct('compression', db.mex.Compression.ZSTD);

        Args.StatusStampVisit  = "";
        Args.StatusStampProc   = "";
        Args.StatusStampImageProc = "";
        Args.StampFile         = '.ingested';
        Args.RemoteUser        = '';
        Args.TransferStamp     = "transfered";
        Args.StampStatus logical = true;
        Args.DryRun logical    = false;
        Args.Route             = "matcher";
        Args.MatcherDomain     = 'last1';
        Args.MatcherQueue      = "auto";
        Args.MatcherTimeout    = 600;
        Args.MatcherBatchSuffix = "";
        Args.CorrectEpochPhot logical = true;
        Args.RewriteEpochPhot logical = false;
        Args.KeepTables logical = false;
        Args.MaxVisits         = Inf;
        Args.Perf logical      = true;
        Args.Logger            = [];
    end

    FnName = 'insertArchiveSourceCatalogs2DB';
    TRun   = tic;
    Perf   = Args.Perf;
    perfStart(Perf, FnName);
    PerfEnd = onCleanup(@() perfLog(Perf, 'FINISH', toc(TRun)));   % on every exit, errors included

    % which of the two tables this run fills
    DoVisit = ismember("src_visit", Args.Tables);
    DoProc  = ismember("src_proc",  Args.Tables);
    % the corrected epoch image headers into a table with the columns of image_proc
    DoImage = strlength(string(Args.ImageProcTable)) > 0;
    % rows go to the object matcher queue instead of ClickHouse
    UseMatcher = strcmpi(Args.Route, "matcher");

    % columns file of this package unless the caller chose another source
    if isempty(Args.Spec)
        Args.Spec = fullfile(fileparts(mfilename('fullpath')), 'config', 'src_tables_columns.csv');
    end
    % each connector has its own server port
    if isempty(Args.DbPort)
        if strcmpi(Args.DbConnector, "http")
            Args.DbPort = 8123;
        else
            Args.DbPort = 9000;
        end
    end

    % default stamp lines
    if UseMatcher
        StampDb = string(Args.MatcherDomain);
        Target  = sprintf('object matcher domain %s, queue %s', Args.MatcherDomain, Args.MatcherQueue);
    else
        StampDb = string(Args.DbName);
        Target  = sprintf('%s:%d/%s (%s)', Args.DbHost, Args.DbPort, Args.DbName, Args.DbConnector);
    end
    if strlength(Args.StatusStampVisit) == 0
        Args.StatusStampVisit = "Injected into " + StampDb + ".src_visit";
    end
    if strlength(Args.StatusStampProc) == 0
        Args.StatusStampProc  = "Injected into " + StampDb + ".src_proc";
    end
    if strlength(Args.StatusStampImageProc) == 0
        Args.StatusStampImageProc = "Corrected epoch headers injected into " + string(Args.DbName) + ".image_proc";
    end
    if isempty(Args.ImageProcSpec)
        Args.ImageProcSpec = fullfile(fileparts(mfilename('fullpath')), 'config', 'image_tables_columns.csv');
    end
    % computed columns this function knows how to build
    Known   = ["id_coadd", "id_proc", "id_visit_src", "id_proc_src", "jd", "bjd", "baryvel", ...
               "ingestion_time_jd", "poisson_bias_mag"];

    if isempty(Args.Logger)
        Args.Logger = pipeline.last.insertDB.util.ingestLogger;
    end
    Log  = @(Level, Fmt, varargin) pipeline.last.insertDB.util.ingestLog(Args.Logger, Level, [FnName ' ' Fmt], varargin{:});
    Log(LogLevel.Info, 'start on %s: RootDir %s, ProcDirTemplate %s; tables %s in %s; spec %s; image headers into "%s"; CorrectEpochPhot %d, DryRun %d, StampStatus %d, MaxVisits %g', ...
        hostName, RootDir, Args.ProcDirTemplate, strjoin(Args.Tables, ','), Target, ...
        string(Args.Spec), string(Args.ImageProcTable), Args.CorrectEpochPhot, Args.DryRun, Args.StampStatus, Args.MaxVisits);
    perfLog(Perf, sprintf('START RootDir=%s route=%s target=%s DryRun=%d Version=%d MaxVisits=%g', ...
        RootDir, Args.Route, Target, Args.DryRun, Args.Version, Args.MaxVisits));

    try
        if ~ismember(lower(string(Args.Route)), ["db", "matcher"])
            error('insertArchiveSourceCatalogs2DB:route', 'Unknown Route "%s" (db or matcher)', Args.Route);
        end
        if (~UseMatcher || DoImage) && ~ismember(lower(string(Args.DbConnector)), ["mex", "http"])
            error('insertArchiveSourceCatalogs2DB:connector', 'Unknown DbConnector "%s" (mex or http)', Args.DbConnector);
        end

        % column specifications (columns file, or a discussion text for development)
        T0 = tic;
        if DoVisit
            [SpecVisit, InfoVisit] = pipeline.last.insertDB.util.loadColumnSpec(Args.Spec, 'TableName',"src_visit", ...
                                            'TableTag',"visit", 'DbName',Args.DbName, 'Log',Log);
            checkComputed(SpecVisit, Known);
        end
        if DoProc
            [SpecProc, InfoProc] = pipeline.last.insertDB.util.loadColumnSpec(Args.Spec, 'TableName',"src_proc", ...
                                            'TableTag',"proc", 'DbName',Args.DbName, 'Log',Log);
            checkComputed(SpecProc, Known);
        end
        if DoImage
            SpecImage = pipeline.last.insertDB.util.loadColumnSpec(Args.ImageProcSpec, 'TableName',"image_proc", ...
                                            'DbName',Args.DbName, 'Log',Log);
            checkComputed(SpecImage, ["ingestion_time_jd", "id_coadd"]);
        end
        perfLog(Perf, 'loadSpec', toc(T0));

        % ephemeris for the barycentric correction, loaded once
        T0 = tic;
        IP = celestial.INPOP;
        IP.populateTables('Ear', 'FileData','pos');
        IP.populateTables('Ear', 'FileData','vel');
        IP.populateTables('TT');
        perfLog(Perf, 'loadEphemeris', toc(T0));
        chPerf(Args.Logger, 'loadEphemeris', toc(T0), '', []);

        % the matcher queue client, whose table columns must be those of the specification
        if ~Args.DryRun && UseMatcher
            T0 = tic;
            MQ = db.object_matcher.MatcherQueueClient(Args.MatcherDomain, 'Queue', Args.MatcherQueue, ...
                                                      'PublishTimeout', Args.MatcherTimeout);
            if DoVisit, checkSchema(SpecVisit, matcherSchema(MQ, 'src_visit'), 'matcher src_visit'); end
            if DoProc,  checkSchema(SpecProc,  matcherSchema(MQ, 'src_proc'),  'matcher src_proc');  end
            Log(LogLevel.Info, 'matcher queue client of domain %s (%s writer), table columns checked, %.1f s', ...
                Args.MatcherDomain, MQ.Engine, toc(T0));
            perfLog(Perf, 'matcherSetup', toc(T0));
            chPerf(Args.Logger, 'matcherSetup', toc(T0), '', struct('domain', char(Args.MatcherDomain)));
        end

        % connect to the DB
        if ~Args.DryRun && (~UseMatcher || DoImage)
            T0 = tic;
            Pwd = Args.DbPass;
            if strlength(Pwd) == 0
                Configuration.getSingleton().loadFile(Args.AstroDBPassFile); % tell the PM where to look for passwords
                PM  = PasswordsManager;
                Pwd = PM.search(Args.PassKey).Pass;
            end
            DB  = openDb(Args, Pwd);
            % full table names, not 'use': the mex reopens the connection after some
            % errors, and a reopened connection is on the default database
            if DoVisit, InfoVisit.TableName = sprintf('%s.%s', Args.DbName, InfoVisit.TableName); end
            if DoProc,  InfoProc.TableName  = sprintf('%s.%s', Args.DbName, InfoProc.TableName);  end
            % the table columns must be those of the specification
            if DoVisit && ~UseMatcher
                SchemaVisit = DB.describe(InfoVisit.TableName);
                checkSchema(SpecVisit, SchemaVisit, InfoVisit.TableName);
            end
            if DoProc && ~UseMatcher
                SchemaProc  = DB.describe(InfoProc.TableName);
                checkSchema(SpecProc, SchemaProc, InfoProc.TableName);
            end
            if DoImage
                ImageTable  = sprintf('%s.%s', Args.DbName, Args.ImageProcTable);
                SchemaImage = DB.describe(ImageTable);
                checkSchema(SpecImage, SchemaImage, ImageTable);
            end
            Log(LogLevel.Info, 'connected to %s:%d (%s) and checked the table columns, %.1f s', ...
                Args.DbHost, Args.DbPort, Args.DbConnector, toc(T0));
            perfLog(Perf, 'dbConnect', toc(T0));
        end
    catch ME
        Log(LogLevel.Error, 'stopped before the first visit: %s%s', strtrim(ME.message), errWhere(ME));
        perfLog(Perf, sprintf('setupError %s', ME.message), toc(TRun));
        rethrow(ME)
    end

    % find all the visit directories according to the template
    T0   = tic;
    D    = dir(fullfile(RootDir, Args.ProcDirTemplate));
    Dirs = D([D.isdir]);
    if ~isempty(Args.ExcludeFolder)
        Dirs = Dirs(~contains({Dirs.folder}, Args.ExcludeFolder));
    end
    [Dirs, Nother] = selectVersion(Dirs, Args.Version);
    perfLog(Perf, sprintf('findDirs n=%d otherVersions=%d', numel(Dirs), Nother), toc(T0));
    Log(LogLevel.Info, '%d visit dirs (v%d); %d dirs of other reductions skipped', numel(Dirs), Args.Version, Nother);
    if ~isempty(Args.ExcludeVisits)
        Skip = false(size(Dirs));
        Excl = visitKey(Args.ExcludeVisits, true);
        for Idir = 1:numel(Dirs)
            Skip(Idir) = ismember(visitKey(fullfile(Dirs(Idir).folder, Dirs(Idir).name), false), Excl);
        end
        Dirs = Dirs(~Skip);
        Log(LogLevel.Info, '%d visit dirs skipped (in ExcludeVisits)', sum(Skip));
    end

    Result = struct('Dir',{}, 'Nvisit',{}, 'Nproc',{}, 'NimageProc',{}, 'NoCoadd',{}, 'Status',{}, 'Time',{}, ...
                    'Visit',{}, 'Proc',{}, 'ImageProc',{}, 'Matcher',{});
    Ndone  = 0;
    Count  = struct('NoStatus',0, 'Already',0, 'NotTransferred',0, 'NoCoadd',0);
    for Idir = 1:numel(Dirs)
        if Ndone >= Args.MaxVisits
            break
        end
        DataDir = fullfile(Dirs(Idir).folder, Dirs(Idir).name);
        TVisit  = tic;

        % skip visits without .status, or already injected into all the requested tables
        try
            StatusText = fileread(fullfile(DataDir, '.status'));
        catch
            Log(LogLevel.Warning, 'skipped %s: no .status', DataDir);
            Count.NoStatus = Count.NoStatus + 1;
            continue
        end
        StampText = readStamps(DataDir, Args.StampFile);
        NeedVisit = DoVisit && ~contains(StampText, Args.StatusStampVisit);
        NeedProc  = DoProc  && ~contains(StampText, Args.StatusStampProc);
        NeedImage = DoImage && ~contains(StampText, Args.StatusStampImageProc);
        if ~NeedVisit && ~NeedProc && ~NeedImage
            Count.Already = Count.Already + 1;
            continue
        end
        if strlength(Args.TransferStamp) > 0 && ~contains(StatusText, Args.TransferStamp)
            Log(LogLevel.Verbose, 'skipped %s: transfer not finished (no "%s" in .status)', DataDir, Args.TransferStamp);
            Count.NotTransferred = Count.NotTransferred + 1;
            continue
        end
        % without coadd catalogues: no source tables, but the image headers
        NoCoadd = isempty(dir(fullfile(DataDir, Args.VisitTemplate)));
        if NoCoadd
            NeedVisit = false;
            NeedProc  = false;
            if ~NeedImage
                Log(LogLevel.Verbose, 'skipped %s: no coadd catalogues', DataDir);
                Count.NoCoadd = Count.NoCoadd + 1;
                continue
            end
        end

        Time = struct('ReadVisit',0, 'ReadProc',0, 'EpochPhot',0, 'ConvertVisit',0, 'ConvertProc',0, 'BjdVisit',0, 'BjdProc',0, ...
                      'ReadCoaddImage',0, 'ConvertImageProc',0, 'InsertVisit',0, 'InsertProc',0, 'InsertImageProc',0, 'Stamp',0);
        R = struct('Dir',DataDir, 'Nvisit',0, 'Nproc',0, 'NimageProc',0, 'NoCoadd',NoCoadd, 'Status',"", 'Time',Time, ...
                   'Visit',[], 'Proc',[], 'ImageProc',[], 'Matcher',[]);
        perfLog(Perf, sprintf('visitStart %s', DataDir));

        % read and convert: an error here skips this visit only
        try
            JDnow = posixtime(datetime('now', 'TimeZone','UTC'))./86400 + 2440587.5;
            if NeedVisit
                T0 = tic;
                [CatV, HeadV] = readFitsCatalogs(DataDir, Args.VisitTemplate, Args.HeadHDU);
                R.Time.ReadVisit = toc(T0);
                perfLog(Perf, sprintf('readVisit source=fits catalogs=%d', numel(CatV)), R.Time.ReadVisit);
                if isempty(CatV)
                    error('insertArchiveSourceCatalogs2DB:noCoadd', 'no coadd catalogues');
                end
                T0 = tic;
                [TV, Missing] = catalogs2columns(CatV, HeadV, SpecVisit, "id_coadd", "ID_COADD", "id_visit_src", JDnow);
                R.Time.ConvertVisit = toc(T0);
                T0 = tic;
                TV = addBarycentric(TV, SpecVisit, IP);
                R.Time.BjdVisit = toc(T0);
                R.Nvisit = numel(TV.ingestion_time_jd);
                logMissing(Log, DataDir, 'src_visit', "ID_COADD", Missing);
                perfLog(Perf, sprintf('convertVisit rows=%d', R.Nvisit), R.Time.ConvertVisit);
                perfLog(Perf, sprintf('bjdVisit rows=%d', R.Nvisit), R.Time.BjdVisit);
            end
            if NeedProc || NeedImage
                T0 = tic;
                [CatP, HeadP, Source] = readEpochCatalogs(DataDir, Args);
                R.Time.ReadProc = toc(T0);
                perfLog(Perf, sprintf('readProc source=%s catalogs=%d', Source, numel(CatP)), R.Time.ReadProc);
                if isempty(CatP)
                    error('insertArchiveSourceCatalogs2DB:noProc', 'no epoch catalogues');
                end
                if Args.CorrectEpochPhot
                    if ~NeedVisit
                        % correctEpochPhot reads the coadds
                        CatV  = [];
                        HeadV = [];
                    end
                    T0 = tic;
                    [CatP, HeadP, InfoP] = pipeline.last.insertDB.util.correctEpochPhot(DataDir, 'Cat',CatP, 'Head',HeadP, ...
                        'CoaddCat',CatV, 'CoaddHead',HeadV, 'Rewrite',Args.RewriteEpochPhot && ~Args.DryRun, 'RemoteUser',Args.RemoteUser);
                    R.Time.EpochPhot = toc(T0);
                    perfLog(Perf, sprintf('epochPhot catalogs=%d files=%d', numel(CatP), numel(InfoP.Rewritten)), R.Time.EpochPhot);
                    if any(InfoP.VerFromCoadd)
                        Log(LogLevel.Info, '%s: %d epoch catalogs without a readable PIPEVER have the version of the coadd', ...
                            DataDir, sum(InfoP.VerFromCoadd));
                    end
                    if any(InfoP.NoVersion)
                        Log(LogLevel.Warning, '%s: %d epoch catalogs have no version, also not in the coadd: not corrected', ...
                            DataDir, sum(InfoP.NoVersion));
                    end
                end
            end
            if NeedProc
                T0 = tic;
                [TP, Missing] = catalogs2columns(CatP, HeadP, SpecProc, "id_proc", "ID_PROC", "id_proc_src", JDnow);
                R.Time.ConvertProc = toc(T0);
                T0 = tic;
                TP = addBarycentric(TP, SpecProc, IP);
                R.Time.BjdProc = toc(T0);
                R.Nproc = numel(TP.ingestion_time_jd);
                logMissing(Log, DataDir, 'src_proc', "ID_PROC", Missing);
                perfLog(Perf, sprintf('convertProc rows=%d', R.Nproc), R.Time.ConvertProc);
                perfLog(Perf, sprintf('bjdProc rows=%d', R.Nproc), R.Time.BjdProc);
            end
            if NeedImage
                % the coadd image headers give id_coadd, as in insertArchiveImageHeaders2DB
                T0 = tic;
                HeadI = readFitsHeaders(DataDir, Args.CoaddImageTemplate, Args.CoaddImageHDU);
                R.Time.ReadCoaddImage = toc(T0);
                T0 = tic;
                TI = pipeline.last.insertDB.util.imageProcRows(HeadP, HeadI, SpecImage, JDnow);
                R.Time.ConvertImageProc = toc(T0);
                R.NimageProc = numel(HeadP);
                perfLog(Perf, sprintf('convertImageProc rows=%d coaddImages=%d', R.NimageProc, numel(HeadI)), R.Time.ConvertImageProc);
            end
        catch ME
            perfLog(Perf, sprintf('visitEnd readError %s %s', DataDir, ME.message), toc(TVisit));
            chPerf(Args.Logger, 'visit', toc(TVisit), DataDir, struct('status', 'read error', 'error', strtrim(ME.message)));
            Log(LogLevel.Warning, 'skipped %s: %s%s', DataDir, strtrim(ME.message), errWhere(ME));
            R.Status = "read error: " + strtrim(ME.message) + errWhere(ME);
            Result(end+1) = R; %#ok<AGROW>
            continue
        end

        if Args.DryRun || Args.KeepTables
            if NeedVisit, R.Visit = TV; end
            if NeedProc,  R.Proc  = TP; end
            if NeedImage, R.ImageProc = TI; end
        end
        if Args.DryRun
            R.Status = "dry run";
        else
            % a DB error stops the run, as in insertArchiveImages2DB
            try
                if NeedVisit
                    T0 = tic;
                    if UseMatcher
                        R.Matcher.Visit = sendToMatcher(Log, MQ, DataDir, 'src_visit', TV, Args);
                    else
                        DB.insert(InfoVisit.TableName, TV, SchemaVisit);
                    end
                    R.Time.InsertVisit = toc(T0);
                    perfLog(Perf, sprintf('insertVisit rows=%d rowsPerSec=%.0f', R.Nvisit, rowRate(R.Nvisit, R.Time.InsertVisit)), R.Time.InsertVisit);
                    if Args.StampStatus
                        T0 = tic;
                        appendStamp(DataDir, Args.StampFile, Args.StatusStampVisit, Args.RemoteUser);
                        R.Time.Stamp = toc(T0);
                        perfLog(Perf, 'stampVisit', R.Time.Stamp);
                        Log(LogLevel.Verbose, 'stamped %s: %s', DataDir, Args.StatusStampVisit);
                    end
                end
                if NeedProc
                    T0 = tic;
                    if UseMatcher
                        R.Matcher.Proc = sendToMatcher(Log, MQ, DataDir, 'src_proc', TP, Args);
                    else
                        DB.insert(InfoProc.TableName, TP, SchemaProc);
                    end
                    R.Time.InsertProc = toc(T0);
                    perfLog(Perf, sprintf('insertProc rows=%d rowsPerSec=%.0f', R.Nproc, rowRate(R.Nproc, R.Time.InsertProc)), R.Time.InsertProc);
                    if Args.StampStatus
                        T0 = tic;
                        appendStamp(DataDir, Args.StampFile, Args.StatusStampProc, Args.RemoteUser);
                        R.Time.Stamp = R.Time.Stamp + toc(T0);
                        perfLog(Perf, 'stampProc', toc(T0));
                        Log(LogLevel.Verbose, 'stamped %s: %s', DataDir, Args.StatusStampProc);
                    end
                end
                if NeedImage
                    T0 = tic;
                    DB.insert(ImageTable, pipeline.last.insertDB.util.dropEmptyText(TI), SchemaImage);
                    R.Time.InsertImageProc = toc(T0);
                    perfLog(Perf, sprintf('insertImageProc rows=%d', R.NimageProc), R.Time.InsertImageProc);
                    if Args.StampStatus
                        T0 = tic;
                        appendStamp(DataDir, Args.StampFile, Args.StatusStampImageProc, Args.RemoteUser);
                        R.Time.Stamp = R.Time.Stamp + toc(T0);
                        Log(LogLevel.Verbose, 'stamped %s: %s', DataDir, Args.StatusStampImageProc);
                    end
                end
            catch ME
                Log(LogLevel.Error, 'stopped at %s: %s%s', DataDir, strtrim(ME.message), errWhere(ME));
                perfLog(Perf, sprintf('visitEnd dbError %s %s', DataDir, ME.message), toc(TVisit));
                chPerfVisit(Args, DataDir, R, 'db error', toc(TVisit));
                logSummary(Log, Perf, Result, Count, toc(TRun), Args.Logger);
                rethrow(ME)
            end
            R.Status = "injected";
        end
        NoCoaddText = '';
        if R.NoCoadd
            NoCoaddText = ' (no coadds: image headers only)';
        end
        Log(LogLevel.Info, ['%s %s: %d coadd, %d epoch, %d image header rows%s; read %.2f+%.2f s, epoch photometry %.2f s, convert %.2f+%.2f+%.2f s, bjd %.2f+%.2f s, ' ...
            'insert %.2f+%.2f+%.2f s (%.0f+%.0f rows/s), stamp %.2f s, total %.2f s'], R.Status, DataDir, R.Nvisit, R.Nproc, R.NimageProc, NoCoaddText, ...
            R.Time.ReadVisit, R.Time.ReadProc, R.Time.EpochPhot, R.Time.ConvertVisit, R.Time.ConvertProc, R.Time.ConvertImageProc, R.Time.BjdVisit, R.Time.BjdProc, ...
            R.Time.InsertVisit, R.Time.InsertProc, R.Time.InsertImageProc, rowRate(R.Nvisit, R.Time.InsertVisit), rowRate(R.Nproc, R.Time.InsertProc), ...
            R.Time.Stamp, toc(TVisit));
        perfLog(Perf, sprintf('visitEnd %s %s', R.Status, DataDir), toc(TVisit));
        chPerfVisit(Args, DataDir, R, char(R.Status), toc(TVisit));
        Result(end+1) = R; %#ok<AGROW>
        Ndone = Ndone + 1;
    end
    logSummary(Log, Perf, Result, Count, toc(TRun), Args.Logger);

    if ~Args.DryRun && (~UseMatcher || DoImage)
        DB.delete;
    end
end

% internal functions

function DB = openDb(Args, Pwd)
    % ClickHouse client of the requested connector
    if strcmpi(Args.DbConnector, "http")
        DB = db.http.ClickHouseHttpClient(Args.DbHost, Args.DbPort, Args.DbUser, Pwd);
    else
        DB = db.mex.ClickHouseClient(Args.DbHost, Args.DbPort, Args.DbUser, Pwd, Args.ConnectorOpts);
    end
end

function Schema = matcherSchema(MQ, TableName)
    % Columns of one table of the matcher client, in the form checkSchema takes
    S      = MQ.loadSchema(TableName, MQ.SchemaDir);
    Schema = struct('name', string({S.columns.name}));
end

function Answer = sendToMatcher(Log, MQ, DataDir, TableName, T, Args)
    % Publish one table to the matcher queue and wait for the answer; a failed batch is an error
    Options = {'Timeout', Args.MatcherTimeout};
    if strlength(Args.MatcherBatchSuffix) > 0
        % the client's repeatable batch id of these data, with the suffix: a new batch for the matcher
        Id      = MQ.batchId(MQ.prepare(TableName, T), MQ.loadSchema(TableName, MQ.SchemaDir));
        Options = [Options, {'BatchId', [Id '_' char(Args.MatcherBatchSuffix)]}];
    end
    [Answer, Info] = MQ.publishAndWait(TableName, T, Options{:});
    Answer.queue = Info.queue;
    Log(LogLevel.Info, '%s %s: batch %s (%s queue) %s: %d rows, %d new objects, %d matched, %d unmatched, manager %.0f ms', ...
        DataDir, TableName, Info.batch_id, Info.queue, Answer.status, Answer.n_rows, Answer.n_new, ...
        Answer.n_matched, Answer.n_unmatched, Answer.elapsed_ms);
end

function perfStart(Perf, FnName)
    % Banner of a run in the performance log
    if ~Perf
        return
    end
    try
        pipeline.last.insertDB.perf.perfLogRunBanner(FnName);
    catch ME
        warning('insertArchiveSourceCatalogs2DB:perfLog', 'Performance log not written: %s', ME.message);
    end
end

function perfLog(Perf, Message, Seconds)
    % One line of the performance log; never stops the ingestion
    if ~Perf
        return
    end
    Message = ['insertArchiveSourceCatalogs2DB ' regexprep(strtrim(char(Message)), '\s*\n\s*', ' / ')];
    try
        if nargin < 3
            pipeline.last.insertDB.perf.perfLog(Message);
        else
            pipeline.last.insertDB.perf.perfLog(Message, Seconds);
        end
    catch ME
        warning('insertArchiveSourceCatalogs2DB:perfLog', 'Performance log not written: %s', ME.message);
    end
end

function Rate = rowRate(Nrow, Seconds)
    % Rows per second, 0 if nothing was timed
    Rate = 0;
    if Seconds > 0
        Rate = Nrow ./ Seconds;
    end
end

function logMissing(Log, DataDir, TableName, IdKey, Missing)
    % Report the values that were filled with defaults while converting a visit
    if ~isempty(Missing.Columns)
        Log(LogLevel.Warning, '%s %s: catalogue column(s) missing in some catalogs, filled with defaults: %s', ...
            DataDir, TableName, strjoin(Missing.Columns + " (" + string(Missing.Ncat) + ")", ', '));
    end
    if Missing.NoId > 0
        Log(LogLevel.Warning, '%s %s: %d catalog(s) without %s, rows get ID 0', DataDir, TableName, Missing.NoId, IdKey);
    end
    if Missing.NoJd > 0
        Log(LogLevel.Warning, '%s %s: %d catalog(s) without MIDJD, rows get jd NaN', DataDir, TableName, Missing.NoJd);
    end
end

function logSummary(Log, Perf, Result, Count, Seconds, Logger)
    % Log the totals of the run, and send them to the ClickHouse log at once
    St = string({Result.Status});
    Ok = ismember(St, ["injected", "dry run"]);
    Log(LogLevel.Info, 'end: %d visits injected, %d dry run, %d skipped (read errors), %d without .status, %d transfer not finished, %d done before, %d without coadds; %d coadd + %d epoch + %d image header rows (%d visits without coadds); %.1f s', ...
        sum(St == "injected"), sum(St == "dry run"), sum(startsWith(St, "read error")), Count.NoStatus, Count.NotTransferred, Count.Already, ...
        Count.NoCoadd, sum([Result(Ok).Nvisit]), sum([Result(Ok).Nproc]), sum([Result(Ok).NimageProc]), sum([Result(Ok).NoCoadd]), Seconds);
    perfLog(Perf, sprintf('SUMMARY injected=%d dryRun=%d readError=%d noStatus=%d notTransferred=%d already=%d noCoadd=%d visitRows=%d procRows=%d', ...
        sum(St == "injected"), sum(St == "dry run"), sum(startsWith(St, "read error")), Count.NoStatus, Count.NotTransferred, ...
        Count.Already, Count.NoCoadd, sum([Result(Ok).Nvisit]), sum([Result(Ok).Nproc])), Seconds);
    chPerf(Logger, 'run', Seconds, '', struct('visits_injected', sum(St == "injected"), 'visits_dry_run', sum(St == "dry run"), ...
        'visits_read_error', sum(startsWith(St, "read error")), 'visits_no_coadd', Count.NoCoadd, 'visit_rows', sum([Result(Ok).Nvisit]), ...
        'proc_rows', sum([Result(Ok).Nproc]), 'image_proc_rows', sum([Result(Ok).NimageProc])));
    if ~isempty(Logger) && ~isempty(Logger.ChLog)
        Logger.ChLog.flush();
    end
end

function chPerf(Logger, Stage, Seconds, CorrId, Attrs)
    % One performance row of this function in the ClickHouse log (nothing if the logger has none)
    pipeline.last.insertDB.util.ingestPerf(Logger, ['insertSourceCatalogs.' Stage], Seconds, CorrId, Attrs);
end

function chPerfVisit(Args, DataDir, R, Status, Seconds)
    % Performance rows of one visit: one per stage that took time, and one for the whole visit
    Stages = {'ReadVisit','readVisit','Nvisit'; 'ReadProc','readProc','Nproc'; ...
              'ConvertVisit','convertVisit','Nvisit'; 'ConvertProc','convertProc','Nproc'; ...
              'BjdVisit','bjdVisit','Nvisit'; 'BjdProc','bjdProc','Nproc'; ...
              'ReadCoaddImage','readCoaddImage',''; 'ConvertImageProc','convertImageProc','NimageProc'; ...
              'InsertVisit','insertVisit','Nvisit'; 'InsertProc','insertProc','Nproc'; 'InsertImageProc','insertImageProc','NimageProc'; ...
              'Stamp','stamp',''};
    for I = 1:size(Stages, 1)
        T = R.Time.(Stages{I,1});
        if T <= 0
            continue
        end
        Attrs = struct();
        if ~isempty(Stages{I,3})
            Attrs.rows = R.(Stages{I,3});
        end
        if startsWith(Stages{I,2}, 'insert')
            Attrs.route = lower(char(Args.Route));
            if strcmp(Stages{I,2}, 'insertImageProc')
                Attrs.route = 'db';
            end
            Attrs.rows_per_s = round(rowRate(R.(Stages{I,3}), T));
            Table = extractAfter(Stages{I,2}, 'insert');   % 'Visit' or 'Proc'
            if isfield(R.Matcher, Table)
                Attrs = addAnswer(Attrs, R.Matcher.(char(Table)));
            end
        end
        chPerf(Args.Logger, Stages{I,2}, T, DataDir, Attrs);
    end
    chPerf(Args.Logger, 'visit', Seconds, DataDir, struct('status', Status, 'visit_rows', R.Nvisit, ...
        'proc_rows', R.Nproc, 'image_proc_rows', R.NimageProc, 'rows_per_s', round(rowRate(R.Nvisit + R.Nproc, Seconds))));
end

function Attrs = addAnswer(Attrs, Answer)
    % Add the answer of the matcher manager for one batch to the values of a performance row
    Names = ["batch_id", "queue", "status", "n_rows", "n_new", "n_matched", "n_unmatched", ...
             "elapsed_ms", "resolve_ms", "insert_ms"];
    for Name = Names
        if isfield(Answer, Name) && ~isempty(Answer.(Name))
            Attrs.(Name) = Answer.(Name);
        end
    end
end

function Where = errWhere(ME)
    % Function and line where an error happened, as ' (name, line N)'
    Where = '';
    if ~isempty(ME.stack)
        Where = sprintf(' (%s, line %d)', ME.stack(1).name, ME.stack(1).line);
    end
end

function Name = hostName
    % Host name of this computer
    [~, Name] = system('hostname');
    Name = strtrim(Name);
end

function [Dirs, Nother] = selectVersion(Dirs, Version)
    % Keep the visit dirs HHMMSSv<Version>; Nother is the number of HHMMSSv<N> dirs of other reductions
    Tok  = regexp({Dirs.name}, '^\d{6}v(\d+)$', 'tokens', 'once');
    Good = ~cellfun(@isempty, Tok);
    Ver  = nan(numel(Dirs), 1);
    Ver(Good) = str2double(string(Tok(Good)));
    Keep   = Ver == Version;
    Nother = sum(Good) - sum(Keep);
    Dirs   = Dirs(Keep);
end

function Key = visitKey(Paths, Strict)
    % The last six parts of visit dir paths, <camera>/<yyyy>/<mm>/<dd>/proc/<visit>, so that
    % the same visit matches on any disk (the archive links /bigdata3 to /bigdata2).
    % Strict: an entry with fewer parts is an error (ExcludeVisits); else all its parts are kept.
    Paths = string(Paths);
    Key   = strings(size(Paths));
    for I = 1:numel(Paths)
        Parts = split(Paths(I), "/");
        Parts = Parts(Parts ~= "");
        if numel(Parts) < 6
            if Strict
                error('insertArchiveSourceCatalogs2DB:excludeVisits', ...
                      'ExcludeVisits entry "%s" does not end in <camera>/<yyyy>/<mm>/<dd>/proc/<visit>', Paths(I));
            end
            Key(I) = join(Parts, "/");
        else
            Key(I) = join(Parts(end-5:end), "/");
        end
    end
end

function checkSchema(Spec, Schema, TableName)
    % Error if the columns of the discussion text differ from those of the DB table
    InDb   = string(Schema.name);
    Extra  = setdiff(Spec.Column, InDb);
    Absent = setdiff(InDb, Spec.Column);
    if ~isempty(Extra) || ~isempty(Absent)
        error('insertArchiveSourceCatalogs2DB:schema', 'Table %s does not match the discussion: not in table: %s; not in discussion: %s', ...
              TableName, strjoin(Extra, ', '), strjoin(Absent, ', '));
    end
end

function checkComputed(Spec, Known)
    % Error if the discussion asks for a computed column this function does not compute
    Computed = Spec.Column(Spec.Kind == "computed");
    Unknown  = setdiff(Computed, Known);
    if ~isempty(Unknown)
        error('insertArchiveSourceCatalogs2DB:computed', 'No rule to compute column(s): %s', strjoin(Unknown, ', '));
    end
end

function [Cat, Head] = readFitsCatalogs(DataDir, Template, HDU)
    % Read the catalogues and their image headers of all files matching the template in a visit dir
    List = dir(fullfile(DataDir, Template));
    if isempty(List)
        Cat  = AstroCatalog.empty;
        Head = AstroHeader.empty;
        return
    end
    Files = fullfile(DataDir, {List.name});
    Cat   = AstroCatalog(Files);
    Head  = AstroHeader(Files, HDU);
end

function Head = readFitsHeaders(DataDir, Template, HDU)
    % The headers of the FITS files of a visit matching the template (empty if there are none)
    List = dir(fullfile(DataDir, Template));
    if isempty(List)
        Head = AstroHeader.empty;
    else
        Head = AstroHeader(fullfile(DataDir, {List.name}), HDU);
    end
end

function [Cat, Head, Source] = readEpochCatalogs(DataDir, Args)
    % Read the epoch catalogues and headers of a visit: from the proc_Cat/proc_Head
    % MAT files if there are such, else from the proc_Cat FITS files.
    % Source is "mat" or "fits".
    Source = "mat";
    if isempty(dir(fullfile(DataDir, Args.ProcHeadMat))) || isempty(dir(fullfile(DataDir, Args.ProcCatMat)))
        Source = "fits";
        [Cat, Head] = readFitsCatalogs(DataDir, Args.ProcTemplate, Args.HeadHDU);
    else
        [Cat, Head] = pipeline.last.load.loadEpochCatMat(DataDir, 'Read',"both", ...
                                                         'CatTemplate',Args.ProcCatMat, 'HeadTemplate',Args.ProcHeadMat);
        Cat  = reshape(Cat.',  1, []);   % order of the FITS file names: epoch, then crop
        Head = reshape(Head.', 1, []);
    end
end

function [T, Missing] = catalogs2columns(Cat, Head, Spec, IdCol, IdKey, RowCol, JDnow)
    % Concatenate the catalogues into a struct of column arrays, as selected and typed in Spec,
    % and add the computed columns (except bjd and baryvel).
    % Missing reports what was filled with defaults, among the catalogs with rows:
    % .Columns (catalogue column names) and .Ncat (in how many catalogs each),
    % .NoId and .NoJd (catalogs without the ID or MIDJD header value).
    Ncat  = numel(Cat);
    Nrow  = arrayfun(@(C) size(C.Catalog, 1), Cat(:));
    Ntot  = sum(Nrow);
    IsCat = find(Spec.Kind == "catalog")';
    T     = struct();
    for Icol = 1:height(Spec)
        T.(Spec.Column(Icol)) = emptyColumn(Spec.Type(Icol), Ntot);
    end
    ID  = zeros(Ncat, 1, 'uint64');
    JD  = nan(Ncat, 1);
    Nabsent = zeros(numel(IsCat), 1);
    Pos = 0;
    for Ic = 1:Ncat
        if Nrow(Ic) == 0
            continue
        end
        Rows = Pos + (1:Nrow(Ic))';
        Data = Cat(Ic).Catalog;
        if istable(Data)
            Data = table2array(Data);
        end
        [Found, Ind] = ismember(lower(Spec.Keyword(IsCat)), lower(string(Cat(Ic).ColNames)));
        Nabsent = Nabsent + ~Found(:);
        for Ik = find(Found(:))'
            Icol = IsCat(Ik);
            T.(Spec.Column(Icol))(Rows) = castColumn(Data(:, Ind(Ik)), Spec.Type(Icol));
        end
        ID(Ic) = idValue(keyValue(Head(Ic), IdKey));
        JD(Ic) = numValue(keyValue(Head(Ic), 'MIDJD'));
        if isfield(T, RowCol)
            T.(RowCol)(Rows) = (1:Nrow(Ic))';
        end
        Pos = Pos + Nrow(Ic);
    end
    Used    = Nrow > 0;
    Missing = struct('Columns',reshape(Spec.Keyword(IsCat(Nabsent > 0)), [], 1), 'Ncat',Nabsent(Nabsent > 0), ...
                     'NoId',sum(ID(Used) == 0), 'NoJd',sum(isnan(JD(Used))));
    T = pipeline.last.insertDB.util.wrapRaUpix(T);   % for old visits, issue #1564
    % a column also for a single catalog (repelem of a scalar gives a row)
    if isfield(T, IdCol)
        T.(IdCol) = reshape(repelem(ID, Nrow), [], 1);
    end
    if isfield(T, 'jd')
        T.jd = reshape(repelem(JD, Nrow), [], 1);
    end
    if isfield(T, 'ingestion_time_jd')
        T.ingestion_time_jd(:) = JDnow;
    end
    if isfield(T, 'poisson_bias_mag')
        SN = double(T.sn);
        Bias = nan(Ntot, 1);
        Bias(SN > 0) = 1.0857 ./ SN(SN > 0).^2;
        T.poisson_bias_mag = castColumn(Bias, Spec.Type(Spec.Column == "poisson_bias_mag"));
    end
end

function T = addBarycentric(T, Spec, IP)
    % bjd and baryvel of every source with finite jd, ra, dec (jd in UTC, geocentric, as imProc.db.insertCatalog)
    if ~isfield(T, 'bjd') && ~isfield(T, 'baryvel')
        return
    end
    Good = isfinite(T.jd) & isfinite(T.ra) & isfinite(T.dec);
    if ~any(Good)
        return
    end
    [BJD, BVel] = celestial.time.barycentricJD(T.jd(Good), double(T.ra(Good)), double(T.dec(Good)), 'INPOP',IP, ...
                                               'GeoPos',[], 'InTimeScale','UTC', 'CooUnits','deg', 'VelOutUnits','cm/s');
    if isfield(T, 'bjd')
        T.bjd(Good) = castColumn(BJD, Spec.Type(Spec.Column == "bjd"));
    end
    if isfield(T, 'baryvel')
        T.baryvel(Good) = castColumn(BVel, Spec.Type(Spec.Column == "baryvel"));
    end
end

function Col = emptyColumn(Type, N)
    % Column of N default values with the MATLAB class of the ClickHouse type
    switch char(Type)
        case 'Float64'
            Col = nan(N, 1);
        case 'Float32'
            Col = nan(N, 1, 'single');
        case {'UInt8','UInt16','UInt32','UInt64','Int8','Int16','Int32','Int64'}
            Col = zeros(N, 1, lower(char(Type)));
        otherwise
            error('insertArchiveSourceCatalogs2DB:type', 'Unsupported column type %s', Type);
    end
end

function V = castColumn(V, Type)
    % Catalogue values -> MATLAB class of the ClickHouse type (NaN -> 0 for integer types)
    switch char(Type)
        case 'Float64'
            V = double(V);
        case 'Float32'
            V = single(V);
        otherwise
            V(isnan(V)) = 0;
            V = cast(round(V), lower(char(Type)));   % cast saturates at the type limits
    end
end

function V = numValue(Val)
    % Header value -> double (NaN if blank or not a number)
    if isnumeric(Val) || islogical(Val)
        if isempty(Val)
            V = NaN;
        else
            V = double(Val(1));
        end
    elseif ischar(Val) || isstring(Val)
        V = str2double(Val);
    else
        V = NaN;
    end
end

function Val = keyValue(H, Key)
    % Raw value of a header keyword ([] if missing)
    I = find(strcmp(H.Data(:,1), Key), 1);
    if isempty(I)
        Val = [];
    else
        Val = H.Data{I,2};
    end
end

function V = idValue(Val)
    % ID header value (text) -> uint64, 0 if missing
    V = uint64(0);
    if ischar(Val) || isstring(Val)
        T = sscanf(char(Val), '%lu');
        if ~isempty(T)
            V = T;
        end
    elseif isnumeric(Val) && ~isempty(Val) && ~isnan(Val)
        V = uint64(Val);
    end
end

function Text = readStamps(DataDir, StampFile)
    % Text of the visit stamp file, '' if there is none
    File = fullfile(DataDir, StampFile);
    if isfile(File)
        Text = fileread(File);
    else
        Text = '';
    end
end

function appendStamp(DataDir, StampFile, Stamp, RemoteUser)
    % Append a time-stamped line to the visit stamp file (created if missing)
    Line = sprintf('%s %s', tools.timeStamp.getTimeStamp, Stamp);
    if isempty(RemoteUser)
        FID = fopen(fullfile(DataDir, StampFile), 'a');
        if FID < 0
            error('insertArchiveSourceCatalogs2DB:status', 'Rows inserted but not stamped in %s/%s', DataDir, StampFile);
        end
        fprintf(FID, '%s\n', Line);
        fclose(FID);
    else
        Cmd = sprintf('su - %s -c "echo ''%s'' >> %s/%s"', RemoteUser, Line, DataDir, StampFile);
        [Status, Out] = system(Cmd);
        if Status ~= 0
            % stop: with MergeTree an unstamped visit would be inserted again by the next run
            error('insertArchiveSourceCatalogs2DB:status', 'Rows inserted but not stamped in %s/%s: %s', DataDir, StampFile, Out);
        end
    end
end
