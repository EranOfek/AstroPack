function [Result] = insertArchiveKnownAsteroids2DB(RootDir, Args)
    % Insert the known asteroids found in archived LAST v1 visits into the src_asteroids table
    %     This is post-processing, not intended to be used in real time within the pipeline.
    %     Goes from visit to visit (proc/*v1 directories), reads the visit file of
    %     known asteroids (*_sci_coadd_Asteroids.Known_1.mat, one row per asteroid
    %     detected in a coadd image), keeps and converts the columns of the columns
    %     file, adds the computed columns, inserts the rows and writes a stamp line
    %     to the visit StampFile. The logic follows
    %     pipeline.last.insertDB.insertArchiveImageHeaders2DB.
    %     Computed columns, from the header of the coadd image of the row's CROPID
    %     (HDU 1 of *_<CROPID>_sci_coadd_Image_1.fits):
    %     - id_coadd: ID_COADD of the header (the ID_COADD column of the file is a
    %                 double, rounded by up to a few hundred, so it is not used);
    %     - jd      : MIDJD of the header;
    %     - ingestion_time_jd.
    %     Rows whose coadd header is missing keep id_coadd 0 and jd NaN (logged).
    %     A visit without the file, or with an empty one, is stamped too, with
    %     "(0 rows)", so later runs skip it.
    %     An error while reading a visit skips that visit; a DB or stamp error
    %     stops the run.
    % Input  : - Root directory from where to inject the data.
    %          * ...,key,val,...
    %            'ProcDirTemplate' - Template of the visit dirs under RootDir. Default is '/proc/*'.
    %            'Version'         - Visit dirs are named HHMMSSv<N>, where N counts the reductions.
    %                                Only the dirs of reduction N = Version are used; other
    %                                reductions of a visit are skipped. Default is 1.
    %            'ExcludeFolder'   - Skip visit dirs whose folder contains it. Default is '_re'.
    %            'TableName'       - Table name. Default is 'src_asteroids'.
    %            'Spec'            - Columns file of the table. If empty, the file
    %                                config/src_asteroids_columns.csv of this package
    %                                (written from sql/src_asteroids.sql). Default is [].
    %            'AsteroidTemplate' - File template of the known asteroids file.
    %                                Default is '*_sci_coadd_Asteroids.Known_1.mat'.
    %            'CoaddTemplate'   - sprintf template of the coadd image of one CROPID.
    %                                Default is '*_%03d_sci_coadd_Image_1.fits'.
    %            'CoaddHDU'        - HDU of the coadd header. Default is 1.
    %            'Db*'             - Database parameters. DbName default is 'last_test'.
    %            'PassKey'         - Passwords.yml entry of the DB password. Default is 'last'.
    %            'StatusStamp'     - Stamp line. If empty, "Injected into <DbName>.<TableName>".
    %                                Visits without rows get it with " (0 rows)" added. Default is "".
    %            'StampFile'       - File in the visit dir where the stamps are written and looked
    %                                for. Not .status: the daily last-backup --remove on the
    %                                nodes replaces the archive .status with the node's copy.
    %                                Default is '.ingested'.
    %            'RemoteUser'      - User with write permission to the archive dirs (stamps are
    %                                written with su - RemoteUser). If empty, write directly.
    %                                Default is 'euclid'.
    %            'TransferStamp'   - Use only visits whose .status contains this text, written by
    %                                the transfer when all the files of the visit have arrived
    %                                (the .status arrives before the other files). Other visits
    %                                are skipped and counted as "transfer not finished"; a later
    %                                run takes them. "" = do not check. Default is "transfered".
    %            'StampStatus'     - If false, insert without writing the stamps (for tests on
    %                                real archive dirs; a later run inserts the visits again). Default is true.
    %            'DryRun'          - If true, build the tables but do not insert or stamp. Default is false.
    %            'MaxVisits'       - Stop after this number of ingested visits (with or without
    %                                rows). Default is Inf.
    %            'Logger'          - A MsgLogger (pipeline.last.insertDB.util.ingestLogger) for the run
    %                                start and end, each visit and each error. If empty, create one:
    %                                ~/matlab/log/last/insertDB/<yyyy>/<yyyy-mm-dd>/insertDB_tables.log.
    %                                Default is [].
    % Output : - Structure array, one element per processed visit: .Dir, .Nrow (rows),
    %            .NoFile (true if the visit has no known asteroids file), .NoCoadd (rows
    %            without a coadd header), .Status, .Time (seconds per stage: Read,
    %            ReadCoadd, Convert, Insert, Stamp), and with DryRun also .Table (the table built).
    % Author : A.M. Krassilchtchikov (2026 Dec)
    % Example: R = pipeline.last.insertDB.insertArchiveKnownAsteroids2DB('/bigdata3/projects/last/data/LAST.01.01.01/2026/07/01/', 'DryRun',true, 'MaxVisits',3);
    %          pipeline.last.insertDB.insertArchiveKnownAsteroids2DB(RootDir, 'DbName','last1', 'RemoteUser','')

    arguments
        RootDir                = '/mnt/marvin/LAST.01*/';
        Args.ProcDirTemplate   = '/proc/*';
        Args.Version           = 1;
        Args.ExcludeFolder     = '_re';
        Args.TableName         = 'src_asteroids';

        Args.Spec              = [];
        Args.AsteroidTemplate  = '*_sci_coadd_Asteroids.Known_1.mat';
        Args.CoaddTemplate     = '*_%03d_sci_coadd_Image_1.fits';
        Args.CoaddHDU          = 1;

        Args.DbHost            = 'euclid';
        Args.DbName            = 'last_test';
        Args.DbUser            = 'default';
        Args.DbPort            = 9000;
        Args.PassKey           = 'last';
        Args.AstroDBPassFile   = '~/.astropack/Passwords.yml';
        Args.ConnectorOpts     = struct('compression', db.mex.Compression.ZSTD);

        Args.StatusStamp       = "";
        Args.StampFile         = '.ingested';
        Args.RemoteUser        = 'euclid';
        Args.TransferStamp     = "transfered";
        Args.StampStatus logical = true;
        Args.DryRun logical    = false;
        Args.MaxVisits         = Inf;
        Args.Logger            = [];
    end

    if isempty(Args.Spec)
        Args.Spec = fullfile(fileparts(mfilename('fullpath')), 'config', 'src_asteroids_columns.csv');
    end
    if strlength(Args.StatusStamp) == 0
        Args.StatusStamp = "Injected into " + Args.DbName + "." + Args.TableName;
    end

    if isempty(Args.Logger)
        Args.Logger = pipeline.last.insertDB.util.ingestLogger;
    end
    Log  = @(Level, Fmt, varargin) pipeline.last.insertDB.util.ingestLog(Args.Logger, Level, ['insertArchiveKnownAsteroids2DB ' Fmt], varargin{:});
    TRun = tic;
    Log(LogLevel.Info, 'start on %s: RootDir %s, ProcDirTemplate %s; table %s in %s:%d/%s; spec %s; DryRun %d, StampStatus %d, MaxVisits %g', ...
        hostName, RootDir, Args.ProcDirTemplate, Args.TableName, Args.DbHost, Args.DbPort, Args.DbName, ...
        string(Args.Spec), Args.DryRun, Args.StampStatus, Args.MaxVisits);

    try
        % column specification
        [Spec, Info] = pipeline.last.insertDB.util.loadColumnSpec(Args.Spec, 'TableName',string(Args.TableName), ...
                                        'DbName',Args.DbName, 'Log',Log);
        % only these computed columns are known to this function
        checkComputed(Spec, ["id_coadd", "jd", "ingestion_time_jd"]);

        % connect to the DB
        if ~Args.DryRun
            Configuration.getSingleton().loadFile(Args.AstroDBPassFile); % tell the PM where to look for passwords
            PM  = PasswordsManager;
            Pwd = PM.search(Args.PassKey).Pass;
            DB  = db.mex.ClickHouseClient(Args.DbHost, Args.DbPort, Args.DbUser, Pwd, Args.ConnectorOpts);
            % full table name, not 'use': the mex reopens the connection after some
            % errors, and a reopened connection is on the default database
            Info.TableName = sprintf('%s.%s', Args.DbName, Info.TableName);
            Schema = DB.describe(Info.TableName);
            checkSchema(Spec, Schema, Info.TableName);
        end
    catch ME
        Log(LogLevel.Error, 'stopped before the first visit: %s%s', strtrim(ME.message), errWhere(ME));
        rethrow(ME)
    end

    % find all the visit directories according to the template
    D    = dir(fullfile(RootDir, Args.ProcDirTemplate));
    Dirs = D([D.isdir]);
    if ~isempty(Args.ExcludeFolder)
        Dirs = Dirs(~contains({Dirs.folder}, Args.ExcludeFolder));
    end
    [Dirs, Nother] = selectVersion(Dirs, Args.Version);
    Log(LogLevel.Info, '%d visit dirs (v%d); %d dirs of other reductions skipped', numel(Dirs), Args.Version, Nother);

    Result = struct('Dir',{}, 'Nrow',{}, 'NoFile',{}, 'NoCoadd',{}, 'Status',{}, 'Time',{}, 'Table',{});
    Ndone  = 0;
    Count  = struct('NoStatus',0, 'Already',0, 'NotTransferred',0);
    for Idir = 1:numel(Dirs)
        if Ndone >= Args.MaxVisits
            break
        end
        DataDir = fullfile(Dirs(Idir).folder, Dirs(Idir).name);

        % skip visits without .status, already injected, or still in transfer
        try
            StatusText = fileread(fullfile(DataDir, '.status'));
        catch
            Log(LogLevel.Warning, 'skipped %s: no .status', DataDir);
            Count.NoStatus = Count.NoStatus + 1;
            continue
        end
        if contains(readStamps(DataDir, Args.StampFile), Args.StatusStamp)
            Count.Already = Count.Already + 1;
            continue
        end
        if strlength(Args.TransferStamp) > 0 && ~contains(StatusText, Args.TransferStamp)
            Log(LogLevel.Verbose, 'skipped %s: transfer not finished (no "%s" in .status)', DataDir, Args.TransferStamp);
            Count.NotTransferred = Count.NotTransferred + 1;
            continue
        end

        Time = struct('Read',0, 'ReadCoadd',0, 'Convert',0, 'Insert',0, 'Stamp',0);
        R = struct('Dir',DataDir, 'Nrow',0, 'NoFile',false, 'NoCoadd',0, 'Status',"", 'Time',Time, 'Table',[]);
        try
            T0 = tic;
            [Cat, R.NoFile] = readAsteroids(DataDir, Args.AsteroidTemplate);
            R.Time.Read = toc(T0);
            R.Nrow = size(Cat.Catalog, 1);
            if R.Nrow > 0
                % the coadd headers of the crops with rows
                T0 = tic;
                Crop = cropColumn(Cat);
                [Crops, ~, Ind] = unique(Crop);
                [IDC, JDC] = coaddValues(DataDir, Crops, Args);
                R.Time.ReadCoadd = toc(T0);
                T0 = tic;
                TA = catalog2columns(Cat, Spec);
                TA = pipeline.last.insertDB.util.wrapRaUpix(TA);   % for old visits, issue #1564
                TA.id_coadd = IDC(Ind);
                TA.jd       = JDC(Ind);
                TA.ingestion_time_jd(:) = posixtime(datetime('now', 'TimeZone','UTC'))./86400 + 2440587.5;
                R.NoCoadd = sum(TA.id_coadd == 0);
                R.Time.Convert = toc(T0);
                if R.NoCoadd > 0
                    Log(LogLevel.Warning, '%s: %d of %d rows without a coadd header (id_coadd 0, jd NaN), crops %s', ...
                        DataDir, R.NoCoadd, R.Nrow, mat2str(Crops(IDC == 0)'));
                end
                checkFileID(Log, DataDir, Cat, TA.id_coadd);
            end
        catch ME
            Log(LogLevel.Warning, 'skipped %s: %s%s', DataDir, strtrim(ME.message), errWhere(ME));
            R.Status = "read error: " + strtrim(ME.message) + errWhere(ME);
            Result(end+1) = R; %#ok<AGROW>
            continue
        end

        Stamp = Args.StatusStamp;
        if R.Nrow == 0
            Stamp = Stamp + " (0 rows)";
        end
        if Args.DryRun
            if R.Nrow > 0
                R.Table = TA;
            end
            R.Status = "dry run";
        else
            % a DB or stamp error stops the run
            try
                if R.Nrow > 0
                    T0 = tic;
                    DB.insert(Info.TableName, dropEmptyText(TA), Schema);
                    R.Time.Insert = toc(T0);
                end
                if Args.StampStatus
                    T0 = tic;
                    appendStamp(DataDir, Args.StampFile, Stamp, Args.RemoteUser);
                    R.Time.Stamp = toc(T0);
                    Log(LogLevel.Verbose, 'stamped %s: %s', DataDir, Stamp);
                end
            catch ME
                Log(LogLevel.Error, 'stopped at %s: %s%s', DataDir, strtrim(ME.message), errWhere(ME));
                logSummary(Log, Result, Count, toc(TRun), Args.Logger);
                rethrow(ME)
            end
            R.Status = "injected";
        end
        NoFileText = '';
        if R.NoFile
            NoFileText = ' (no asteroids file)';
        end
        Log(LogLevel.Info, '%s %s: %d rows%s; read %.2f+%.2f s, convert %.2f s, insert %.2f s, stamp %.2f s', ...
            R.Status, DataDir, R.Nrow, NoFileText, R.Time.Read, R.Time.ReadCoadd, R.Time.Convert, R.Time.Insert, R.Time.Stamp);
        Result(end+1) = R; %#ok<AGROW>
        Ndone = Ndone + 1;
    end
    logSummary(Log, Result, Count, toc(TRun), Args.Logger);

    if ~Args.DryRun
        DB.delete;
    end
end

% internal functions

function logSummary(Log, Result, Count, Seconds, Logger)
    % Log the totals of the run, and send them to the ClickHouse log at once
    St = string({Result.Status});
    Ok = ismember(St, ["injected", "dry run"]);
    Log(LogLevel.Info, 'end: %d visits injected (%d of them without rows, %d without the file), %d dry run, %d skipped (read errors), %d without .status, %d transfer not finished, %d done before; %d rows (%d without a coadd header); %.1f s', ...
        sum(St == "injected"), sum(St == "injected" & [Result.Nrow] == 0), sum(St == "injected" & [Result.NoFile]), sum(St == "dry run"), ...
        sum(startsWith(St, "read error")), Count.NoStatus, Count.NotTransferred, Count.Already, ...
        sum([Result(Ok).Nrow]), sum([Result(Ok).NoCoadd]), Seconds);
    if ~isempty(Logger) && ~isempty(Logger.ChLog)
        Logger.ChLog.flush();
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

function checkSchema(Spec, Schema, TableName)
    % Error if the columns of the columns file differ from those of the DB table
    InDb   = string(Schema.name);
    Extra  = setdiff(Spec.Column, InDb);
    Absent = setdiff(InDb, Spec.Column);
    if ~isempty(Extra) || ~isempty(Absent)
        error('insertArchiveKnownAsteroids2DB:schema', 'Table %s does not match the columns file: not in table: %s; not in file: %s', ...
              TableName, strjoin(Extra, ', '), strjoin(Absent, ', '));
    end
end

function checkComputed(Spec, Known)
    % Error if the columns file asks for a computed column this function does not compute
    Computed = Spec.Column(Spec.Kind == "computed");
    Unknown  = setdiff(Computed, Known);
    if ~isempty(Unknown)
        error('insertArchiveKnownAsteroids2DB:computed', 'No rule to compute column(s): %s', strjoin(Unknown, ', '));
    end
end

function [Cat, NoFile] = readAsteroids(DataDir, Template)
    % The catalogue of known asteroids of a visit (an empty AstroCatalog if there is no file)
    List   = dir(fullfile(DataDir, Template));
    NoFile = isempty(List);
    if NoFile
        Cat = AstroCatalog;
        return
    end
    if numel(List) > 1
        error('insertArchiveKnownAsteroids2DB:files', '%d files match %s', numel(List), Template);
    end
    S = load(fullfile(DataDir, List.name));
    F = fieldnames(S);
    if numel(F) ~= 1 || ~isa(S.(F{1}), 'AstroImage')
        error('insertArchiveKnownAsteroids2DB:content', '%s does not hold one AstroImage', List.name);
    end
    Cat = S.(F{1}).CatData;
end

function Crop = cropColumn(Cat)
    % CROPID of every row
    Ic = find(strcmpi(Cat.ColNames, 'CROPID'), 1);
    if isempty(Ic)
        error('insertArchiveKnownAsteroids2DB:noCrop', 'no CROPID column');
    end
    Crop = columnValues(Cat.Catalog, Ic);
end

function [IDC, JDC] = coaddValues(DataDir, Crops, Args)
    % ID_COADD (exact, from the header text) and MIDJD of the coadd image of every crop (0 / NaN if missing)
    Nc  = numel(Crops);
    IDC = zeros(Nc, 1, 'uint64');
    JDC = nan(Nc, 1);
    for Ic = 1:Nc
        List = dir(fullfile(DataDir, sprintf(Args.CoaddTemplate, Crops(Ic))));
        if numel(List) ~= 1
            continue
        end
        H = AstroHeader(fullfile(DataDir, List.name), Args.CoaddHDU);
        if numValue(keyValue(H, 'CROPID')) ~= Crops(Ic)
            error('insertArchiveKnownAsteroids2DB:cropid', '%s has CROPID %g, not %d', List.name, numValue(keyValue(H, 'CROPID')), Crops(Ic));
        end
        IDC(Ic) = idValue(keyValue(H, 'ID_COADD'));
        JDC(Ic) = numValue(keyValue(H, 'MIDJD'));
    end
end

function checkFileID(Log, DataDir, Cat, ID)
    % Warn if the (rounded) ID_COADD column of the file is far from the header value:
    % then the row and the coadd image do not belong together
    Ic = find(strcmpi(Cat.ColNames, 'ID_COADD'), 1);
    if isempty(Ic)
        return
    end
    FileID = columnValues(Cat.Catalog, Ic);
    Bad = ID > 0 & abs(double(ID) - FileID) > 4096;   % a double near 2e18 is rounded by up to 256
    if any(Bad)
        Log(LogLevel.Warning, '%s: %d rows whose file ID_COADD differs from the coadd header by more than 4096', DataDir, sum(Bad));
    end
end

function T = catalog2columns(Cat, Spec)
    % The catalogue as a struct of column arrays, as selected and typed in Spec
    Nrow  = size(Cat.Catalog, 1);
    IsCat = find(Spec.Kind == "catalog")';
    T     = struct();
    for Icol = 1:height(Spec)
        T.(Spec.Column(Icol)) = emptyColumn(Spec.Type(Icol), Nrow);
    end
    [Found, Ind] = ismember(lower(Spec.Keyword(IsCat)), lower(string(Cat.ColNames)));
    if ~all(Found)
        error('insertArchiveKnownAsteroids2DB:columns', 'columns not in the file: %s', strjoin(Spec.Keyword(IsCat(~Found)), ', '));
    end
    for Ik = 1:numel(IsCat)
        Icol = IsCat(Ik);
        T.(Spec.Column(Icol)) = castColumn(columnValues(Cat.Catalog, Ind(Ik)), Spec.Type(Icol));
    end
end

function V = columnValues(Data, Ic)
    % Column Ic of a catalogue (table or matrix); text stays text
    if istable(Data)
        V = Data{:, Ic};
    else
        V = Data(:, Ic);
    end
end

function T = dropEmptyText(T)
    % Leave out the text columns that are empty in every row: the DB fills them
    % with the column default (''), and the ClickHouse mex cannot insert a column
    % of only empty char cells (it takes it for an array column)
    F = fieldnames(T);
    for I = 1:numel(F)
        if iscell(T.(F{I})) && all(cellfun(@isempty, T.(F{I})))
            T = rmfield(T, F{I});
        end
    end
end

function Col = emptyColumn(Type, N)
    % Column of N default values with the MATLAB class of the ClickHouse type
    switch char(Type)
        case 'String'
            Col = repmat({''}, N, 1);
        case 'Float64'
            Col = nan(N, 1);
        case 'Float32'
            Col = nan(N, 1, 'single');
        case {'UInt8','UInt16','UInt32','UInt64','Int8','Int16','Int32','Int64'}
            Col = zeros(N, 1, lower(char(Type)));
        otherwise
            error('insertArchiveKnownAsteroids2DB:type', 'Unsupported column type %s', Type);
    end
end

function V = castColumn(V, Type)
    % Catalogue values -> MATLAB class of the ClickHouse type (NaN -> 0 for integer
    % types; complex -> NaN, which the ClickHouse mex cannot insert)
    if strcmp(Type, "String")
        V = cellstr(fillmissing(string(V), 'constant', ""));
        return
    end
    V = double(V);
    if ~isreal(V)
        Cplx = imag(V) ~= 0;
        V = real(V);
        V(Cplx) = NaN;
    end
    switch char(Type)
        case 'Float64'
        case 'Float32'
            V = single(V);
        otherwise
            V(isnan(V)) = 0;
            V = cast(round(V), lower(char(Type)));   % cast saturates at the type limits
    end
end

function V = numValue(Val)
    % Header value -> double (NaN if blank, not a number, or complex)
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
    if ~isreal(V)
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
            error('insertArchiveKnownAsteroids2DB:status', 'Rows inserted but not stamped in %s/%s', DataDir, StampFile);
        end
        fprintf(FID, '%s\n', Line);
        fclose(FID);
    else
        Cmd = sprintf('su - %s -c "echo ''%s'' >> %s/%s"', RemoteUser, Line, DataDir, StampFile);
        [Status, Out] = system(Cmd);
        if Status ~= 0
            % stop: with MergeTree an unstamped visit would be inserted again by the next run
            error('insertArchiveKnownAsteroids2DB:status', 'Rows inserted but not stamped in %s/%s: %s', DataDir, StampFile, Out);
        end
    end
end
