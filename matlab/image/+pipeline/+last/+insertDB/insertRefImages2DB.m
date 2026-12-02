function [T, Info] = insertRefImages2DB(Input, Args)
    % Insert the headers of reference images into the reference image table (image_ref, discussion #1500)
    %     One row per reference image. The columns are those of the frozen discussion
    %     text (sql/image_ref_1500.md), checked against the DB table before the insert;
    %     the header values are converted as for image_visit
    %     (pipeline.last.insertDB.util.headers2columns). Computed columns:
    %     refset (argument), telescope and grid_offset (grid table row REFID) and
    %     ingestion_time_jd. For references built before issue #1499, the corners
    %     RA1-RA4/DEC1-DEC4 and the UPIX_PAR/UPIX_LOW/UPIX_HIG IDs missing from the
    %     header are taken from the grid table as well.
    %     Used by pipeline.last.reference.buildRefImages ('Write2DB') and for
    %     references read from disk.
    % Input  : - Reference images: an AstroImage array, an AstroHeader array, file
    %            name(s) (wildcards allowed), or a folder searched recursively for
    %            'FileTemplate'.
    %          * ...,key,val,...
    %            'RefSet'       - Name of the reference set (e.g., 'pII-test-2026-11'). Mandatory.
    %            'Spec'         - Column source: a discussion text or columns file (see
    %                             pipeline.last.insertDB.util.loadColumnSpec), or an already
    %                             loaded specification table. If empty, sql/image_ref_1500.md.
    %                             Default is [].
    %            'TableName'    - Table name. Default is "image_ref".
    %            'DbName'       - Database name. Default is 'last1'.
    %            'DB'           - An open db.mex.ClickHouseClient with write access. If empty,
    %                             connect with 'DbHost', 'DbPort', 'DbUser', 'PassToken'.
    %                             Default is [].
    %            'DbHost'       - Default is '10.150.28.18'.
    %            'DbPort'       - Default is 9000.
    %            'DbUser'       - Default is 'default'.
    %            'PassToken'    - PasswordsManager token of 'DbUser'. Default is 'LASTDB_Root'.
    %            'RefTable'     - The reference grid table (see buildRefGrid). If empty, load
    %                             'RefTableName'. Default is [].
    %            'RefTableName' - File of the reference grid table; '' for no grid (e.g. ad hoc
    %                             sky points): telescope and grid_offset are then 0.
    %                             Default is 'LAST_RefIm_Grid_v3.mat'.
    %            'FileTemplate' - File name template for a folder input. Default is '*_ref_Image_1.fits'.
    %            'HDU'          - Header HDU of the files. Default is 1.
    %            'DryRun'       - If true, build the rows but do not insert them. Default is false.
    % Output : - Structure of the inserted columns, one element per reference image in each.
    %          - Structure: .Nrow, .TableName (with the DB name), .Ngrid (rows found in the
    %            grid table), .Ncorner and .Nupix (rows whose corners or UPIX IDs came from
    %            the grid table).
    % Author : A.M. Krassilchtchikov (2026 Dec)
    % Example: [T, Info] = pipeline.last.insertDB.insertRefImages2DB('/Data/refs_pII/out/239232', 'RefSet','test', 'DryRun',true);
    %          pipeline.last.insertDB.insertRefImages2DB(RefImage, 'RefSet','pII-test-2026-11', 'RefTable',RefGrid);

    arguments
        Input
        Args.RefSet (1,1) string {mustBeNonzeroLengthText}
        Args.Spec          = [];
        Args.TableName     = "image_ref";
        Args.DbName        = 'last1';
        Args.DB            = [];
        Args.DbHost        = '10.150.28.18';
        Args.DbPort        = 9000;
        Args.DbUser        = 'default';
        Args.PassToken     = 'LASTDB_Root';
        Args.RefTable      = [];
        Args.RefTableName  = 'LAST_RefIm_Grid_v3.mat';
        Args.FileTemplate  = '*_ref_Image_1.fits';
        Args.HDU           = 1;
        Args.DryRun logical = false;
    end

    % column specification
    if istable(Args.Spec)
        Spec = Args.Spec;
    else
        if isempty(Args.Spec)
            Args.Spec = fullfile(fileparts(mfilename('fullpath')), 'sql', 'image_ref_1500.md');
        end
        Spec = pipeline.last.insertDB.util.loadColumnSpec(Args.Spec, 'TableName',Args.TableName, 'DbName',Args.DbName);
    end
    checkComputed(Spec, ["refset", "telescope", "grid_offset", "ingestion_time_jd"]);

    % headers -> columns
    H = readInput(Input, Args.FileTemplate, Args.HDU);
    T = pipeline.last.insertDB.util.headers2columns(H, Spec);
    Nrow = numel(H);
    T.refset            = repmat({char(Args.RefSet)}, Nrow, 1);
    T.ingestion_time_jd = repmat(posixtime(datetime('now', 'TimeZone','UTC'))./86400 + 2440587.5, Nrow, 1);

    % the columns from the grid table
    Info = struct('Nrow',Nrow, 'TableName',sprintf('%s.%s', Args.DbName, Args.TableName), 'Ngrid',0, 'Ncorner',0, 'Nupix',0);
    Grid = Args.RefTable;
    if isempty(Grid) && strlength(Args.RefTableName) > 0 && any(T.refid > 0)
        Grid = io.files.load2(Args.RefTableName);
        if isstruct(Grid) && isfield(Grid, 'LAST_RefIm_Grid')
            Grid = Grid.LAST_RefIm_Grid;   % a file saved by buildRefGrid holds the sub-image grid too
        end
    end
    if ~isempty(Grid)
        [T, Info] = gridColumns(T, Grid, Info);
    end

    if Args.DryRun
        return
    end

    % insert: full table name, not 'use' (the mex may reopen the connection on the default database)
    if isempty(Args.DB)
        PM = PasswordsManager;
        DB = db.mex.ClickHouseClient(Args.DbHost, Args.DbPort, Args.DbUser, PM.search(Args.PassToken).Pass);
    else
        DB = Args.DB;
    end
    Schema = DB.describe(Info.TableName);
    checkSchema(Spec, Schema, Info.TableName);
    DB.insert(Info.TableName, pipeline.last.insertDB.util.dropEmptyText(T), Schema);
end

% internal functions

function H = readInput(Input, FileTemplate, HDU)
    % Headers of the reference images given as images, headers, files or a folder
    if isa(Input, 'AstroImage')
        H = [Input.HeaderData];
    elseif isa(Input, 'AstroHeader')
        H = Input;
    else
        Input = string(Input);
        if isscalar(Input) && isfolder(Input)
            List = dir(fullfile(Input, '**', FileTemplate));
        else
            List = [];
            for I = 1:numel(Input)
                List = [List; dir(Input(I))]; %#ok<AGROW>
            end
        end
        if isempty(List)
            error('insertRefImages2DB:noFiles', 'No reference image files found');
        end
        H = AstroHeader(fullfile({List.folder}, {List.name}), HDU);
    end
end

function [T, Info] = gridColumns(T, Grid, Info)
    % telescope and grid_offset from the grid row REFID; corners and UPIX IDs
    % missing from the header (references built before issue #1499) as well
    [Found, Ig] = ismember(double(T.refid), Grid.REFID);
    Found = Found & T.refid > 0;
    Ig    = Ig(Found);
    Info.Ngrid = sum(Found);
    T.telescope(Found)   = Grid.telescope(Ig);
    T.grid_offset(Found) = Grid.offset(Ig);
    Corner = ["ra1","dec1","ra2","dec2","ra3","dec3","ra4","dec4"];
    GridCorner = ["RA1","Dec1","RA2","Dec2","RA3","Dec3","RA4","Dec4"];
    Miss = Found & all(isnan(cell2mat(cellfun(@(C) T.(C), cellstr(Corner), 'UniformOutput',false))), 2);
    for Ic = 1:numel(Corner)
        T.(Corner(Ic))(Miss) = Grid.(GridCorner(Ic))(Ig(Miss(Found)));
    end
    Info.Ncorner = sum(Miss);
    Upix = ["upix_par","upix_low","upix_hig"];
    Miss = Found & T.upix_par == 0 & T.upix_low == 0 & T.upix_hig == 0;
    for Iu = 1:numel(Upix)
        T.(Upix(Iu))(Miss) = Grid.(upper(Upix(Iu)))(Ig(Miss(Found)));
    end
    Info.Nupix = sum(Miss);
end

function checkSchema(Spec, Schema, TableName)
    % Error if the columns of the discussion text differ from those of the DB table
    InDb   = string(Schema.name);
    Extra  = setdiff(Spec.Column, InDb);
    Absent = setdiff(InDb, Spec.Column);
    if ~isempty(Extra) || ~isempty(Absent)
        error('insertRefImages2DB:schema', 'Table %s does not match the discussion: not in table: %s; not in discussion: %s', ...
              TableName, strjoin(Extra, ', '), strjoin(Absent, ', '));
    end
end

function checkComputed(Spec, Known)
    % Error if the discussion asks for a computed column this function does not compute
    Computed = Spec.Column(Spec.Kind == "computed");
    Unknown  = setdiff(Computed, Known);
    if ~isempty(Unknown)
        error('insertRefImages2DB:computed', 'No rule to compute column(s): %s', strjoin(Unknown, ', '));
    end
end
