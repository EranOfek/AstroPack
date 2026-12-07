function [AFN, AllPaths, AllFiles] = table2path(T, Args)
    % Given table with entries from last_visits DB table, prep full path + file nemaes to images.
    % Input  : - A matlab table which is the output of a query on the
    %            last.last_visits DB table.
    %            A table of the v1 tables in the last1 DB (e.g.
    %            last1.image_visit, with the columns 'filename', 'diryear',
    %            'dirmon', 'dirday', 'projname' and 'subdir') gives the paths
    %            <BasePath>/<projname>/<yyyy>/<mm>/<dd>/<LevelDir>/<subdir>
    %            and file names parsed from 'filename' (v1 file names carry
    %            the mid time, not jd_start).
    %          * ...,key,val,... 
    %            'BasePath' - BasePath for arcive data. For a v1 table
    %                   (see below) a string array of base paths, searched in
    %                   order: the first one holding the visit directory is used.
    %                   If empty, '/lastdata' for the old tables and
    %                   'DefBasePathV1' for v1 tables. Default is [].
    %            'DefBasePathV1' - Base paths of v1 tables.
    %                   Default is ["/bigdata3/projects/last/data",
    %                   "/bigdata2/projects/last/data", "/bigdata/projects/last/data"].
    %            'LevelDir' - Level directory of a v1 visit. Default is 'proc'.
    %            'DefCounter' - Counter value. Default is 0.
    %            'DefType' - Type. Default is 'sci'.
    %            'DefLevel' - Level. Default is 'coadd'.
    %            'DefProduct' - Product. Default is 'Image'.
    %
    %            See code for additional arguments.
    %
    % Output : - AstroFileName object with the requested entries.
    %          - A string arry of file path for each entry in table.
    %          - A string arry of file name for each entry in table.
    %          
    % Author : Eran Ofek (2024 Dec) 
    % Example: [A, P,F]=pipeline.last.queryDB.table2path(T);
    %          T = pipeline.last.queryDB.searchVisitsByCoo(271.876044,45.859052,'QueryMethod','radec','TableName',"last1.image_visit");
    %          [A, P] = pipeline.last.queryDB.table2path(T{1});

    arguments
        T
        Args.BasePath          = [];
        Args.DefBasePathOld    = '/lastdata';
        Args.DefBasePathV1     = ["/bigdata3/projects/last/data", "/bigdata2/projects/last/data", "/bigdata/projects/last/data"];
        Args.LevelDir          = 'proc';
        Args.ColFileName       = 'filename';
        Args.ColProjName       = 'projname';
        Args.ColDirYear        = 'diryear';
        Args.ColDirMonth       = 'dirmon';
        Args.ColDirDay         = 'dirday';

        Args.DefCounter        = 0;
        Args.DefType           = 'sci';
        Args.DefLevel          = 'coadd';
        Args.DefProduct        = 'Image';

        Args.ProjName          = 'LAST';
        Args.ColNode           = 'nodenumb';
        Args.ColMount          = 'mountnum';
        Args.ColCam            = 'camnum';
        Args.ColJD             = 'jd_start';
        Args.ColFilter         = 'filter';
        Args.ColFieldID        = 'fieldid';
        Args.ColCCDID          = 'ccdid';
        Args.ColCropID         = 'cropid';
        Args.ColSubDir         = 'subdir';
        
        Args.DefaultFilter     = 'clear';
        Args.DefaultCCDID      = 1;
    end

    if tools.table.isColumn(T, Args.ColFileName) && tools.table.isColumn(T, Args.ColDirYear)
        % v1 table: names from the file name, paths from the night directory
        if isempty(Args.BasePath)
            Args.BasePath = Args.DefBasePathV1;
        end
        AFN = AstroFileName(string(T.(Args.ColFileName)));
        AFN.Type     = Args.DefType;
        AFN.Level    = Args.DefLevel;
        AFN.Product  = Args.DefProduct;

        RelPath  = fullfile(string(T.(Args.ColProjName)), ...
                            compose("%04d", double(T.(Args.ColDirYear))), ...
                            compose("%02d", double(T.(Args.ColDirMonth))), ...
                            compose("%02d", double(T.(Args.ColDirDay))), ...
                            string(Args.LevelDir), string(T.(Args.ColSubDir)));
        BasePath = string(Args.BasePath);
        AllPaths = fullfile(BasePath(1), RelPath);
        Found    = isfolder(AllPaths);
        for Ibase=2:1:numel(BasePath)
            Missing = find(~Found);
            if isempty(Missing)
                break;
            end
            Cand            = fullfile(BasePath(Ibase), RelPath(Missing));
            IsF             = isfolder(Cand);
            AllPaths(Missing(IsF)) = Cand(IsF);
            Found(Missing(IsF))    = true;
        end
        if nargout>2
            AllFiles = string(AFN.genFile([]));
        end
        return;
    end

    if isempty(Args.BasePath)
        Args.BasePath = Args.DefBasePathOld;
    end

    AFN = AstroFileName;
    AFN.ProjName = {Args.ProjName, T.(Args.ColNode), T.(Args.ColMount), T.(Args.ColCam)};

    AFN.JD       = T.(Args.ColJD);
    AFN.julday2time;
    if tools.table.isColumn(T, Args.ColFilter)
        AFN.Filter   = T.(Args.ColFilter);
    else
        AFN.Filter   = Args.DefaultFilter;
    end
    AFN.Counter  = Args.DefCounter;
    AFN.FieldID  = T.(Args.ColFieldID);
    if tools.table.isColumn(T, Args.ColCCDID)
        AFN.CCDID    = T.(Args.ColCCDID);
    else
        AFN.CCDID    = Args.DefaultCCDID;
    end
    AFN.CropID   = T.(Args.ColCropID);
    AFN.SubDir   = T.(Args.ColSubDir);

    AFN.Type     = Args.DefType;
    AFN.Level    = Args.DefLevel;
    AFN.Product  = Args.DefProduct;
    AFN.BasePath = string(Args.BasePath);

    if nargout>1
        AllPaths      = AFN.genPath([],'AddSubDir',true);
        AllFiles      = AFN.genFile([]);
    end

end
