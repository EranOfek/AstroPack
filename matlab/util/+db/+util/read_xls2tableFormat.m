function [Result] = read_xls2tableFormat(FileName, Args)
    % Read xls file containing DB table definitions and prepare structre
    %   which is the input for: imProc.db.insertImages
    % Input  : - xls file name to read, or the csv file of one of its sheets
    %            (written by db.util.xlsx2csv). If an xls file is not found
    %            but <name>.<Sheet>.csv is, the csv file is read, with a
    %            warning, as it may be older than the xls.
    %            Default is 'Design-Database-Pipeline-ClickHouse.xlsx'.
    %          * ...,key,val,...
    %            See code for options.
    % Output : - A structure array with the information regarding the
    %            columns in the table.
    % Author : Eran Ofek (2024 Oct)
    % Example: R=db.util.read_xls2tableFormat

    arguments
        FileName                = 'Design-Database-Pipeline-ClickHouse.xlsx';
        Args.Sheet              = 'Images';
        Args.VariableNamesRange = 'A3';

        Args.TableName          = 'visit_images';
        Args.TableColName       = 'column_name';
        Args.HeadColName        = 'header_col_name';
        Args.TypeColName        = 'Type';
        Args.FunColName         = 'Fun';

        Args.Convert2Upper logical = true;   % convert ColName and ColNameOut to upper case.

    end

    FileName = resolveDesignFile(char(FileName), char(Args.Sheet));
    if endsWith(FileName, '.csv', 'IgnoreCase',true)
        TT = readDesignCsv(FileName, char(Args.Sheet));
    else
        TT = readtable(FileName,'Sheet',Args.Sheet,'VariableNamesRange',Args.VariableNamesRange);
    end

    FlagUse = flagColumn(TT.(Args.TableName), Args.TableName);
    % MATLAB implementation: the MEX of isempty_cell is not compiled for all systems
    FlagUse = FlagUse & ~tools.cell.isempty_cell(TT.(Args.HeadColName), false);

    TT      = TT(FlagUse,:);

    [UnCol,Iunique] = unique(TT.(Args.HeadColName), 'stable');
    Nun = numel(Iunique);
    Result = struct('ColName',cell(Nun,1), 'ColNameOut',cell(Nun,1), 'ColFun',cell(Nun,1));
    for Iun=1:1:Nun
        IU = Iunique(Iun);
        Imulti = find(strcmp(UnCol(Iun), TT.(Args.HeadColName)));

        if Args.Convert2Upper
            Result(Iun).ColName    = upper(UnCol{Iun});
            Result(Iun).ColNameOut = upper(string(TT.(Args.TableColName)(Imulti)));
        else
            Result(Iun).ColName    = UnCol{Iun};
            Result(Iun).ColNameOut = string(TT.(Args.TableColName)(Imulti));
        end

        if isempty(TT.(Args.FunColName){Imulti(1)})
            Result(Iun).ColFun = [];
        else
            Result(Iun).ColFun     = str2func(TT.(Args.FunColName){Imulti(1)});
        end

        % if numel(Imulti)>1
        %     Iun
        %     UnCol(Iun)
        %     TT.(Args.TableColName)(Imulti)
        % end
    end



end

% internal functions

function File = resolveDesignFile(File, Sheet)
    % The file to read: FileName, or the csv of the sheet if there is no such xls
    [Dir, Base, Ext] = fileparts(File);
    if strcmpi(Ext, '.csv') || isOnDisk(File)
        return
    end
    Csv = fullfile(Dir, sprintf('%s.%s.csv', Base, Sheet));
    if isOnDisk(Csv)
        warning('read_xls2tableFormat:csvFallback', '%s not found; reading %s instead', File, Csv);
        File = Csv;
    end
end

function Flag = isOnDisk(File)
    % True for a file given by its path, or found on the MATLAB path
    Flag = isfile(File) || ~isempty(which(File));
end

function TT = readDesignCsv(File, Sheet)
    % Read a csv of db.util.xlsx2csv: '#' comment lines, a header line, and the
    % rows. All the columns are read as text.
    if ~isfile(File)
        File = which(File);
    end
    Lines = readlines(File, 'Encoding','UTF-8');
    Nhead = find(~startsWith(Lines, "#"), 1) - 1;
    Found = regexp(cellstr(Lines(1:Nhead)), '^#\s*Sheet\s*=\s*(.*?)\s*$', 'tokens', 'once');
    Found = Found(~cellfun(@isempty, Found));
    if isempty(Found) || ~strcmpi(Found{1}{1}, Sheet)
        error('read_xls2tableFormat:csvSheet', 'CSV %s has no comment line "# Sheet = %s"', File, Sheet);
    end

    Names = cellstr(erase(split(Lines(Nhead+1), ","), """"))';
    Opts  = delimitedTextImportOptions('NumVariables',numel(Names), 'Delimiter',',', 'Encoding','UTF-8', ...
                'DataLines',[Nhead+2, Inf], 'VariableNames',Names, 'VariableTypes',repmat({'char'}, 1, numel(Names)), ...
                'ExtraColumnsRule','error', 'EmptyLineRule','read');
    Opts  = setvaropts(Opts, Names, 'WhitespaceRule','preserve');
    TT    = readtable(File, Opts);
end

function Flag = flagColumn(Col, Name)
    % The use flags of a table column: true for a number different from 0
    if isnumeric(Col) || islogical(Col)
        Col = double(Col);
    else
        Text = strtrim(string(Col));
        Text(ismissing(Text)) = "";
        Col  = str2double(Text);
        Bad  = isnan(Col) & Text ~= "" & ~strcmpi(Text, "NaN");
        if any(Bad)
            error('read_xls2tableFormat:flag', 'Column %s has values that are not numbers: %s', ...
                  Name, strjoin(unique(Text(Bad)), ', '));
        end
    end
    Col(isnan(Col)) = 0;
    Flag = Col ~= 0;
end
