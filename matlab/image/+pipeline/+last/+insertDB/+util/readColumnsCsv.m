function [Spec, Info] = readColumnsCsv(CsvFile, TableName)
    % Read the column specification of one table from a columns csv file
    %     The columns file is the frozen, on-disk form of a table-design
    %     discussion, written by pipeline.last.insertDB.util.discussion2csv. It has
    %     '#' comment lines (provenance), then the header line
    %     Table,Column,Keyword,Type,Default,Kind,SecPart and one line per column.
    %     A value with a comma or a double quote is in double quotes (a double
    %     quote inside it is doubled), e.g. "DateTime64(3,'UTC')".
    %     The file is checked strictly: a damaged or hand-edited file is an
    %     error, not a silently different table.
    % Input  : - Columns csv file name.
    %          - Table name, e.g. "src_visit".
    % Output : - Column specification table, as of pipeline.last.insertDB.util.discussion2sql:
    %            Column, Keyword, Type, Default, Kind, SecPart.
    %          - Structure with .TableName, .File and .Header (the comment lines).
    % Author : A.M. Krassilchtchikov (2026 Nov)
    % Example: F = fullfile(fileparts(which('pipeline.last.insertDB.insertArchiveSourceCatalogs2DB')), 'config', 'src_tables_columns.csv');
    %          Spec = pipeline.last.insertDB.util.readColumnsCsv(F, "src_visit");

    arguments
        CsvFile   (1,1) string
        TableName (1,1) string
    end

    Names = ["Table", "Column", "Keyword", "Type", "Default", "Kind", "SecPart"];
    if ~isfile(CsvFile)
        error('readColumnsCsv:noFile', 'Columns file %s not found; create it with pipeline.last.insertDB.util.discussion2csv', CsvFile);
    end
    Lines = readlines(CsvFile, 'Encoding','UTF-8');
    Lines = Lines(strlength(strtrim(Lines)) > 0);
    IsComment = startsWith(Lines, "#");
    Header = Lines(IsComment);
    Lines  = Lines(~IsComment);
    if isempty(Lines) || strtrim(Lines(1)) ~= strjoin(Names, ",")
        error('readColumnsCsv:header', '%s: the first line after the comments must be %s', CsvFile, strjoin(Names, ","));
    end
    Lines = Lines(2:end);

    Cells = strings(numel(Lines), numel(Names));
    for Il = 1:numel(Lines)
        Fields = splitFields(Lines(Il));
        if numel(Fields) ~= numel(Names)
            error('readColumnsCsv:row', '%s: not %d well formed fields in the line: %s', CsvFile, numel(Names), Lines(Il));
        end
        Cells(Il,:) = Fields;
    end

    Keep = Cells(:,1) == TableName;
    if ~any(Keep)
        error('readColumnsCsv:noTable', '%s has no rows of table %s', CsvFile, TableName);
    end
    Cells = Cells(Keep, :);

    Column  = Cells(:,2);
    Keyword = Cells(:,3);
    Type    = Cells(:,4);
    Default = Cells(:,5);
    Kind    = Cells(:,6);
    SecPart = str2double(Cells(:,7));

    badRows(CsvFile, Column, cellfun(@isempty, regexp(cellstr(Column), '^\w+$', 'once')), 'bad column name');
    TypePattern = '^(Float(32|64)|U?Int(8|16|32|64)|String|LowCardinality\(String\)|DateTime64\(3,''UTC''\))$';
    badRows(CsvFile, Column, cellfun(@isempty, regexp(cellstr(Type), TypePattern, 'once')), 'unsupported type');
    badRows(CsvFile, Column, ~ismember(Kind, ["header", "sec4", "catalog", "computed"]), 'unknown kind');
    badRows(CsvFile, Column, Kind ~= "computed" & Keyword == "", 'no keyword');
    badRows(CsvFile, Column, ~ismember(SecPart, 0:4), 'SecPart must be 0..4');
    if numel(unique(Column)) < numel(Column)
        error('readColumnsCsv:dupColumn', '%s: duplicate column names in table %s', CsvFile, TableName);
    end

    Spec = table(Column, Keyword, Type, Default, Kind, SecPart);
    Info = struct('TableName', char(TableName), 'File', CsvFile, 'Header', Header);
end

function Fields = splitFields(Line)
    % The values of one csv line; [] if its quoting is wrong
    if ~contains(Line, """")
        Fields = reshape(split(Line, ","), 1, []);
        return
    end
    % a field is either quoted, with inner quotes doubled, or free of quotes
    Tok = regexp([',' char(Line)], ',("(?:[^"]|"")*"|[^,"]*)(?=,|$)', 'tokens');
    Tok = cellfun(@(C) C{1}, Tok, 'UniformOutput',false);
    if ~strcmp(strjoin(Tok, ','), char(Line))
        Fields = [];
        return
    end
    Fields = string(Tok);
    Quoted = startsWith(Fields, """");
    Fields(Quoted) = replace(extractBetween(Fields(Quoted), 2, strlength(Fields(Quoted))-1), """""", """");
end

function badRows(CsvFile, Column, Bad, What)
    if any(Bad)
        error('readColumnsCsv:value', '%s: %s in column(s): %s', CsvFile, What, strjoin(Column(Bad), ', '));
    end
end
