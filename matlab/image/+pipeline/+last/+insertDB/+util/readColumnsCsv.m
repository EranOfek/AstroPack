function [Spec, Info] = readColumnsCsv(CsvFile, TableName)
    % Read the column specification of one table from a columns csv file
    %     The columns file is the frozen, on-disk form of a table-design
    %     discussion, written by pipeline.last.insertDB.util.discussion2csv. It has
    %     '#' comment lines (provenance), then the header line
    %     Table,Column,Keyword,Type,Default,Kind,SecPart and one line per column.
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

    % the writer allows no commas or double quotes inside a field
    Ncell = count(Lines, ",") + 1;
    if any(Ncell ~= numel(Names)) || any(contains(Lines, '"'))
        error('readColumnsCsv:row', '%s: every line must have %d fields and no double quotes', CsvFile, numel(Names));
    end
    if isempty(Lines)
        Cells = strings(0, numel(Names));
    else
        Cells = reshape(split(Lines, ",", 2), numel(Lines), numel(Names));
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
    badRows(CsvFile, Column, cellfun(@isempty, regexp(cellstr(Type), '^(Float(32|64)|U?Int(8|16|32|64))$', 'once')), 'unsupported type');
    badRows(CsvFile, Column, ~ismember(Kind, ["header", "sec4", "catalog", "computed"]), 'unknown kind');
    badRows(CsvFile, Column, Kind ~= "computed" & Keyword == "", 'no keyword');
    badRows(CsvFile, Column, ~ismember(SecPart, 0:4), 'SecPart must be 0..4');
    if numel(unique(Column)) < numel(Column)
        error('readColumnsCsv:dupColumn', '%s: duplicate column names in table %s', CsvFile, TableName);
    end

    Spec = table(Column, Keyword, Type, Default, Kind, SecPart);
    Info = struct('TableName', char(TableName), 'File', CsvFile, 'Header', Header);
end

function badRows(CsvFile, Column, Bad, What)
    if any(Bad)
        error('readColumnsCsv:value', '%s: %s in column(s): %s', CsvFile, What, strjoin(Column(Bad), ', '));
    end
end
