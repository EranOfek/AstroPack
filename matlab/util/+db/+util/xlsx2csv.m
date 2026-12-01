function OutFiles = xlsx2csv(XlsxFile, Args)
    % Export sheets of the DB design xls file to csv files
    %   Each sheet is read as db.util.read_xls2tableFormat reads it (same
    %   header row, same column names; repeated names get a suffix _1), and
    %   written to <name>.<Sheet>.csv: '#' comment lines (source, sheet, date),
    %   a header line and the rows; empty cells are empty fields.
    %   db.util.read_xls2tableFormat reads these csv files.
    % Input  : - xls file name.
    %          * ...,key,val,...
    %            'Sheets'             - Default is {'Sources', 'Images'}.
    %            'VariableNamesRange' - Cell of the first column name. Default is 'A3'.
    %            'OutDir'             - Output folder. If empty, that of the xls
    %                                   file. Default is ''.
    %            'Overwrite'          - Replace existing files. Default is false.
    % Output : - Cell array of the files written.
    % Example: db.util.xlsx2csv('Design-Database-Pipeline-ClickHouse.xlsx', 'OutDir',pwd)

    arguments
        XlsxFile
        Args.Sheets                    = {'Sources', 'Images'};
        Args.VariableNamesRange        = 'A3';
        Args.OutDir                    = '';
        Args.Overwrite (1,1) logical   = false;
    end

    XlsxFile = char(XlsxFile);
    [Dir, Base, ~] = fileparts(XlsxFile);
    OutDir = char(Args.OutDir);
    if isempty(OutDir)
        OutDir = Dir;
    elseif ~isfolder(OutDir)
        mkdir(OutDir);
    end
    Sheets   = cellstr(Args.Sheets);
    OutFiles = cell(numel(Sheets), 1);
    for Is = 1:numel(Sheets)
        OutFiles{Is} = fullfile(OutDir, sprintf('%s.%s.csv', Base, Sheets{Is}));
        if isfile(OutFiles{Is}) && ~Args.Overwrite
            error('xlsx2csv:exists', '%s exists; use ''Overwrite'',true to replace it', OutFiles{Is});
        end
    end

    % the long column headers of the sheet become valid names: expected, not a warning
    WarnState = warning('off', 'MATLAB:table:ModifiedAndSavedVarnames');
    Restore   = onCleanup(@() warning(WarnState));
    for Is = 1:numel(Sheets)
        TT = readtable(XlsxFile, 'Sheet',Sheets{Is}, 'VariableNamesRange',Args.VariableNamesRange);
        for Iv = 1:width(TT)
            Name = TT.Properties.VariableNames{Iv};
            TT.(Name) = textColumn(TT.(Name));
        end
        FID = fopen(OutFiles{Is}, 'w', 'n', 'UTF-8');
        if FID < 0
            error('xlsx2csv:write', 'Cannot write %s', OutFiles{Is});
        end
        fprintf(FID, '# Source = %s.xlsx\n', Base);
        fprintf(FID, '# Sheet = %s\n', Sheets{Is});
        fprintf(FID, '# Converted = %s\n', char(datetime('now', 'Format','yyyy-MM-dd HH:mm:ss')));
        fclose(FID);
        writetable(TT, OutFiles{Is}, 'FileType','text', 'WriteMode','append', 'WriteVariableNames',true, ...
                   'QuoteStrings',true, 'Encoding','UTF-8');
    end
end

function Text = textColumn(V)
    % Column values as text, '' for an empty cell, numbers with all their digits
    if isnumeric(V) || islogical(V)
        V    = double(V);
        Text = strings(size(V));
        Text(~isnan(V)) = compose("%.17g", V(~isnan(V)));
    else
        Text = string(V);
        Text(ismissing(Text)) = "";
    end
end
