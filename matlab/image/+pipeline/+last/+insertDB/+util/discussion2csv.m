function OutFile = discussion2csv(Source, Args)
    % Save the column specifications of table-design discussions to a columns csv file
    %     The columns files are what the ingestion functions of +insertDB read in
    %     production. Each discussion text is fetched once, its tables are parsed
    %     (pipeline.last.insertDB.util.discussion2sql), and the new file is read
    %     back and compared with the parsed columns before it replaces an
    %     existing one. A value with a comma or a quote is written in quotes.
    % Input  : - Discussion number(s) in the repository (fetched with gh), or file
    %            name(s) of the discussion markdown text: one for all the tables,
    %            or one per table.
    %          * ...,key,val,...
    %            'Set'        - Which tables, giving the defaults of the next keys:
    %                           "src"   - src_visit and src_proc, one discussion
    %                                     (#1411), config/src_tables_columns.csv;
    %                           "image" - image_visit and image_proc, one discussion
    %                                     each (#1409, #1413),
    %                                     config/image_tables_columns.csv.
    %                           Default is "src".
    %            'OutFile'    - Columns file to write. If empty, that of the set.
    %                           Default is [].
    %            'Tables'     - Table names. If empty, those of the set. Default is [].
    %            'TableTags'  - Tag of each table in a two-table discussion, "" for a
    %                           discussion about one table. If empty, those of the
    %                           set. Default is [].
    %            'Repo'       - GitHub owner/name. Default is 'EranOfek/AstroPack'.
    %            'Overwrite'  - Replace an existing file. Default is false.
    % Output : - Name of the file written (char).
    % Author : A.M. Krassilchtchikov (2026 Nov)
    % Example: pipeline.last.insertDB.util.discussion2csv(1411, 'Overwrite',true)
    %          pipeline.last.insertDB.util.discussion2csv([1409 1413], 'Set',"image", 'Overwrite',true)

    arguments
        Source
        Args.Set (1,1) string {mustBeMember(Args.Set, ["src", "image"])} = "src";
        Args.OutFile   = [];
        Args.Tables    = [];
        Args.TableTags = [];
        Args.Repo      = 'EranOfek/AstroPack';
        Args.Overwrite logical = false;
    end

    if Args.Set == "image"
        Tables = ["image_visit", "image_proc"];   Tags = ["", ""];
    else
        Tables = ["src_visit", "src_proc"];       Tags = ["visit", "proc"];
    end
    if isempty(Args.Tables),    Args.Tables    = Tables; end
    if isempty(Args.TableTags), Args.TableTags = Tags;   end
    if isempty(Args.OutFile)
        Args.OutFile = fullfile(fileparts(fileparts(mfilename('fullpath'))), 'config', char(Args.Set + "_tables_columns.csv"));
    end
    OutFile = char(Args.OutFile);
    if isfile(OutFile) && ~Args.Overwrite
        error('discussion2csv:exists', '%s exists; use ''Overwrite'',true to replace it', OutFile);
    end

    if ischar(Source)
        Source = string(Source);
    end
    Ntab = numel(Args.Tables);
    if ~ismember(numel(Source), [1, Ntab]) || numel(Args.TableTags) ~= Ntab
        error('discussion2csv:sources', 'Give one source, or one per table, and one tag per table');
    end

    % one snapshot of each text
    Names      = ["Table", "Column", "Keyword", "Type", "Default", "Kind", "SecPart"];
    Spec       = cell(Ntab, 1);
    Lines      = strings(0,1);
    SourceHead = strings(0,1);
    for Isrc = 1:numel(Source)
        if isscalar(Source)
            Itabs  = 1:Ntab;
            Suffix = "";
        else
            Itabs  = Isrc;
            Suffix = " -> " + Args.Tables(Isrc);     % this source is of this table only
        end
        if isnumeric(Source)
            Number     = Source(Isrc);
            SourceName = sprintf('%s discussion #%d', Args.Repo, Number);
            Updated    = strtrim(pipeline.last.insertDB.util.ghDiscussionField(Args.Repo, Number, 'updatedAt'));
            TextFile   = [tempname '.md'];
            writeText(TextFile, pipeline.last.insertDB.util.ghDiscussionField(Args.Repo, Number, 'body'));
        else
            TextFile   = char(Source(Isrc));
            [~, Name, Ext] = fileparts(TextFile);
            SourceName = ['file ' Name Ext];
            Updated    = 'unknown';
        end
        SourceHead = [SourceHead; "# Source = " + SourceName + Suffix; "# SourceUpdated = " + Updated + Suffix]; %#ok<AGROW>

        for It = Itabs
            if Args.TableTags(It) == ""
                [~, Spec{It}, Info] = pipeline.last.insertDB.util.discussion2sql(TextFile);
                if ~strcmp(Info.TableName, Args.Tables(It))
                    error('discussion2csv:table', '%s is about table %s, not %s', SourceName, Info.TableName, Args.Tables(It));
                end
            else
                [~, Spec{It}] = pipeline.last.insertDB.util.discussion2sql(TextFile, 'TableName',char(Args.Tables(It)), ...
                                                                           'TableTag',Args.TableTags(It));
            end
            S     = Spec{It};
            Cells = [repmat(string(Args.Tables(It)), height(S), 1), S.Column, S.Keyword, S.Type, S.Default, S.Kind, string(S.SecPart)];
            if any(contains(Cells, [newline, string(char(13))]), 'all')
                error('discussion2csv:value', 'A value of table %s has a line break', Args.Tables(It));
            end
            Quote = contains(Cells, [",", """"]);
            Cells(Quote) = """" + replace(Cells(Quote), """", """""") + """";
            Lines = [Lines; join(Cells, ",", 2)]; %#ok<AGROW>
        end
        if isnumeric(Source)
            delete(TextFile);
        end
    end

    Head = ["# Generated by pipeline.last.insertDB.util.discussion2csv; do not edit by hand"; ...
            SourceHead; ...
            "# Generated = " + string(datetime('now', 'TimeZone','UTC', 'Format','yyyy-MM-dd''T''HH:mm:ss''Z''')); ...
            strjoin(Names, ",")];

    % write beside the target, verify, then replace
    OutDir = fileparts(OutFile);
    if ~isempty(OutDir) && ~isfolder(OutDir)
        mkdir(OutDir);
    end
    NewFile = [OutFile '.new'];
    writeText(NewFile, char(strjoin([Head; Lines], newline) + newline));
    for It = 1:numel(Args.Tables)
        Back = pipeline.last.insertDB.util.readColumnsCsv(NewFile, Args.Tables(It));
        if ~isequal(Back, Spec{It})
            error('discussion2csv:verify', 'Table %s read back from %s differs from the discussion', Args.Tables(It), NewFile);
        end
    end
    [Ok, Msg] = movefile(NewFile, OutFile, 'f');
    if ~Ok
        error('discussion2csv:write', 'Cannot replace %s: %s', OutFile, Msg);
    end
end

function writeText(File, Text)
    FID = fopen(File, 'w', 'n', 'UTF-8');
    if FID < 0
        error('discussion2csv:write', 'Cannot write %s', File);
    end
    fprintf(FID, '%s', Text);
    fclose(FID);
end
