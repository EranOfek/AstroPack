function [Spec, Info] = loadColumnSpec(Source, Args)
    % Column specification of one DB table, from a file on disk or from GitHub
    %     Used by the ingestion functions. Production reads a columns csv file;
    %     a saved discussion text also works; a discussion number reads the live
    %     GitHub discussion and is meant for development only (it is logged as a
    %     warning, as the text can change at any time).
    % Input  : - Source: a .csv columns file (pipeline.last.insertDB.util.discussion2csv),
    %            a .md discussion text, or a discussion number.
    %          * ...,key,val,...
    %            'TableName' - Table name. Mandatory.
    %            'TableTag'  - Tag of the table in a two-table discussion (see
    %                          pipeline.last.insertDB.util.discussion2sql). With ""
    %                          the text must be about one table, and Info.TableName
    %                          is the name found in it. Default is "".
    %            'DbName'    - Database name. Default is 'last_test'.
    %            'Log'       - Function handle Log(Level, Format, ...), to report
    %                          where the columns came from. Default is [].
    % Output : - Column specification table (see discussion2sql).
    %          - Structure with at least .TableName.
    % Author : A.M. Krassilchtchikov (2026 Nov)
    % Example: [Spec, Info] = pipeline.last.insertDB.util.loadColumnSpec(1409, 'TableName','image_visit');

    arguments
        Source
        Args.TableName (1,1) string
        Args.TableTag  (1,1) string = "";
        Args.DbName    = 'last_test';
        Args.Log       = [];
    end

    Level = LogLevel.Info;
    if ~isnumeric(Source) && endsWith(string(Source), ".csv", 'IgnoreCase',true)
        [Spec, Info] = pipeline.last.insertDB.util.readColumnsCsv(Source, Args.TableName);
        % the source lines of the file; those naming a table count for that table only
        Lines = Info.Header(contains(Info.Header, "Source"));
        Lines = Lines(~contains(Lines, " -> ") | endsWith(Lines, " -> " + Args.TableName));
        Origin = strjoin(["columns file " + string(Source); erase(regexprep(Lines, "^#\s*", ""), " -> " + Args.TableName)], '; ');
    else
        Opts = {'DbName',Args.DbName};
        if Args.TableTag ~= ""
            Opts = [Opts, {'TableName',char(Args.TableName), 'TableTag',Args.TableTag}];
        end
        [~, Spec, Info] = pipeline.last.insertDB.util.discussion2sql(Source, Opts{:});
        if isnumeric(Source)
            Origin = sprintf('GitHub discussion #%d (development mode: not frozen)', Source);
            Level  = LogLevel.Warning;
        else
            Origin = "discussion text " + string(Source);
        end
    end
    if ~isempty(Args.Log)
        Args.Log(Level, '%s: %d columns from %s', Args.TableName, height(Spec), Origin);
    end
end
