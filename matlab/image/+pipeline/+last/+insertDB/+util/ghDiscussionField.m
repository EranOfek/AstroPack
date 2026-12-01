function Text = ghDiscussionField(Repo, Number, Field)
    % Read one text field of a GitHub discussion with the 'gh' command line tool
    %   The query is passed to gh in a file, so it needs no shell quoting (the
    %   quoting of cmd.exe and of the Linux shells differ). The answer is
    %   redirected to a file, to keep its UTF-8 characters on Windows.
    % Input  : - Repository, 'owner/name'.
    %          - Discussion number.
    %          - Field name, e.g. 'body' or 'updatedAt'.
    % Output : - The field text (char), without carriage returns.
    % Author : A.M. Krassilchtchikov (2026 Oct)
    % Example: T = pipeline.last.insertDB.util.ghDiscussionField('EranOfek/AstroPack', 1411, 'updatedAt')

    Parts     = strsplit(char(Repo), '/');
    QueryFile = [tempname '.graphql'];
    OutFile   = [tempname '.txt'];
    Cleaner   = onCleanup(@() deleteIfThere({QueryFile, OutFile}));

    FID = fopen(QueryFile, 'w');
    if FID < 0
        error('discussion2sql:gh', 'Cannot write the query file %s', QueryFile);
    end
    fprintf(FID, '{repository(owner:"%s",name:"%s"){discussion(number:%d){%s}}}', Parts{1}, Parts{2}, Number, Field);
    fclose(FID);

    Cmd = sprintf('%s api graphql -F "query=@%s" --jq .data.repository.discussion.%s > "%s"', ...
                  ghCommand(), QueryFile, Field, OutFile);
    [Status, Out] = system(Cmd);
    if Status ~= 0
        error('discussion2sql:gh', 'gh failed for discussion %d: %s', Number, Out);
    end

    FID = fopen(OutFile, 'r', 'n', 'UTF-8');
    if FID < 0
        error('discussion2sql:gh', 'Cannot read the gh answer for discussion %d', Number);
    end
    Text = fread(FID, [1 Inf], '*char');
    fclose(FID);
    Text = strrep(Text, char(13), '');
end

function Gh = ghCommand
    % 'gh' from the PATH; on Windows fall back to the default install folder
    Gh = 'gh';
    if ispc
        [Status, ~] = system('where gh');
        Installed = fullfile(getenv('ProgramFiles'), 'GitHub CLI', 'gh.exe');
        if Status ~= 0 && isfile(Installed)
            % 'call' keeps cmd.exe from stripping the quotes of the first word
            Gh = ['call "' Installed '"'];
        end
    end
end

function deleteIfThere(Files)
    for I = 1:numel(Files)
        if isfile(Files{I})
            delete(Files{I});
        end
    end
end
