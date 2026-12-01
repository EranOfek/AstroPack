function tests = test_readColumnsCsv
    % Tests of the columns file of the source tables (no network needed)
    tests = functiontests(localfunctions);
end

function testFrozenFileMatchesTheSqlTables(testCase)
    % config/src_tables_columns.csv against the frozen sql/*.sql scripts
    Pkg = packageDir;
    for Table = ["src_visit", "src_proc"]
        Spec = pipeline.last.insertDB.util.readColumnsCsv(fullfile(Pkg, 'config', 'src_tables_columns.csv'), Table);
        Sql  = fileread(fullfile(Pkg, 'sql', char(Table + ".sql")));
        Tok  = regexp(Sql, '`(\w+)` (\w+) DEFAULT', 'tokens');
        testCase.verifyEqual(Spec.Column, string(cellfun(@(C) C{1}, Tok(:), 'UniformOutput',false)), char(Table));
        testCase.verifyEqual(Spec.Type,   string(cellfun(@(C) C{2}, Tok(:), 'UniformOutput',false)), char(Table));
    end
end

function testWriteAndReadBack(testCase)
    [Md, Dir] = discussionFile(testCase);
    Csv = fullfile(Dir, 'columns.csv');
    pipeline.last.insertDB.util.discussion2csv(Md, 'OutFile',Csv);
    for Pair = {"src_visit", "visit"; "src_proc", "proc"}'
        [~, Expected] = pipeline.last.insertDB.util.discussion2sql(Md, 'TableName',char(Pair{1}), 'TableTag',Pair{2});
        [Spec, Info]  = pipeline.last.insertDB.util.readColumnsCsv(Csv, Pair{1});
        testCase.verifyEqual(Spec, Expected);
        testCase.verifyEqual(Info.TableName, char(Pair{1}));
        testCase.verifyTrue(any(contains(Info.Header, "# Source = file")));
    end
    Spec = pipeline.last.insertDB.util.readColumnsCsv(Csv, "src_visit");
    testCase.verifyEqual(Spec.Keyword(Spec.Column == "is_primary"), "primary");
    testCase.verifyFalse(any(Spec.Column == "forced"));
end

function testNoSilentOverwrite(testCase)
    [Md, Dir] = discussionFile(testCase);
    Csv = fullfile(Dir, 'columns.csv');
    pipeline.last.insertDB.util.discussion2csv(Md, 'OutFile',Csv);
    testCase.verifyError(@() pipeline.last.insertDB.util.discussion2csv(Md, 'OutFile',Csv), 'discussion2csv:exists');
    pipeline.last.insertDB.util.discussion2csv(Md, 'OutFile',Csv, 'Overwrite',true);
    testCase.verifyFalse(isfile([Csv '.new']));
end

function testDamagedFilesAreErrors(testCase)
    Dir  = temporaryDir(testCase);
    Head = "Table,Column,Keyword,Type,Default,Kind,SecPart";
    Good = "t,ra,ra,Float64,nan,catalog,0";
    Read = @(Lines) pipeline.last.insertDB.util.readColumnsCsv(writeLines(Dir, Lines), "t");

    testCase.verifyEqual(height(Read(["# note"; Head; Good])), 1);
    testCase.verifyError(@() Read(["Table,Column"; Good]), 'readColumnsCsv:header');
    testCase.verifyError(@() Read([Head; "t,ra,ra,Float64,nan,catalog"]), 'readColumnsCsv:row');
    testCase.verifyError(@() Read([Head; "t,ra,ra,Float46,nan,catalog,0"]), 'readColumnsCsv:value');
    testCase.verifyError(@() Read([Head; "t,ra,ra,Float64,nan,catalogue,0"]), 'readColumnsCsv:value');
    testCase.verifyError(@() Read([Head; "t,ra,,Float64,nan,catalog,0"]), 'readColumnsCsv:value');
    testCase.verifyError(@() Read([Head; Good; Good]), 'readColumnsCsv:dupColumn');
    testCase.verifyError(@() Read([Head; "u,ra,ra,Float64,nan,catalog,0"]), 'readColumnsCsv:noTable');
    testCase.verifyError(@() pipeline.last.insertDB.util.readColumnsCsv(fullfile(Dir,'none.csv'), "t"), 'readColumnsCsv:noFile');
end

% helpers

function Dir = packageDir
    Dir = fileparts(which('pipeline.last.insertDB.insertArchiveSourceCatalogs2DB'));
end

function Dir = temporaryDir(testCase)
    Dir = tempname;
    mkdir(Dir);
    testCase.addTeardown(@() rmdir(Dir, 's'));
end

function File = writeLines(Dir, Lines)
    File = fullfile(Dir, 'in.csv');
    writelines(Lines, File);
end

function [File, Dir] = discussionFile(testCase)
    % A small two table discussion text in the format of #1411
    Dir  = temporaryDir(testCase);
    File = fullfile(Dir, 'discussion.md');
    Row  = @(Col, Inc, Type, Def, Range) sprintf('| `%s` | %s | `%s` | %s | res | %s | sheet |', Col, Inc, Type, Def, Range);
    Lines = [ "`primary`, which is an SQL keyword and becomes `is_primary`"; ...
              "ORDER BY upix_hig"; ...
              string(Row('ra', '✅', 'Float64', 'nan', 'visit: 1<br>proc: 2')); ...
              string(Row('is_primary', '✅', 'UInt8', '0', 'visit: 0')); ...
              string(Row('forced', '✅', 'UInt8', '0', 'proc: 0')); ...
              string(Row('upix_hig', '✅', 'UInt64', '0', 'visit: 1<br>proc: 2')); ...
              string(Row('dropped', '❌', 'UInt64', '0', 'visit: 1')); ...
              "### Columns added at ingestion"; ...
              "| Column(s) | Type | What |"; ...
              "|---|---|---|"; ...
              "| `id_coadd` (`src_visit`), `id_proc` (`src_proc`) | `UInt64` | id |"; ...
              "| `id_visit_src` / `id_proc_src` | `UInt32` | row |"; ...
              "| `jd` | `Float64` | time |" ];
    writelines(Lines, File, 'Encoding','UTF-8');
end
