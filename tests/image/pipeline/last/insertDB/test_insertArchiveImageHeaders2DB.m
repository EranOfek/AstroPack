function tests = test_insertArchiveImageHeaders2DB
    % Column sources of insertArchiveImageHeaders2DB (no database, no network)
    tests = functiontests(localfunctions);
end

function setup(testCase)
    Root = tempname;
    mkdir(Root);
    testCase.addTeardown(@() rmdir(Root, 's'));
    testCase.TestData.Root = Root;
end

function testFrozenFileMatchesTheDiscussionTexts(testCase)
    % config/image_tables_columns.csv against the frozen sql/*.md texts
    for Pair = {"image_visit", 'image_visit_1409.md'; "image_proc", 'image_proc_1413.md'}'
        [~, Expected] = pipeline.last.insertDB.util.discussion2sql(fullfile(packageDir, 'sql', Pair{2}));
        Spec = pipeline.last.insertDB.util.readColumnsCsv(columnsFile, Pair{1});
        testCase.verifyEqual(Spec, Expected, char(Pair{1}));
    end
    testCase.verifyEqual(Spec.Type(Spec.Column == "date_obs"), "DateTime64(3,'UTC')");   % a quoted value
end

function testSaveUtilityWritesTheImageSet(testCase)
    Csv = fullfile(testCase.TestData.Root, 'image.csv');
    Md  = string(fullfile(packageDir, 'sql', {'image_visit_1409.md', 'image_proc_1413.md'}));
    pipeline.last.insertDB.util.discussion2csv(Md, 'Set',"image", 'OutFile',Csv);
    for Table = ["image_visit", "image_proc"]
        testCase.verifyEqual(pipeline.last.insertDB.util.readColumnsCsv(Csv, Table), ...
                             pipeline.last.insertDB.util.readColumnsCsv(columnsFile, Table));
    end
    % the texts in the wrong order are an error, not swapped tables
    testCase.verifyError(@() pipeline.last.insertDB.util.discussion2csv(flip(Md), 'Set',"image", 'OutFile',Csv, ...
                                                                        'Overwrite',true), 'discussion2csv:table');
end

function testDefaultIsTheColumnsFile(testCase)
    LogText = ingest(testCase);
    testCase.verifySubstring(LogText, 'image_visit: 350 columns from columns file');
    testCase.verifySubstring(LogText, 'image_proc: 323 columns from columns file');
    testCase.verifySubstring(LogText, 'discussion #1409');
    testCase.verifyFalse(contains(LogText, 'development mode'));
end

function testDiscussionTextStillWorks(testCase)
    LogText = ingest(testCase, 'VisitSpec',fullfile(packageDir, 'sql', 'image_visit_1409.md'), 'Tables',"image_visit");
    testCase.verifySubstring(LogText, 'image_visit: 350 columns from discussion text');
end

% helpers

function Dir = packageDir
    Dir = fileparts(which('pipeline.last.insertDB.insertArchiveImageHeaders2DB'));
end

function File = columnsFile
    File = fullfile(packageDir, 'config', 'image_tables_columns.csv');
end

function LogText = ingest(testCase, varargin)
    % DryRun over a root without visits: loads and checks the column specifications
    LogDir = tempname(testCase.TestData.Root);
    Logger = pipeline.last.insertDB.util.ingestLogger('LogDir',LogDir, 'ChLog',false, 'Console',false);
    pipeline.last.insertDB.insertArchiveImageHeaders2DB(testCase.TestData.Root, 'DryRun',true, 'Logger',Logger, varargin{:});
    Files   = dir(fullfile(LogDir, '**', '*.log'));
    LogText = '';
    for I = 1:numel(Files)
        LogText = [LogText, fileread(fullfile(Files(I).folder, Files(I).name))]; %#ok<AGROW>
    end
end
