function tests = test_xlsx2csv
    % db.util.xlsx2csv and reading its csv files with db.util.read_xls2tableFormat
    %   The synthetic tests need nothing. testDesignSheets compares every table
    %   of the real design file and runs only if it is found: set
    %   ASTROPACK_DB_DESIGN_XLSX to its path.
    tests = functiontests(localfunctions);
end

function setup(testCase)
    Dir = tempname;
    mkdir(Dir);
    testCase.addTeardown(@() rmdir(Dir, 's'));
    testCase.TestData.Dir  = Dir;
    testCase.TestData.Xlsx = fullfile(Dir, 'design.xlsx');
    Sheet = {'title', '', '', '', '', '';
             '', '', '', '', '', '';
             'column_name', 'header_col_name', 'Fun', 'Type', 'Description', 'my_table';
             'id_a', 'ID_A', '@tools.class.char2int64', 'int64', 'has, a comma and a "quote" and # sign', 1;
             'id_b', 'ID_B', '', 'int64', '', 0;
             'id_c', '', '', 'int64', 'no keyword', 1;
             'id_d', 'ID_D', '', 'int64', 'empty flag', [];
             'id_e1', 'ID_E', '', 'int64', '', 1;
             'id_e2', 'ID_E', '', 'int64', '', 1};
    writecell(Sheet, testCase.TestData.Xlsx, 'Sheet','Sources');
end

function testCsvEqualsXlsx(testCase)
    X = testCase.TestData.Xlsx;
    Files = db.util.xlsx2csv(X, 'Sheets',{'Sources'});
    Rx = db.util.read_xls2tableFormat(X, 'Sheet','Sources', 'TableName','my_table');
    Rc = db.util.read_xls2tableFormat(Files{1}, 'Sheet','Sources', 'TableName','my_table');
    testCase.verifyEqual(string({Rx.ColName}), ["ID_A", "ID_E"]);
    testCase.verifyEqual(Rx(2).ColNameOut, ["ID_E1"; "ID_E2"]);
    testCase.verifyEqual(comparable(Rc), comparable(Rx));
end

function testMissingXlsxFallsBackWithAWarning(testCase)
    X = testCase.TestData.Xlsx;
    db.util.xlsx2csv(X, 'Sheets',{'Sources'});
    delete(X);
    R = testCase.verifyWarning(@() db.util.read_xls2tableFormat(X, 'Sheet','Sources', 'TableName','my_table'), ...
                               'read_xls2tableFormat:csvFallback');
    testCase.verifyEqual(numel(R), 2);
end

function testWrongSheetAndOverwrite(testCase)
    X = testCase.TestData.Xlsx;
    Files = db.util.xlsx2csv(X, 'Sheets',{'Sources'});
    testCase.verifyError(@() db.util.read_xls2tableFormat(Files{1}, 'Sheet','Images', 'TableName','my_table'), ...
                         'read_xls2tableFormat:csvSheet');
    testCase.verifyError(@() db.util.xlsx2csv(X, 'Sheets',{'Sources'}), 'xlsx2csv:exists');
    db.util.xlsx2csv(X, 'Sheets',{'Sources'}, 'Overwrite',true);
end

function testDesignSheets(testCase)
    X = getenv('ASTROPACK_DB_DESIGN_XLSX');
    testCase.assumeTrue(~isempty(X) && isfile(X), 'ASTROPACK_DB_DESIGN_XLSX is not set to the design file');
    Files = db.util.xlsx2csv(X, 'OutDir',testCase.TestData.Dir);
    Sheets = {'Sources', 'Images'};
    for Is = 1:numel(Sheets)
        WarnState = warning('off', 'MATLAB:table:ModifiedAndSavedVarnames');
        TT = readtable(X, 'Sheet',Sheets{Is}, 'VariableNamesRange','A3');
        warning(WarnState);
        % the table columns are the numeric columns after Comments
        Names = TT.Properties.VariableNames;
        Names = Names(find(strcmp(Names, 'Comments'))+1:end);
        for It = 1:numel(Names)
            Opts = {'Sheet',Sheets{Is}, 'TableName',Names{It}};
            Rx = db.util.read_xls2tableFormat(X, Opts{:});
            Rc = db.util.read_xls2tableFormat(Files{Is}, Opts{:});
            testCase.verifyEqual(comparable(Rc), comparable(Rx), sprintf('%s %s', Sheets{Is}, Names{It}));
        end
    end
end

% helpers

function C = comparable(R)
    % the result as strings (function handles by their text)
    Fun = arrayfun(@(S) funText(S.ColFun), R, 'UniformOutput',false);
    C = {arrayfun(@(S) string(S.ColName), R), arrayfun(@(S) join(string(S.ColNameOut), ','), R), string(Fun)};
end

function T = funText(F)
    T = '';
    if ~isempty(F)
        T = func2str(F);
    end
end
