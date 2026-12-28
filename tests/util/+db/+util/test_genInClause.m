function tests = test_genInClause
    % Unit tests for db.util.genInClause.
    %
    % One column of numbers or texts, tuples of columns, and no values.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testExactIntegers(testCase)
    % UInt64 IDs keep all their digits, also above 2^63
    Ids = [sscanf('2231576058288194049','%lu'); intmax('uint64')];
    C   = db.util.genInClause("id_coadd", Ids);
    testCase.verifyEqual(C, "id_coadd IN (2231576058288194049, 18446744073709551615)", 'Integers must be exact.');
end

function testDoubles(testCase)
    % whole doubles as integers, others with all their digits
    testCase.verifyEqual(db.util.genInClause("camnum", [1 4]), "camnum IN (1, 4)", 'Whole doubles.');
    testCase.verifyEqual(db.util.genInClause("x", 0.1), "x IN (0.10000000000000001)", 'A fraction must be exact.');
end

function testText(testCase)
    % texts quoted, a quote inside doubled
    C = db.util.genInClause("subdir", {'000001v1', 'a''b'});
    testCase.verifyEqual(C, "subdir IN ('000001v1', 'a''b')", 'Texts must be quoted.');
end

function testTuples(testCase)
    % a tuple of columns from the rows of a table; other table columns are ignored
    T = table([1;2], ["000001v1";"000002v1"], [3.5;4.5], 'VariableNames',{'camnum','subdir','fwhm'});
    C = db.util.genInClause(["camnum","subdir"], T);
    testCase.verifyEqual(C, "(camnum, subdir) IN ((1, '000001v1'), (2, '000002v1'))", 'Wrong tuple condition.');
    testCase.verifyError(@() db.util.genInClause(["camnum","cropid"], T), 'db:util:genInClause:values', ...
                         'A missing column must be an error.');
end

function testNoValues(testCase)
    % no values: no row matches
    testCase.verifyEqual(db.util.genInClause("id", []), "1=0", 'Empty list of values.');
    testCase.verifyEqual(db.util.genInClause(["a","b"], table([],[],'VariableNames',{'a','b'})), "1=0", 'Empty table.');
end
