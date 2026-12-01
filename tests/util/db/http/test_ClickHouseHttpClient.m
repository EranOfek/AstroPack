function tests = test_ClickHouseHttpClient
    % Tests of db.http.ClickHouseHttpClient
    %   The parsing tests need no server. The server tests write to the
    %   database server and run only when asked: set the environment variables
    %   ASTROPACK_CH_TEST_HOST (e.g. euclid) and CLICKHOUSE_PASSWORD (and
    %   optionally CLICKHOUSE_USER). They create a database with a unique name
    %   and drop it at the end.
    tests = functiontests(localfunctions);
end

function testParseTypes(testCase)
    Text = tsv({["a","b","c","d","e"], ["UInt64","Float32","Int16","String","Nullable(Float64)"], ...
                ["18446744073709551614","1.5","-3","x\ty\\z","\N"], ["9007199254740993","nan","7","","2"]});
    T = db.http.ClickHouseHttpClient.parseTsv(Text);
    testCase.verifyEqual(T.a, [uint64(18446744073709551614); uint64(9007199254740993)]);
    testCase.verifyEqual(T.b, single([1.5; NaN]));
    testCase.verifyEqual(T.c, int16([-3; 7]));
    testCase.verifyEqual(T.d, [string(sprintf('x\ty\\z')); ""]);
    testCase.verifyEqual(T.e, [NaN; 2]);
end

function testParseNoRows(testCase)
    T = db.http.ClickHouseHttpClient.parseTsv(tsv({["n","t"], ["UInt32","String"]}));
    testCase.verifySize(T, [0 2]);
    testCase.verifyClass(T.n, 'uint32');
end

function testParseSingleEmptyString(testCase)
    % a row of one empty value is an empty line, and still a row
    T = db.http.ClickHouseHttpClient.parseTsv(tsv({"s", "String", ""}));
    testCase.verifyEqual(T.s, "");
end

function testServerInsertAndReadBack(testCase)
    [Client, Db] = temporaryDatabase(testCase);
    Table = Db + ".t";
    Client.query("CREATE TABLE " + Table + " (`dec` Float64, f Float32, id UInt64, u8 UInt8, i32 Int32, " + ...
                 "other UInt16 DEFAULT 42, twice Float64 MATERIALIZED `dec`*2) ENGINE = MergeTree ORDER BY id");
    Data.dec = [-89.123456789012; NaN; 0];
    Data.f   = single([1.25; -Inf; NaN]);
    Data.id  = [uint64(1); uint64(9007199254740993); intmax('uint64')];
    Data.u8  = uint8([0; 128; 255]);
    Data.i32 = int32([intmin('int32'); 0; intmax('int32')]);
    Client.insert(Table, Data);

    T = Client.query("SELECT `dec`, f, id, u8, i32, other FROM " + Table + " ORDER BY id");
    testCase.verifyEqual(T.dec, Data.dec);
    testCase.verifyEqual(T.f, Data.f);
    testCase.verifyEqual(T.id, Data.id);
    testCase.verifyEqual(T.u8, Data.u8);
    testCase.verifyEqual(T.i32, Data.i32);
    testCase.verifyEqual(T.other, uint16([42; 42; 42]));
end

function testServerChunksAndErrors(testCase)
    [~, Db] = temporaryDatabase(testCase);
    Client = db.http.ClickHouseHttpClient(testCase.TestData.Host, 8123, testCase.TestData.User, ...
                 getenv('CLICKHOUSE_PASSWORD'), 'ChunkRows',1000);
    Table = Db + ".c";
    Client.query("CREATE TABLE " + Table + " (n UInt32) ENGINE = MergeTree ORDER BY n");
    Client.insert(Table, struct('n', uint32((1:2500)')));
    T = Client.query("SELECT count() AS c, sum(n) AS s FROM " + Table);
    testCase.verifyEqual(double([T.c, T.s]), [2500, 2500*2501/2]);
    testCase.verifyError(@() Client.query("SELECT no_such_column FROM " + Table), 'ClickHouseHttp:http');
    testCase.verifyError(@() Client.insert(Table, struct('m', 1)), 'ClickHouseHttp:unknownColumn');
end

% helpers

function Text = tsv(Rows)
    % Lines of tab separated values
    Lines = cellfun(@(R) strjoin(R, sprintf('\t')), Rows, 'UniformOutput',false);
    Text  = char(strjoin(string(Lines), newline) + newline);
end

function [Client, Db] = temporaryDatabase(testCase)
    Host = getenv('ASTROPACK_CH_TEST_HOST');
    testCase.assumeNotEmpty(Host, 'server tests run only with ASTROPACK_CH_TEST_HOST set');
    User = getenv('CLICKHOUSE_USER');
    if isempty(User)
        User = 'default';
    end
    testCase.TestData.Host = Host;
    testCase.TestData.User = User;
    Client = db.http.ClickHouseHttpClient(Host, 8123, User, getenv('CLICKHOUSE_PASSWORD'));
    Db = "tmp_astropack_test_" + string(floor(posixtime(datetime('now'))*1000));
    Client.query("CREATE DATABASE " + Db);
    testCase.addTeardown(@() Client.query("DROP DATABASE IF EXISTS " + Db));
end
