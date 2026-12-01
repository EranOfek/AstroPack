function tests = test_encodeClickHouseNative
    % Unit tests of db.http.encodeClickHouseNative (no server needed)
    tests = functiontests(localfunctions);
end

function testBlockDecodesToTheInput(testCase)
    Data.x = [1.5; -2.25; nan];
    Data.y = single([1; 2; 3]);
    Data.id = [uint64(1); uint64(2); intmax('uint64') - 1];
    Data.k = int16([-5; 0; 7]);
    Schema = makeSchema(["x","y","id","k"], ["Float64","Float32","UInt64","Int16"]);

    Bytes = db.http.encodeClickHouseNative(Data, Schema);

    testCase.verifyClass(Bytes, 'uint8');
    testCase.verifySize(Bytes, [1, numel(Bytes)]);
    [Out, Types] = decodeBlock(Bytes);
    testCase.verifyEqual(Types, Schema.type);
    testCase.verifyEqual(Out, Data);
end

function testKnownBytes(testCase)
    % the exact bytes of a one column block
    Bytes = db.http.encodeClickHouseNative(struct('ab', uint16([1; 258])), makeSchema("ab", "UInt16"));
    testCase.verifyEqual(Bytes, uint8([1, 2, 2, 'ab', 6, 'UInt16', 1, 0, 2, 1]));
end

function testRowSelection(testCase)
    Data.x = (1:10)';
    Schema = makeSchema("x", "UInt32");
    Out = decodeBlock(db.http.encodeClickHouseNative(Data, Schema, 3:5));
    testCase.verifyEqual(Out.x, uint32([3; 4; 5]));
    Out = decodeBlock(db.http.encodeClickHouseNative(Data, Schema, Data.x > 8));
    testCase.verifyEqual(Out.x, uint32([9; 10]));
end

function testLongBlockAndColumnOrder(testCase)
    % more than 127 rows needs a two byte row count; columns follow the schema
    Data.a = (1:1000)';
    Data.b = flipud(Data.a);
    Schema = makeSchema(["b","a"], ["UInt16","UInt16"]);
    Out = decodeBlock(db.http.encodeClickHouseNative(Data, Schema));
    testCase.verifyEqual(string(fieldnames(Out)), ["b"; "a"]);
    testCase.verifyEqual(Out.b, uint16(Data.b));
end

function testNoRows(testCase)
    Data.x = zeros(0,1);
    Bytes = db.http.encodeClickHouseNative(Data, makeSchema("x", "Float64"));
    testCase.verifyEqual(Bytes(1:2), uint8([1 0]));
end

function testRejectedInput(testCase)
    Encode = @(Data, Schema) db.http.encodeClickHouseNative(Data, Schema);
    D.x = [1; 2];
    testCase.verifyError(@() Encode(D, makeSchema("x", "Nullable(Float64)")), 'ClickHouseHttp:unsupportedType');
    testCase.verifyError(@() Encode(D, makeSchema("x", "String")), 'ClickHouseHttp:unsupportedType');
    testCase.verifyError(@() Encode(D, makeSchema("z", "Float64")), 'ClickHouseHttp:missingColumn');
    testCase.verifyError(@() Encode(struct('x',[1;nan]), makeSchema("x", "UInt8")), 'ClickHouseHttp:value');
    testCase.verifyError(@() Encode(struct('x',"a"), makeSchema("x", "Float64")), 'ClickHouseHttp:value');
    D.y = [1; 2; 3];
    testCase.verifyError(@() Encode(D, makeSchema(["x","y"], ["Float64","Float64"])), 'ClickHouseHttp:length');
end

% helpers (their names must not start or end with "test")

function Schema = makeSchema(Names, Types)
    Schema = table(Names(:), Types(:), 'VariableNames', {'name', 'type'});
end

function [Data, Types] = decodeBlock(Bytes)
    % Independent decoder of a Native block of numeric columns
    [Ncol, Pos] = readVarUInt(Bytes, 1);
    [Nrow, Pos] = readVarUInt(Bytes, Pos);
    Data  = struct();
    Types = strings(Ncol, 1);
    for Ic = 1:Ncol
        [Name, Pos]      = readString(Bytes, Pos);
        [Types(Ic), Pos] = readString(Bytes, Pos);
        Class = char(replace(lower(Types(Ic)), ["float64", "float32"], ["double", "single"]));
        Nbyte = Nrow * numel(typecast(zeros(1, 1, Class), 'uint8'));
        V     = typecast(Bytes(Pos:Pos+Nbyte-1), Class);
        Data.(char(Name)) = V(:);
        Pos   = Pos + Nbyte;
    end
    assert(Pos == numel(Bytes) + 1, 'bytes left after the block');
end

function [Value, Pos] = readVarUInt(Bytes, Pos)
    Value = 0;
    Shift = 0;
    while true
        B     = double(Bytes(Pos));
        Pos   = Pos + 1;
        Value = Value + mod(B, 128) * 2^Shift;
        if B < 128
            return
        end
        Shift = Shift + 7;
    end
end

function [S, Pos] = readString(Bytes, Pos)
    [N, Pos] = readVarUInt(Bytes, Pos);
    S   = string(native2unicode(Bytes(Pos:Pos+N-1), 'UTF-8'));
    Pos = Pos + N;
end
