function Bytes = encodeClickHouseNative(Data, Schema, RowIdx)
    % Encode one block of rows in the ClickHouse Native format
    %   Used by db.http.ClickHouseHttpClient for 'INSERT ... FORMAT Native'.
    %   The block is: number of columns, number of rows (both varuint), and per
    %   column its name, its type name and the values (little endian).
    %   Only the types Float32, Float64 and (U)Int8..(U)Int64 are supported;
    %   any other type (Nullable, String, ...) is an error, never a wrong block.
    % Input  : - Scalar structure of numeric column vectors, one field per column.
    %          - Table with the variables name and type (e.g. from DESCRIBE
    %            TABLE), one row per column to encode, in the order to send.
    %          - Indices (or a logical mask) of the rows to encode. Default is all.
    % Output : - The block (uint8 row vector).
    % Example: S = table("x", "Float64", 'VariableNames',{'name','type'});
    %          B = db.http.encodeClickHouseNative(struct('x',[1;2]), S);

    Names = string(Schema.name);
    Types = string(Schema.type);
    Ncol  = numel(Names);
    if Ncol == 0
        error('ClickHouseHttp:emptyData', 'No columns to encode');
    end

    Missing = Names(~isfield(Data, cellstr(Names)));
    if ~isempty(Missing)
        error('ClickHouseHttp:missingColumn', 'Column(s) missing from the data: %s', strjoin(Missing, ', '));
    end
    Nrow = arrayfun(@(N) numel(Data.(char(N))), Names);
    if any(Nrow ~= Nrow(1))
        error('ClickHouseHttp:length', 'The columns differ in length (%d to %d rows)', min(Nrow), max(Nrow));
    end
    if nargin < 3
        RowIdx = ':';
        N      = Nrow(1);
    elseif islogical(RowIdx)
        N      = sum(RowIdx);
    else
        N      = numel(RowIdx);
    end

    Parts    = cell(1, 2 + 3*Ncol);
    Parts{1} = varUInt(Ncol);
    Parts{2} = varUInt(N);
    for Ic = 1:Ncol
        Values = Data.(char(Names(Ic)));
        Parts{3*Ic}   = nativeString(Names(Ic));
        Parts{3*Ic+1} = nativeString(Types(Ic));
        Parts{3*Ic+2} = columnBytes(Values(RowIdx), Types(Ic), Names(Ic));
    end
    Bytes = [Parts{:}];
end

function B = varUInt(X)
    % Unsigned LEB128
    B = zeros(1, 0, 'uint8');
    X = uint64(X);
    while X >= 128
        B(end+1) = uint8(bitand(X, 127) + 128); %#ok<AGROW>
        X = bitshift(X, -7);
    end
    B(end+1) = uint8(X);
end

function B = nativeString(S)
    % Length (varuint) and the UTF-8 bytes
    U = unicode2native(char(S), 'UTF-8');
    B = [varUInt(numel(U)), reshape(U, 1, [])];
end

function B = columnBytes(V, Type, Name)
    % Values of one column as a row of bytes
    switch Type
        case "Float64"
            Class = 'double';
        case "Float32"
            Class = 'single';
        case {"UInt8","UInt16","UInt32","UInt64","Int8","Int16","Int32","Int64"}
            Class = char(lower(Type));
        otherwise
            error('ClickHouseHttp:unsupportedType', 'Column %s: Native insert does not support the type %s', Name, Type);
    end
    if ~(isnumeric(V) || islogical(V))
        error('ClickHouseHttp:value', 'Column %s: numeric values expected, got %s', Name, class(V));
    end
    if contains(Class, 'int') && isfloat(V) && ~all(isfinite(V(:)))
        error('ClickHouseHttp:value', 'Column %s: NaN or Inf cannot be stored in %s', Name, Type);
    end
    V = cast(V(:), Class);
    if isempty(V)
        B = zeros(1, 0, 'uint8');
    else
        B = reshape(typecast(V, 'uint8'), 1, []);
    end
end
