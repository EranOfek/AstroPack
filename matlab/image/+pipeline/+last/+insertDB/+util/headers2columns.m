function T = headers2columns(H, Spec)
    % Convert an array of headers to a struct of column arrays, as selected and typed in Spec
    %     One element per header; the columns not found in a header, and those of
    %     Kind "computed", keep the column default. Numbers are converted to the
    %     column type (IDs from their text, never through a double), a blank,
    %     non-numeric or complex value keeps the default, and FIELDID loses the
    %     trailing point of a numeric field (1214. -> 1214).
    % Input  : - AstroHeader array.
    %          - Column specification table (pipeline.last.insertDB.util.loadColumnSpec).
    % Output : - Structure with one field per column of Spec, each an N x 1 array
    %            (a cell array of char for the text columns).
    % Author : A.M. Krassilchtchikov (2026 Oct)
    % Example: [Spec, Info] = pipeline.last.insertDB.util.loadColumnSpec(File, 'TableName',"image_visit");
    %          T = pipeline.last.insertDB.util.headers2columns(AstroHeader(FitsFiles, 1), Spec);
    Nh   = numel(H);
    Ncol = height(Spec);
    T    = struct();
    for Icol = 1:Ncol
        T.(Spec.Column(Icol)) = emptyColumn(Spec.Type(Icol), Spec.Default(Icol), Nh);
    end
    IsHdr = Spec.Kind ~= "computed";
    for Ih = 1:Nh
        Keys = H(Ih).Data(:,1);
        [Found, Ind] = ismember(Spec.Keyword, string(Keys));
        for Icol = find(IsHdr & Found)'
            Val = H(Ih).Data{Ind(Icol), 2};
            Col = Spec.Column(Icol);
            if Spec.Kind(Icol) == "sec4"
                Sec = secValue(Val);
                T.(Col)(Ih) = Sec(Spec.SecPart(Icol));
            elseif Spec.Keyword(Icol) == "FIELDID"
                T.(Col){Ih} = regexprep(textValue(Val), '^(\d+)\.$', '$1');   % 1214. -> 1214
            else
                T.(Col) = setValue(T.(Col), Ih, Val, Spec.Type(Icol));
            end
        end
    end
end

% internal functions

function Col = emptyColumn(Type, Default, N)
    % Column of N default values with the MATLAB class of the ClickHouse type
    switch char(Type)
        case {'String', 'LowCardinality(String)'}
            Col = repmat({''}, N, 1);
        case 'Float64'
            Col = nan(N, 1);
        case 'Float32'
            Col = nan(N, 1, 'single');
        case {'UInt8','UInt16','UInt32','UInt64','Int8','Int16','Int32','Int64'}
            Col = zeros(N, 1, lower(char(Type)));
        case "DateTime64(3,'UTC')"
            Col = zeros(N, 1);    % POSIX seconds
        otherwise
            error('headers2columns:type', 'Unsupported column type %s', Type);
    end
    if Default ~= "nan" && Default ~= "''" && Default ~= "0"
        error('headers2columns:default', 'Unsupported default %s', Default);
    end
end

function Col = setValue(Col, I, Val, Type)
    % Convert one header value to the column type; blank/NaN keeps the default
    switch char(Type)
        case {'String', 'LowCardinality(String)'}
            Col{I} = textValue(Val);
        case {'Float64', 'Float32'}
            V = numValue(Val);
            if ~isnan(V)
                Col(I) = V;
            end
        case 'UInt64'
            if ischar(Val) || isstring(Val)
                V = sscanf(char(Val), '%lu');       % exact: never through a double
                if ~isempty(V)
                    Col(I) = V;
                end
            elseif isnumeric(Val) && ~isempty(Val) && ~isnan(Val)
                Col(I) = uint64(Val);
            end
        case {'UInt8','UInt16','UInt32','Int8','Int16','Int32','Int64'}
            V = numValue(Val);
            if ~isnan(V)
                Col(I) = round(V);                  % cast saturates at the type limits
            end
        case "DateTime64(3,'UTC')"
            if ischar(Val) || isstring(Val)
                Col(I) = isoPosix(char(Val));
            end
    end
end

function V = numValue(Val)
    % Header value -> double (NaN if blank, not a number, or complex: the
    % pipeline writes e.g. PSF_ERR = sqrt(negative), and the ClickHouse mex
    % cannot insert complex values)
    if isnumeric(Val) || islogical(Val)
        if isempty(Val)
            V = NaN;
        else
            V = double(Val(1));
        end
    elseif ischar(Val) || isstring(Val)
        V = str2double(Val);
    else
        V = NaN;
    end
    if ~isreal(V)
        V = NaN;
    end
end

function S = textValue(Val)
    % Header value -> char (numbers without a trailing point; NaN -> '')
    if ischar(Val) || isstring(Val)
        S = strtrim(char(Val));
    elseif isnumeric(Val) && ~isempty(Val) && ~isnan(Val(1))
        if Val(1) == round(Val(1))
            S = sprintf('%d', Val(1));
        else
            S = sprintf('%.15g', Val(1));
        end
    else
        S = '';
    end
end

function Sec = secValue(Val)
    % '[xmin xmax ymin ymax]' -> int16 1x4 (zeros if missing)
    Sec = zeros(1, 4, 'int16');
    if ischar(Val) || isstring(Val)
        V = imUtil.ccdsec.ccdsecStr2num(char(Val));
    else
        V = Val;
    end
    if isnumeric(V) && numel(V) == 4 && all(isfinite(V))
        Sec = int16(V(:)');
    end
end

function P = isoPosix(Str)
    % ISO date-time text (UTC) -> POSIX seconds, 0 if it cannot be parsed.
    % "60" seconds (convert.date2str before #1496, e.g. 01:17:60.000) is the next minute.
    P = 0;
    Add = 0;
    if ~isempty(regexp(Str, 'T\d\d:\d\d:60(\.\d*)?$', 'once'))
        Str = regexprep(Str, ':60(\.\d*)?$', ':59$1');
        Add = 1;
    end
    Formats = {'yyyy-MM-dd''T''HH:mm:ss.SSS', 'yyyy-MM-dd''T''HH:mm:ss'};
    for If = 1:numel(Formats)
        try
            P = posixtime(datetime(Str, 'InputFormat',Formats{If}, 'TimeZone','UTC')) + Add;
            return
        catch
        end
    end
end
