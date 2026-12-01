classdef ClickHouseHttpClient < handle
    % ClickHouse client over the HTTP interface (port 8123), no MEX
    %   An alternative to db.mex.ClickHouseClient (native protocol) for
    %   computers without the compiled MEX, e.g. Windows. It has the methods
    %   ping, query, describe, insert and delete of that client.
    %   Differences from the MEX client:
    %   - query returns a table only for SELECT, WITH, SHOW, DESCRIBE and EXISTS;
    %     the SQL must not have its own FORMAT clause.
    %   - insert supports Float and (U)Int columns only (db.http.encodeClickHouseNative).
    %   - An insert is never retried: after a network error it is unknown
    %     whether the server stored the rows, and a retry could store them twice.
    %   The password is sent in a header over plain HTTP: use on trusted networks only.
    %
    % Example: C = db.http.ClickHouseHttpClient('euclid', 8123, 'default', getenv('CLICKHOUSE_PASSWORD'));
    %          T = C.query("SELECT version() AS v");

    properties (Access = private)
        Host            (1,:) char
        Port            (1,1) double
        User            (1,:) char
        Password        (1,:) char
        ConnectTimeout  (1,1) double
        ResponseTimeout (1,1) double
        ChunkRows       (1,1) double
        MaxRetries      (1,1) double
    end

    methods
        function obj = ClickHouseHttpClient(host, port, username, password, Args)
            % Input  : - Host, port, user name, password.
            %          * ...,key,val,...
            %            'ConnectTimeout'  - [s]. Default is 30.
            %            'ResponseTimeout' - [s]. Default is 600.
            %            'ChunkRows'       - Rows per INSERT request. Default is
            %                   Inf: one request per insert call. With a finite
            %                   value a failure can leave part of the rows stored.
            %            'MaxRetries'      - Retries of read queries after a
            %                   network error. Default is 1.
            arguments
                host
                port     (1,1) double = 8123
                username              = 'default'
                password              = ''
                Args.ConnectTimeout  (1,1) double = 30
                Args.ResponseTimeout (1,1) double = 600
                Args.ChunkRows       (1,1) double {mustBePositive} = Inf
                Args.MaxRetries      (1,1) double {mustBeNonnegative} = 1
            end

            obj.Host     = char(host);
            obj.Port     = port;
            obj.User     = char(username);
            obj.Password = char(password);
            obj.ConnectTimeout  = Args.ConnectTimeout;
            obj.ResponseTimeout = Args.ResponseTimeout;
            obj.ChunkRows       = Args.ChunkRows;
            obj.MaxRetries      = Args.MaxRetries;
        end

        function Ok = ping(obj)
            % True if 'SELECT 1' answers; throws otherwise
            T  = obj.query("SELECT 1 AS ok");
            Ok = height(T) == 1 && T.ok == 1;
        end

        function Result = query(obj, sql)
            % Execute SQL. Returns a table (empty for statements without a result).
            sql    = regexprep(char(strjoin(string(sql), '')), '[\s;]+$', '');
            IsRead = ~isempty(regexpi(sql, '^(\s|\(|--[^\n]*\n|/\*.*?\*/)*(SELECT|WITH|SHOW|DESCRIBE|DESC|EXISTS)\>', 'once'));
            if ~IsRead
                obj.post_(sql, [], false);
                Result = table();
                return
            end
            if ~isempty(regexpi(sql, '\<FORMAT\s+\w+$', 'once'))
                error('ClickHouseHttp:format', 'The query must not have a FORMAT clause');
            end
            % on a new line, so that a trailing '--' comment cannot swallow it
            Text   = obj.post_(sprintf('%s\nFORMAT TabSeparatedWithNamesAndTypes', sql), [], true);
            Result = db.http.ClickHouseHttpClient.parseTsv(Text);
        end

        function schema = describe(obj, tableName)
            % The table schema (DESCRIBE TABLE result)
            schema = obj.query("DESCRIBE TABLE " + tableName);
        end

        function insert(obj, tableName, data, schema)
            % Insert rows. data is a table or a scalar struct of column vectors;
            % its fields are the columns inserted (the others get their defaults).
            % schema (optional) is the result of describe.
            if istable(data)
                data = table2struct(data, 'ToScalar', true);
            end
            if nargin < 4 || isempty(schema)
                schema = obj.describe(tableName);
            end
            if ~istable(schema) || ~all(ismember({'name','type'}, schema.Properties.VariableNames))
                error('ClickHouseHttp:badSchema', 'schema must be a DESCRIBE TABLE result');
            end
            Fields = string(fieldnames(data));
            if isempty(Fields)
                error('ClickHouseHttp:emptyData', 'The insert data have no columns');
            end
            [Found, Ind] = ismember(Fields, string(schema.name));
            if ~all(Found)
                error('ClickHouseHttp:unknownColumn', 'Not columns of %s: %s', tableName, strjoin(Fields(~Found), ', '));
            end
            schema = schema(Ind, :);

            N = max(structfun(@numel, data));
            if N == 0
                return
            end
            Sql   = sprintf('INSERT INTO %s (%s) FORMAT Native', char(tableName), char(strjoin("`" + Fields + "`", ', ')));
            Chunk = min(obj.ChunkRows, N);
            for Start = 1:Chunk:N
                Stop  = min(N, Start + Chunk - 1);
                % the encoder checks that all the columns have the same length
                Block = db.http.encodeClickHouseNative(data, schema, Start:Stop);
                try
                    obj.post_(Sql, Block, false);
                catch ME
                    New = MException('ClickHouseHttp:insert', ...
                        'Insert into %s failed at rows %d-%d of %d (%d earlier rows are stored, these may or may not be): %s', ...
                        char(tableName), Start, Stop, N, Start-1, ME.message);
                    throw(addCause(New, ME));
                end
            end
        end

        function delete(obj) %#ok<INUSD>
            % Nothing to close: every request has its own connection
        end
    end

    methods (Static)
        function T = parseTsv(Text)
            % Table from a TabSeparatedWithNamesAndTypes answer: a line of
            % names, a line of types, and one line per row
            Lines = split(string(Text), newline);
            if ~isempty(Lines) && Lines(end) == ""
                Lines(end) = [];
            end
            if numel(Lines) < 2
                T = table();
                return
            end
            Tab   = sprintf('\t');
            Names = unescapeTsv(split(Lines(1), Tab));
            Types = unescapeTsv(split(Lines(2), Tab));
            Ncol  = numel(Names);
            Rows  = Lines(3:end);
            if isempty(Rows)
                Cells = strings(0, Ncol);
            elseif any(count(Rows, Tab) ~= Ncol-1)
                error('ClickHouseHttp:parse', 'A row of the answer does not have %d fields', Ncol);
            else
                Cells = reshape(split(Rows, Tab, 2), numel(Rows), Ncol);
            end
            Columns = cell(1, Ncol);
            for Ic = 1:Ncol
                Columns{Ic} = typedColumn(Cells(:,Ic), Types(Ic));
            end
            T = table(Columns{:}, 'VariableNames', cellstr(Names));
        end
    end

    methods (Access = private)
        function Text = post_(obj, sql, payload, IsRead)
            % One request. Without a payload the SQL is the body; with a payload
            % the SQL goes in the URL and the payload is the body.
            % wait_end_of_query: report errors by the status code, not mid-answer.
            Par = {'wait_end_of_query', '1'};
            if isempty(payload)
                payload = unicode2native(sql, 'UTF-8');
            else
                Par = [Par, {'query', sql}];
            end
            Uri = matlab.net.URI(sprintf('http://%s:%d/', obj.Host, obj.Port), ...
                                 matlab.net.QueryParameter(Par{:}));
            Fields = [matlab.net.http.HeaderField('Connection', 'close'), ...
                      matlab.net.http.HeaderField('Content-Type', 'application/octet-stream')];
            if ~isempty(obj.User)
                Fields(end+1) = matlab.net.http.HeaderField('X-ClickHouse-User', obj.User);
            end
            if ~isempty(obj.Password)
                Fields(end+1) = matlab.net.http.HeaderField('X-ClickHouse-Key', obj.Password);
            end
            Body         = matlab.net.http.MessageBody();
            Body.Payload = reshape(payload, 1, []);
            Req  = matlab.net.http.RequestMessage('POST', Fields, Body);
            Opts = matlab.net.http.HTTPOptions('ConnectTimeout', obj.ConnectTimeout, ...
                       'ResponseTimeout', obj.ResponseTimeout, 'ConvertResponse', false, 'SavePayload', true);

            Ntry = 1 + IsRead .* obj.MaxRetries;
            for Itry = 1:Ntry
                try
                    Resp = Req.send(Uri, Opts);
                    break
                catch ME
                    if Itry == Ntry
                        rethrow(ME)
                    end
                end
            end

            Text = '';
            % the raw bytes: .Data may be decoded, depending on the content type
            if ~isempty(Resp.Body) && ~isempty(Resp.Body.Payload)
                Text = native2unicode(reshape(Resp.Body.Payload, 1, []), 'UTF-8');
            end
            Code = double(Resp.StatusCode);
            if Code ~= 200
                error('ClickHouseHttp:http', 'HTTP %d: %s', Code, strtrim(Text(1:min(500, numel(Text)))));
            end
        end
    end
end

function V = typedColumn(Text, Type)
    % Text values of one column -> MATLAB class of the ClickHouse type
    % (Nullable numbers become double with NaN for NULL; other types are string)
    Base     = regexprep(Type, '^(?:LowCardinality\()?(?:Nullable\()?(\w+).*$', '$1');
    Nullable = contains(Type, "Nullable(");
    IsNumber = ~isempty(regexp(Base, '^(Float(32|64)|U?Int(8|16|32|64))$', 'once'));
    if ~IsNumber
        V = unescapeTsv(Text);
        if Nullable
            V(Text == "\N") = missing;
        end
    elseif Nullable || Base == "Float64"
        V = str2double(Text);
    elseif Base == "Float32"
        V = single(str2double(Text));
    elseif endsWith(Base, "64")
        % exact: str2double would round integers above 2^53
        if startsWith(Base, "U")
            Format = '%u64';
        else
            Format = '%d64';
        end
        V = zeros(0, 1, char(lower(Base)));
        if ~isempty(Text)
            C = textscan(char(strjoin(Text, newline)), Format);
            V = C{1};
        end
    else
        V = cast(str2double(Text), char(lower(Base)));
    end
end

function S = unescapeTsv(S)
    % Undo the backslash escapes of the TabSeparated format
    for I = reshape(find(contains(S, "\")), 1, [])
        Parts = regexp(char(S(I)), '\\.|[^\\]+', 'match');
        for K = 1:numel(Parts)
            if Parts{K}(1) ~= '\'
                continue
            end
            switch Parts{K}(2)
                case 't', Parts{K} = char(9);
                case 'n', Parts{K} = char(10);
                case 'r', Parts{K} = char(13);
                case 'b', Parts{K} = char(8);
                case 'f', Parts{K} = char(12);
                case '0', Parts{K} = char(0);
                otherwise, Parts{K} = Parts{K}(2);
            end
        end
        S(I) = string([Parts{:}]);
    end
end
