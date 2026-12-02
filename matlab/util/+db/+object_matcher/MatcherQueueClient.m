%% SYNCED from astro-clickhouse — edit SoT, then re-run sync
%==========================================================================
% Project     : Object Matcher
% Filename    : client_matlab/MatcherQueueClient.m
% Author      : Chen Tishler
% Created     : 30/11/2026
% Modified    : 01/12/2026
% Description : Folder-queue client: validate a source table, publish it, wait for the result
%==========================================================================

classdef MatcherQueueClient < handle
    %MATCHERQUEUECLIENT  Send src_visit / src_proc tables to the object matcher through its folder queues.
    %
    %   client = MatcherQueueClient('last1');
    %   result = client.publishAndWait('src_visit', TV);   % TV: table or struct of column vectors
    %   fprintf('%s: %d new, %d matched, %d unmatched\n', result.status, result.n_new, ...
    %           result.n_matched, result.n_unmatched);
    %
    %   Or publish now and collect the answer later:
    %       info   = client.publish('src_proc', TP);
    %       result = client.waitResult(info, 'Timeout', 900);
    %
    %   The manager (scripts/run_manager.sh) must run with the domain in OM_QUEUE_DOMAINS: it
    %   creates <root>/<domain>, takes batches from /dev/shm/object_matcher first and
    %   /fastdata/astro-clickhouse/object_matcher/queue second, and writes one result file per
    %   batch. Columns are validated and cast against schemas/<table>.json (generated from the
    %   sql/pipeline1 masters). Python twin: client/queue_client.py.
    %
    %   Constructor options (Name,Value):
    %     'Queue'          'auto' (default: shm while it has room, else disk) | 'shm' | 'disk'
    %     'ShmRoot'        '/dev/shm/object_matcher'
    %     'DiskRoot'       '/fastdata/astro-clickhouse/object_matcher/queue'
    %     'ProducerId'     'matlab-<pid>'; unique per running producer
    %     'MaxDepth'       8 batches waiting per folder before publish waits / uses disk
    %     'PublishTimeout' 600 s to wait for room before an error
    %     'MinShmFreeBytes' 2 GiB kept free in shared memory ('auto' only)
    %     'Strict'         true: exactly the producer columns of the table; false: only ra, dec, jd
    %                      required, unknown columns dropped with a warning
    %     'Engine'         'auto' (mex when built, else m) | 'mex' | 'm'
    %     'SchemaDir'      schemas folder beside this file
    %
    %   result fields: batch_id, status ('completed' | 'duplicate' | 'failed'), n_rows, n_new,
    %   n_matched, n_unmatched, elapsed_ms, resolve_ms, insert_ms, detection_table, queue,
    %   duplicate_reason, error, ... (service/queue_results.py).
    %
    %   Publishing the same table again is answered 'duplicate' and stores nothing; different
    %   data under the same batch id is rejected.

    properties (SetAccess = private)
        Domain          char
        Queue           char
        ShmRoot         char
        DiskRoot        char
        ProducerId      char
        MaxDepth        double
        PublishTimeout  double
        MinShmFreeBytes double
        Strict          logical
        Engine          char
        SchemaDir       char
    end

    methods
        function obj = MatcherQueueClient(domain, varargin)
            %MATCHERQUEUECLIENT  Create a publisher for one domain (default 'last1').
            if nargin < 1 || isempty(domain)
                domain = 'last1';
            end
            here = fileparts(mfilename('fullpath'));
            Defaults = struct('Queue', 'auto', 'ShmRoot', '/dev/shm/object_matcher', ...
                'DiskRoot', '/fastdata/astro-clickhouse/object_matcher/queue', ...
                'ProducerId', sprintf('matlab-%d', feature('getpid')), 'MaxDepth', 8, ...
                'PublishTimeout', 600, 'MinShmFreeBytes', 2 * 2^30, 'Strict', true, ...
                'Engine', 'auto', 'SchemaDir', fullfile(here, 'schemas'));
            O = parseOptions(Defaults, varargin);

            % The batch library of this repository; in AstroPack it is already on the path.
            if isempty(which('matlab_table_dump.publish'))
                addpath(fullfile(here, '..', 'matlab_table_dump', 'matlab'));
            end

            obj.Domain = char(domain);
            obj.Queue = validatestring(char(O.Queue), {'auto', 'shm', 'disk'});
            obj.ShmRoot = char(O.ShmRoot);
            obj.DiskRoot = char(O.DiskRoot);
            obj.ProducerId = char(O.ProducerId);
            obj.MaxDepth = O.MaxDepth;
            obj.PublishTimeout = O.PublishTimeout;
            obj.MinShmFreeBytes = O.MinShmFreeBytes;
            obj.Strict = logical(O.Strict);
            obj.SchemaDir = char(O.SchemaDir);
            engine = validatestring(char(O.Engine), {'auto', 'mex', 'm'});
            if strcmp(engine, 'auto')
                if exist('matlab_table_dump_mex', 'file') == 3
                    engine = 'mex';
                else
                    engine = 'm';
                end
            end
            obj.Engine = engine;
        end


        function columns = prepare(obj, tableName, data)
            %PREPARE  Validate and cast a producer table; returns a struct of columns in table order.
            schema = obj.loadSchema(tableName, obj.SchemaDir);
            columns = obj.prepareColumns(schema, data, obj.Strict);
        end


        function info = publish(obj, tableName, data, varargin)
            %PUBLISH  Validate data against tableName and put it into a queue as one batch.
            %   Options: 'BatchId' (default: deterministic from the data), 'Queue' ('auto'|'shm'|'disk').
            %   info: batch_id, table, queue, root, path, n_rows, previous_finished_at, write (the
            %   statistics of matlab_table_dump.publish: file_nbytes, seconds, wait_seconds, ...).
            O = parseOptions(struct('BatchId', '', 'Queue', obj.Queue), varargin);
            schema = obj.loadSchema(tableName, obj.SchemaDir);
            columns = obj.prepareColumns(schema, data, obj.Strict);
            batchId = char(O.BatchId);
            if isempty(batchId)
                batchId = obj.batchId(columns, schema);
            end

            names = fieldnames(columns);
            nbytes = 0;
            for k = 1:numel(names)
                x = columns.(names{k}); %#ok<NASGU>
                w = whos('x');
                nbytes = nbytes + w.bytes;
            end
            name = obj.chooseQueue(validatestring(char(O.Queue), {'auto', 'shm', 'disk'}), nbytes);
            root = obj.domainRoot(name);

            % A batch id may wait in only one folder at a time.
            ready = obj.readyQueues();
            for k = 1:numel(ready)
                if matlab_table_dump.internal.batch_exists(obj.domainRoot(ready{k}), batchId)
                    error('MatcherQueueClient:duplicate', 'Batch %s is already waiting in the %s queue.', ...
                        batchId, ready{k});
                end
            end
            % Remove an old answer; if that is not allowed, remember it so waitResult skips it.
            previous = '';
            for k = 1:numel(ready)
                file = fullfile(obj.domainRoot(ready{k}), 'results', [batchId '.json']);
                if isfile(file)
                    old = readResult(file);
                    state = warning('off', 'MATLAB:DELETE:Permission');
                    delete(file);
                    warning(state);
                    if isfile(file) && ~isempty(old)
                        previous = old.finished_at;
                    end
                end
            end

            % Checksums make a repeated publish of the same data a duplicate, not a conflict.
            [~, writeInfo] = matlab_table_dump.publish(root, columns, batchId, 'ProducerId', obj.ProducerId, ...
                'MaxDepth', obj.MaxDepth, 'Timeout', obj.PublishTimeout, 'Engine', obj.Engine, ...
                'Checksum', true, 'Attrs', struct('family', schema.family));
            info = struct('batch_id', batchId, 'table', char(tableName), 'queue', name, 'root', root, ...
                'path', fullfile(root, 'ready', [batchId '.mtd']), 'n_rows', numel(columns.jd), ...
                'previous_finished_at', previous, 'write', writeInfo);
        end


        function result = waitResult(obj, publication, varargin)
            %WAITRESULT  Wait for the manager's answer to a publish info struct (or a batch id).
            %   Options: 'Timeout' 600 s, 'Poll' 0.05 s, 'ErrorOnFailure' true.
            O = parseOptions( ...
                struct('Timeout', 600, 'Poll', 0.05, 'ErrorOnFailure', true), varargin);
            if isstruct(publication)
                batchId = publication.batch_id;
                roots = {publication.root};
                previous = publication.previous_finished_at;
            else
                batchId = char(publication);
                ready = obj.readyQueues();
                roots = cellfun(@(n) obj.domainRoot(n), ready, 'UniformOutput', false);
                previous = '';
            end
            clock = tic;
            while true
                for k = 1:numel(roots)
                    file = fullfile(roots{k}, 'results', [batchId '.json']);
                    if ~isfile(file)
                        continue
                    end
                    result = readResult(file);
                    if isempty(result) || strcmp(result.finished_at, previous)
                        continue
                    end
                    if strcmp(result.status, 'failed') && O.ErrorOnFailure
                        error('MatcherQueueClient:batchFailed', 'Batch %s failed: %s', batchId, result.error);
                    end
                    return
                end
                if toc(clock) >= O.Timeout
                    where = cellfun(@(r) [r ': ' whereIs(r, batchId)], roots, ...
                        'UniformOutput', false);
                    error('MatcherQueueClient:timeout', 'No result for batch %s after %g s - %s', ...
                        batchId, O.Timeout, strjoin(where, '; '));
                end
                pause(O.Poll);
            end
        end


        function [result, info] = publishAndWait(obj, tableName, data, varargin)
            %PUBLISHANDWAIT  publish() followed by waitResult(); takes the options of both.
            publishArgs = {};
            waitArgs = {};
            for k = 1:2:numel(varargin)
                if any(strcmpi(char(varargin{k}), {'BatchId', 'Queue'}))
                    publishArgs = [publishArgs, varargin(k:k + 1)]; %#ok<AGROW>
                else
                    waitArgs = [waitArgs, varargin(k:k + 1)]; %#ok<AGROW>
                end
            end
            info = obj.publish(tableName, data, publishArgs{:});
            result = obj.waitResult(info, waitArgs{:});
        end
    end

    methods (Access = private)
        function root = domainRoot(obj, name)
            %DOMAINROOT  <shm or disk root>/<domain>.
            if strcmp(name, 'shm')
                base = obj.ShmRoot;
            else
                base = obj.DiskRoot;
            end
            if isempty(base)
                root = '';
            else
                root = fullfile(base, obj.Domain);
            end
        end


        function names = readyQueues(obj)
            %READYQUEUES  Queues whose folders the manager has created (shm first).
            names = {};
            for candidate = {'shm', 'disk'}
                root = obj.domainRoot(candidate{1});
                if ~isempty(root) && isfolder(fullfile(root, 'ready')) && isfolder(fullfile(root, 'results'))
                    names{end + 1} = candidate{1}; %#ok<AGROW>
                end
            end
        end


        function name = chooseQueue(obj, wanted, nbytes)
            %CHOOSEQUEUE  Folder of one batch; fails when the manager never prepared one.
            ready = obj.readyQueues();
            if ~strcmp(wanted, 'auto')
                if ~any(strcmp(wanted, ready))
                    error('MatcherQueueClient:noQueue', ['No %s queue folder %s: start the object matcher ' ...
                        'manager with domain ''%s'' in OM_QUEUE_DOMAINS.'], wanted, obj.domainRoot(wanted), obj.Domain);
                end
                name = wanted;
                return
            end
            if isempty(ready)
                error('MatcherQueueClient:noQueue', ['No queue folder for domain ''%s'' under %s or %s: start ' ...
                    'the object matcher manager with this domain in OM_QUEUE_DOMAINS.'], ...
                    obj.Domain, obj.ShmRoot, obj.DiskRoot);
            end
            % RAM while the batch fits with room to spare and the folder is not backed up.
            if any(strcmp('shm', ready))
                if ~any(strcmp('disk', ready))
                    name = 'shm';
                    return
                end
                free = Inf;
                if usejava('jvm')
                    free = double(javaObject('java.io.File', obj.domainRoot('shm')).getUsableSpace());
                end
                if free > 2 * nbytes + obj.MinShmFreeBytes && ...
                        matlab_table_dump.depth(obj.domainRoot('shm')) < obj.MaxDepth
                    name = 'shm';
                    return
                end
            end
            name = 'disk';
        end
    end

    methods (Static)
        function schema = loadSchema(tableName, schemaDir)
            %LOADSCHEMA  Column schema of one table (schemas/<table>.json).
            if nargin < 2
                schemaDir = fullfile(fileparts(mfilename('fullpath')), 'schemas');
            end
            file = fullfile(char(schemaDir), [char(tableName) '.json']);
            if ~isfile(file)
                error('MatcherQueueClient:unknownTable', 'Unknown table ''%s'' (no %s).', char(tableName), file);
            end
            schema = jsondecode(fileread(file));
        end


        function out = prepareColumns(schema, data, strict)
            %PREPARECOLUMNS  Check names and cast every column; never changes a value silently.
            if nargin < 3
                strict = true;
            end
            if istable(data)
                names = data.Properties.VariableNames;
            elseif isstruct(data) && isscalar(data)
                names = fieldnames(data)';
            else
                error('MatcherQueueClient:badInput', 'The data must be a table or a scalar struct of columns.');
            end
            columns = {schema.columns.name};
            types = {schema.columns.type};
            tableName = schema.table;

            % ClickHouse names are case-sensitive: a name differing only in case is a mistake.
            for k = 1:numel(names)
                if ~any(strcmp(names{k}, columns))
                    hit = find(strcmpi(names{k}, columns), 1);
                    if ~isempty(hit)
                        error('MatcherQueueClient:columnCase', ...
                            '%s: column names are case-sensitive: %s (column is %s).', tableName, names{k}, columns{hit});
                    end
                end
            end
            required = reshape(schema.required, 1, []);
            absent = setdiff(required, names, 'stable');
            if ~isempty(absent)
                error('MatcherQueueClient:missingColumns', '%s: required columns missing: %s.', tableName, ...
                    strjoin(absent, ', '));
            end
            missing = setdiff(columns, names, 'stable');
            unknown = setdiff(names, columns, 'stable');
            if strict && (~isempty(missing) || ~isempty(unknown))
                error('MatcherQueueClient:columns', ['%s: columns differ from the table; missing: [%s]; ' ...
                    'not columns of the table or owned by the matcher: [%s].'], tableName, ...
                    strjoin(missing, ', '), strjoin(unknown, ', '));
            end
            if ~isempty(unknown)
                warning('MatcherQueueClient:unknownColumns', '%s: columns not sent: %s', tableName, strjoin(unknown, ', '));
            end
            % A position or time that arrives as single has already lost its precision (jd to 0.25 day).
            for k = 1:numel(required)
                if isa(data.(required{k}), 'single')
                    error('MatcherQueueClient:singlePosition', '%s: %s must be double, not single.', ...
                        tableName, required{k});
                end
            end

            out = struct();
            nRows = [];
            for k = 1:numel(columns)
                name = columns{k};
                if ~any(strcmp(name, names))
                    continue
                end
                value = castOneColumn(name, data.(name), types{k});
                if isempty(nRows)
                    nRows = numel(value);
                elseif numel(value) ~= nRows
                    error('MatcherQueueClient:rowMismatch', '%s: column %s has %d rows, expected %d.', ...
                        tableName, name, numel(value), nRows);
                end
                out.(name) = value;
            end
            if nRows == 0
                error('MatcherQueueClient:noRows', '%s: the table has no rows.', tableName);
            end
        end


        function value = castColumn(name, value, chType)
            %CASTCOLUMN  One column as the MATLAB class of its ClickHouse type.
            value = castOneColumn(name, value, chType);
        end


        function id = batchId(columns, schema)
            %BATCHID  Deterministic batch id: earliest jd, table, row count, CRC-32 of the detection keys.
            %   columns: the output of prepareColumns. Equal to default_batch_id in the Python client.
            jd = columns.jd;
            finite = jd(isfinite(jd));
            if isempty(finite)
                first = 0;
            else
                first = min(finite);
            end
            keys = {schema.image_id, schema.source_id};
            if ~all(isfield(columns, keys))
                keys = {'ra', 'dec'};      % non-strict tables without the key columns
            end
            bytes = [typecast(columns.(keys{1})(:), 'uint8'); typecast(columns.(keys{2})(:), 'uint8')];
            crc = matlab_table_dump.internal.crc32(bytes);
            id = sprintf('jd%013.5f_%s_n%d_%08x', first, schema.table, numel(jd), crc);
        end
    end
end


% Local functions rather than private static methods: they need no class name, which differs between this
% repository (MatcherQueueClient) and AstroPack (db.object_matcher.MatcherQueueClient).

function value = castOneColumn(name, value, chType)
    %CASTONECOLUMN  One column as the MATLAB class of its ClickHouse type.
    switch chType
        case 'Float32'
            target = 'single';
        case 'Float64'
            target = 'double';
        case {'UInt8', 'UInt16', 'UInt32', 'UInt64', 'Int8', 'Int16', 'Int32', 'Int64'}
            target = lower(chType);
        otherwise
            error('MatcherQueueClient:type', 'Column %s: unsupported ClickHouse type %s.', name, chType);
    end
    if ~(isnumeric(value) || islogical(value)) || ~isreal(value) || issparse(value)
        error('MatcherQueueClient:notNumeric', 'Column %s: expected real numbers for %s, got %s.', ...
            name, chType, class(value));
    end
    if ~(iscolumn(value) || isempty(value))
        error('MatcherQueueClient:shape', 'Column %s: expected an N-by-1 column, got %s.', ...
            name, mat2str(size(value)));
    end
    if isa(value, target)
        return
    end
    if any(strcmp(target, {'single', 'double'}))
        value = cast(value, target);
        return
    end

    % Integer column: the values must be whole numbers inside the type's range.
    if isfloat(value)
        if ~all(isfinite(value))
            error('MatcherQueueClient:notFinite', 'Column %s: NaN/Inf cannot be stored in %s.', name, chType);
        end
        if any(value ~= floor(value))
            error('MatcherQueueClient:notInteger', 'Column %s: non-integer values for %s.', name, chType);
        end
        % A float holds integers exactly only up to flintmax (2^24 single, 2^53 double).
        wide = any(strcmp(target, {'uint64', 'int64'}));
        if (wide || isa(value, 'single')) && any(abs(value) >= flintmax(class(value)))
            error('MatcherQueueClient:precision', ...
                'Column %s: %s cannot hold these %s values exactly; pass an integer array.', ...
                name, class(value), chType);
        end
        if any(value < double(intmin(target))) || any(value > double(intmax(target)))
            error('MatcherQueueClient:range', 'Column %s: values outside the range of %s.', name, chType);
        end
        value = cast(value, target);
    else
        converted = cast(value, target);
        if ~isequal(cast(converted, class(value)), value)
            error('MatcherQueueClient:range', 'Column %s: values outside the range of %s.', name, chType);
        end
        value = converted;
    end
end


function out = parseOptions(defaults, args)
    %PARSEOPTIONS  Name,Value pairs over a struct of defaults.
    out = defaults;
    if mod(numel(args), 2) ~= 0
        error('MatcherQueueClient:badOption', 'Options must be Name,Value pairs.');
    end
    names = fieldnames(defaults);
    for k = 1:2:numel(args)
        hit = find(strcmpi(names, char(args{k})), 1);
        if isempty(hit)
            error('MatcherQueueClient:badOption', 'Unknown option ''%s''.', char(args{k}));
        end
        out.(names{hit}) = args{k + 1};
    end
end


function result = readResult(file)
    %READRESULT  Decoded result file, or [] if it vanished meanwhile.
    try
        result = jsondecode(fileread(file));
    catch
        result = [];
    end
end


function text = whereIs(root, batchId)
    %WHEREIS  Human readable position of a batch, for the timeout message.
    name = [batchId '.mtd'];
    if isfile(fullfile(root, 'ready', name))
        text = 'still in ready/ (is the manager running?)';
    elseif ~isempty(dir(fullfile(root, 'inflight', '*', name)))
        text = 'in flight (being processed or retried; see the manager log)';
    elseif isfile(fullfile(root, 'failed', name))
        text = 'in failed/ (see the .error.txt beside it)';
    else
        text = 'no longer in the queue and without a result file';
    end
end
