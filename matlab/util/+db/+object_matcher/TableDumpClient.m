%% SYNCED from astro-clickhouse — edit SoT, then re-run sync
%==========================================================================
% Project     : Object Matcher Service
% File        : client_matlab/TableDumpClient.m
% Author      : Chen Tishler
% Created     : 01/12/2026
% Updated     : 01/12/2026
% Description : matlab_table_dump queue client for Object Matcher inserts.
%==========================================================================

classdef TableDumpClient < handle
%TABLEDUMPCLIENT  Publish detection batches to the manager's matlab_table_dump queue.
%
%   The fastest route into the Object Matcher, for MATLAB running on the same
%   machine as the manager. Each insertSources call writes one batch file into
%   <queue root>/<domain>/ with matlab_table_dump.publish and returns; the
%   manager matches and inserts it later. A returned call therefore means
%   "handed over", not "stored in ClickHouse".
%
%   Columns keep their MATLAB types (no db.object_matcher.prepareTable); ra, dec
%   and jd (or timestamp, Unix seconds) are required.
%
%   The queue root is the first existing folder of QueueRoots. By default these
%   are OM_QUEUE_SHM_ROOT (unset: /dev/shm/object_matcher) and then
%   OM_QUEUE_DISK_ROOT (unset: /fastdata/astro-clickhouse/object_matcher/queue);
%   a variable set to empty turns that root off. See
%   docs/operations/MATLAB_TABLE_DUMP_INPUT.md.
%
%   Requires matlab_table_dump on the path. Build its MEX writer once per
%   machine for the highest speed: matlab_table_dump.build_mex
%
%   QUICK START:
%     client = db.object_matcher.TableDumpClient();
%     resp = client.insertSources(tbl, 'RequestId', 'visit-raw123', ...
%                                 'Domain', 'src2b', 'Family', 'visit');
%
%   See also: db.object_matcher.FileDropClient, db.object_matcher.ApiClient

    properties
        Verbose (1,1) logical = false
        LogFile (1,:) char = ''
        Perf (1,1) logical = false
    end


    properties (SetAccess = private)
        QueueRoots (1,:) cell = {}
        Engine (1,:) char = 'm'
        ProducerId (1,:) char = ''
        MaxDepth (1,1) double = 4
        Timeout (1,1) double = Inf
    end


    methods
        function obj = TableDumpClient(varargin)
            % TableDumpClient  Configure the queue and the writer.
            %
            %   Name-value:
            %     QueueRoots - folder or cell of folders, in order of preference.
            %     Engine     - 'auto' (default: 'mex' if built, else 'm'), 'mex' or 'm'.
            %     ProducerId - unique per running producer. Default 'matlab-<process id>'.
            %     MaxDepth   - batches allowed in the queue before publish waits. Default 4.
            %     Timeout    - seconds to wait for space. Default Inf.

            p = inputParser;
            addParameter(p, 'QueueRoots', {}, @(x) ischar(x) || isstring(x) || iscell(x));
            addParameter(p, 'Engine', 'auto', @(x) ischar(x) || isstring(x));
            addParameter(p, 'ProducerId', '', @(x) ischar(x) || isstring(x));
            addParameter(p, 'MaxDepth', 4, @(x) isnumeric(x) && isscalar(x) && x >= 1);
            addParameter(p, 'Timeout', Inf, @(x) isnumeric(x) && isscalar(x) && x >= 0);
            parse(p, varargin{:});

            % Explicit roots, else the manager's environment variables or defaults.
            obj.QueueRoots = cellstr(p.Results.QueueRoots);
            if isempty(p.Results.QueueRoots)
                obj.QueueRoots = [ ...
                    obj.envRoot_('OM_QUEUE_SHM_ROOT', '/dev/shm/object_matcher'), ...
                    obj.envRoot_('OM_QUEUE_DISK_ROOT', '/fastdata/astro-clickhouse/object_matcher/queue')];
            end

            % The MEX writer is faster but optional.
            obj.Engine = lower(char(p.Results.Engine));
            if strcmp(obj.Engine, 'auto')
                obj.Engine = 'm';
                if exist('matlab_table_dump_mex', 'file') == 3
                    obj.Engine = 'mex';
                end
            end

            % Two producers with one id would delete each other's unfinished files.
            obj.ProducerId = char(p.Results.ProducerId);
            if isempty(obj.ProducerId)
                obj.ProducerId = sprintf('matlab-%d', feature('getpid'));
            end
            obj.MaxDepth = p.Results.MaxDepth;
            obj.Timeout = p.Results.Timeout;
        end


        function resp = insertSources(obj, srcTable, varargin)
            % insertSources  Publish one table (or struct of columns) as one queue batch.
            %
            %   Name-value:
            %     RequestId      - required; the batch id is derived from it, so a rerun
            %                      with the same id is recognised by the manager.
            %     Domain         - required; a domain of config/feeders.toml.
            %     Family         - 'visit' (default), 'proc' or 'diff'.
            %     DetectionTable - default: the enabled feeder of the family.
            %     BatchTag       - default: the batch id.
            %     LowercaseColumns - default true.
            %
            %   resp.submit_status is 'submitted', or 'duplicate' when the same batch
            %   is still waiting in the queue. Errors are thrown otherwise.

            p = obj.parseInsertParams_(varargin{:});
            reqId = char(p.Results.RequestId);
            if isempty(reqId)
                error('TableDumpClient:MissingRequestId', 'RequestId is required');
            end
            domain = char(p.Results.Domain);
            if isempty(regexp(domain, '^[A-Za-z0-9_-]+$', 'once'))
                error('TableDumpClient:BadDomain', 'Domain is required: letters, digits, _ and - (got ''%s'')', domain);
            end
            family = lower(char(p.Results.Family));
            if ~ismember(family, {'visit', 'proc', 'diff'})
                error('TableDumpClient:BadFamily', 'Family must be visit, proc or diff (got ''%s'')', family);
            end

            % Check the columns here, as the manager would only report them later.
            prepT0 = tic;
            [columns, nRows] = obj.prepareColumns_(srcTable, p.Results.LowercaseColumns);
            prepareMs = toc(prepT0) * 1000.0;

            % Routing and duplicate protection travel as batch attributes.
            attrs = struct('family', family);
            if ~isempty(char(p.Results.DetectionTable))
                attrs.detection_table = char(p.Results.DetectionTable);
            end
            if ~isempty(char(p.Results.BatchTag))
                attrs.batch_tag = char(p.Results.BatchTag);
            end

            batchId = obj.batchId(reqId);
            root = fullfile(obj.queueRoot_(), domain);
            writeT0 = tic;
            status = 'submitted';
            path = fullfile(root, 'ready', [batchId '.mtd']);
            byteSize = 0;
            try
                [path, info] = matlab_table_dump.publish(root, columns, batchId, ...
                    'ProducerId', obj.ProducerId, 'MaxDepth', obj.MaxDepth, 'Timeout', obj.Timeout, ...
                    'Engine', obj.Engine, 'Attrs', attrs);
                byteSize = info.file_nbytes;
            catch ME
                if ~strcmp(ME.identifier, 'matlab_table_dump:duplicate')
                    rethrow(ME);
                end
                status = 'duplicate';
            end
            writeMs = toc(writeT0) * 1000.0;

            resp = struct('submit_status', status, 'request_id', reqId, 'batch_id', batchId, ...
                'path', path, 'domain', domain, 'rows', nRows);
            resp.timing = struct('prepare_ms', prepareMs, 'write_ms', writeMs, 'handoff_ms', 0, ...
                'bytes', byteSize, 'rows', nRows, 'total_ms', prepareMs + writeMs, 'outcome', status);
            obj.log_(sprintf('%s batch_id=%s rows=%d domain=%s', status, batchId, nRows, domain));
            if obj.Perf
                obj.log_(sprintf(['TableDumpClient perf request_id=%s engine=%s rows=%d ' ...
                    'prepare_ms=%.0f write_ms=%.0f bytes=%d'], reqId, obj.Engine, nRows, ...
                    prepareMs, writeMs, byteSize), true);
            end
        end
    end


    methods (Static)
        function id = batchId(requestId)
            % batchId  Repeatable queue batch id of a request id.
            %
            %   The request id itself when it is a valid batch id. Otherwise the
            %   other characters become '_' and a digest of the request id is
            %   appended, so that different requests cannot get the same batch id.

            requestId = char(requestId);
            id = regexprep(requestId, '[^A-Za-z0-9._-]', '_');
            if strcmp(id, requestId) && numel(id) <= 200
                return;
            end
            md = java.security.MessageDigest.getInstance('SHA-256');
            md.update(unicode2native(requestId, 'UTF-8'));
            digest = typecast(md.digest(), 'uint8');
            suffix = lower(reshape(dec2hex(digest(1:8), 2)', 1, []));
            id = sprintf('%s-%s', id(1:min(end, 183)), suffix);
        end
    end


    methods (Access = private)
        function p = parseInsertParams_(obj, varargin) %#ok<INUSD>
            % parseInsertParams_  Insert name-value parameters.

            p = inputParser;
            addParameter(p, 'RequestId', '', @(x) ischar(x) || isstring(x));
            addParameter(p, 'Domain', '', @(x) ischar(x) || isstring(x));
            addParameter(p, 'Family', 'visit', @(x) ischar(x) || isstring(x));
            addParameter(p, 'DetectionTable', '', @(x) ischar(x) || isstring(x));
            addParameter(p, 'BatchTag', '', @(x) ischar(x) || isstring(x));
            addParameter(p, 'LowercaseColumns', true, @islogical);
            parse(p, varargin{:});
        end


        function [columns, nRows] = prepareColumns_(obj, srcTable, lowercase) %#ok<INUSD>
            % prepareColumns_  Struct of columns with checked names, lengths and coordinates.

            if istable(srcTable)
                srcTable = table2struct(srcTable, 'ToScalar', true);
            end
            if ~isstruct(srcTable) || ~isscalar(srcTable)
                error('TableDumpClient:BadTable', 'Give a table or a scalar struct of columns');
            end

            % Lower case names, without merging two columns into one.
            names = fieldnames(srcTable);
            newNames = names;
            if lowercase
                newNames = lower(names);
            end
            if numel(unique(newNames)) < numel(newNames)
                error('TableDumpClient:DuplicateColumn', 'Column names differ only in case');
            end
            columns = cell2struct(struct2cell(srcTable), newNames, 1);

            if ~all(isfield(columns, {'ra', 'dec'})) || ~any(isfield(columns, {'jd', 'timestamp'}))
                error('TableDumpClient:MissingColumn', 'Columns ra, dec and jd (or timestamp) are required');
            end
            nRows = size(columns.ra, 1);
            if nRows == 0
                error('TableDumpClient:NoRows', 'The table has no rows');
            end
            for name = {'ra', 'dec'}
                values = columns.(name{1});
                if ~isa(values, 'double') || ~all(isfinite(values(:)))
                    error('TableDumpClient:BadCoordinates', 'Column %s must be double without NaN or Inf', name{1});
                end
            end
            if isfield(columns, 'jd') && ~isa(columns.jd, 'double')
                error('TableDumpClient:BadTime', 'Column jd must be double');
            end
        end


        function root = queueRoot_(obj)
            % queueRoot_  First configured queue root that exists.

            found = find(cellfun(@isfolder, obj.QueueRoots), 1);
            if isempty(found)
                error('TableDumpClient:NoQueueRoot', 'No queue root folder exists: %s', ...
                    strjoin(obj.QueueRoots, ', '));
            end
            root = obj.QueueRoots{found};
        end


        function roots = envRoot_(obj, name, default) %#ok<INUSD>
            % envRoot_  Root of an environment variable: unset = default, empty = off.

            if ~isenv(name)
                roots = {default};
            elseif isempty(getenv(name))
                roots = {};
            else
                roots = {getenv(name)};
            end
        end


        function log_(obj, msg, forcePrint)
            % log_  Timestamped line to Verbose console and/or LogFile.

            if nargin < 3
                forcePrint = false;
            end
            if ~forcePrint && ~obj.Verbose && isempty(obj.LogFile)
                return;
            end
            ts = char(datetime('now', 'Format', 'yyyy-MM-dd HH:mm:ss.SSS'));
            line = sprintf('[%s] TableDumpClient: %s\n', ts, msg);
            if obj.Verbose || forcePrint
                fprintf('%s', line);
            end
            if ~isempty(obj.LogFile)
                fid = fopen(obj.LogFile, 'a');
                if fid >= 0
                    fprintf(fid, '%s', line);
                    fclose(fid);
                end
            end
        end
    end
end
