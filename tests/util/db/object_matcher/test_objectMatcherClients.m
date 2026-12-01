function tests = test_objectMatcherClients
    % The three db.object_matcher clients, offline: no service and no database
    %   File drop and table dump write into temporary folders; the HTTP client
    %   gets an unreachable address, so it saves to a temporary outbox.
    tests = functiontests(localfunctions);
end

function setup(testCase)
    Root = tempname;
    mkdir(Root);
    testCase.addTeardown(@() rmdir(Root, 's'));
    testCase.TestData.Root = Root;
    % the HTTP client keeps its outbox under ASTROPACK_DATA_PATH
    Old = getenv('ASTROPACK_DATA_PATH');
    setenv('ASTROPACK_DATA_PATH', Root);
    testCase.addTeardown(@() setenv('ASTROPACK_DATA_PATH', Old));
end

function testSameValuesThroughAllRoutes(testCase)
    T = sampleTable;
    [Dump, Drop] = deal(dumpClient(testCase), dropClient(testCase));
    Api = db.object_matcher.ApiClient('http://127.0.0.1:9', '', 5);

    Rd = Dump.insertSources(T, 'RequestId','visit-1', 'Domain','src2b');
    Rf = Drop.insertSources(T, 'RequestId','visit-1');
    Ra = Api.insertSources(T, 'RequestId','visit-1');

    testCase.verifyEqual({Rd.submit_status, Rf.submit_status, Ra.submit_status}, ...
                         {'submitted', 'submitted', 'saved_offline'});
    testCase.verifyTrue(Ra.queued);

    FromDump = matlab_table_dump.read(Rd.path);
    FromDrop = parquetread(Rf.parquet_path);
    Outbox   = dir(fullfile(testCase.TestData.Root, 'sources', 'outbox', 'pending', '*', 'payload.parquet'));
    testCase.assertNumElements(Outbox, 1);
    FromApi  = parquetread(fullfile(Outbox.folder, Outbox.name));
    for Name = ["ra", "dec", "jd", "mag", "id_proc", "flags"]
        Expected = T.(upperName(T, Name));
        testCase.verifyEqual(FromDump.(Name), Expected, char(Name));             % same type and value
        testCase.verifyEqual(double(FromDrop.(Name)), double(Expected), char(Name));
        testCase.verifyEqual(double(FromApi.(Name)), double(Expected), char(Name));
    end
    testCase.verifyClass(FromDump.id_proc, 'uint64');
    testCase.verifyEqual(FromDrop.id_proc, int64(T.ID_PROC));                    % Parquet routes: int64
end

function testTableDumpBatchAndAttributes(testCase)
    Client = dumpClient(testCase);
    R = Client.insertSources(sampleTable, 'RequestId','LAST/visit 1', 'Domain','src2b', 'Family','proc', ...
                             'DetectionTable','last2.proc_x', 'BatchTag','tag1');
    testCase.verifyEqual(string(R.path), string(fullfile(testCase.TestData.Root, 'queue', 'src2b', 'ready', [R.batch_id '.mtd'])));
    testCase.verifyMatches(R.batch_id, '^LAST_visit_1-[0-9a-f]{16}$');
    [~, Info] = matlab_table_dump.read(R.path);
    testCase.verifyEqual(string({Info.attrs.family, Info.attrs.detection_table, Info.attrs.batch_tag}), ...
                         ["proc", "last2.proc_x", "tag1"]);
    % the same request again, while the first batch still waits
    Again = Client.insertSources(sampleTable, 'RequestId','LAST/visit 1', 'Domain','src2b');
    testCase.verifyEqual(Again.submit_status, 'duplicate');
end

function testBatchIdsAreRepeatableAndDistinct(testCase)
    Id = @db.object_matcher.TableDumpClient.batchId;
    testCase.verifyEqual(Id('visit-1.src'), 'visit-1.src');
    testCase.verifyEqual(Id('a/b'), Id('a/b'));
    testCase.verifyNotEqual(Id('a/b'), Id('a b'));
    testCase.verifyNotEqual(Id([repmat('x', 1, 300) '1']), Id([repmat('x', 1, 300) '2']));
    testCase.verifyLessThanOrEqual(numel(Id(repmat('x', 1, 300))), 200);
end

function testTableDumpRejectsBadInput(testCase)
    Client = dumpClient(testCase);
    T = sampleTable;
    Send = @(T, varargin) Client.insertSources(T, 'RequestId','r', 'Domain','src2b', varargin{:});
    testCase.verifyError(@() Client.insertSources(T, 'Domain','src2b'), 'TableDumpClient:MissingRequestId');
    testCase.verifyError(@() Client.insertSources(T, 'RequestId','r'), 'TableDumpClient:BadDomain');
    testCase.verifyError(@() Send(T, 'Family','other'), 'TableDumpClient:BadFamily');
    testCase.verifyError(@() Send(removevars(T, 'JD')), 'TableDumpClient:MissingColumn');
    testCase.verifyError(@() Send(T([],:)), 'TableDumpClient:NoRows');
    Bad = T;  Bad.Dec(2) = NaN;
    testCase.verifyError(@() Send(Bad), 'TableDumpClient:BadCoordinates');
    None = db.object_matcher.TableDumpClient('QueueRoots',fullfile(testCase.TestData.Root,'absent'));
    testCase.verifyError(@() None.insertSources(T, 'RequestId','r', 'Domain','src2b'), 'TableDumpClient:NoQueueRoot');
end

function testQueueRootOrder(testCase)
    Absent  = fullfile(testCase.TestData.Root, 'absent');
    Present = fullfile(testCase.TestData.Root, 'disk');
    mkdir(Present);
    Client = db.object_matcher.TableDumpClient('QueueRoots',{Absent, Present});
    R = Client.insertSources(sampleTable, 'RequestId','r', 'Domain','src2b');
    testCase.verifyTrue(startsWith(R.path, Present));
end

% helpers

function T = sampleTable
    T = table([10.5; 20.25; 30], [1; -2; 3], [2461000.5; 2461000.6; 2461000.7], single([15; 16.5; 17]), ...
              uint64([2273744772189930042; 2273744772189930043; 5]), uint32([0; 7; 4000000000]), ...
              'VariableNames', {'RA', 'Dec', 'JD', 'MAG', 'ID_PROC', 'FLAGS'});
end

function Name = upperName(T, Lower)
    Name = T.Properties.VariableNames{strcmpi(T.Properties.VariableNames, Lower)};
end

function Client = dumpClient(testCase)
    Queue = fullfile(testCase.TestData.Root, 'queue');
    if ~isfolder(Queue), mkdir(Queue); end
    Client = db.object_matcher.TableDumpClient('QueueRoots',Queue);
end

function Client = dropClient(testCase)
    Data = fullfile(testCase.TestData.Root, 'incoming');
    Jobs = fullfile(testCase.TestData.Root, 'jobs');
    mkdir(Data);
    mkdir(fullfile(Jobs, 'pending'));
    Client = db.object_matcher.FileDropClient('DataDir',Data, 'JobsDir',Jobs);
end
