function tests = test_insertArchiveSourceCatalogs2DB
    % DryRun tests of insertArchiveSourceCatalogs2DB on small synthetic visits
    %   No database and no network; needs the INPOP and Time data.
    tests = functiontests(localfunctions);
end

function setupOnce(testCase)
    testCase.assumeNotEmpty(which('inpop21a_TDB_m100_p100_mat_pos_Ear.mat'), 'INPOP data are not installed');
end

function setup(testCase)
    Root = tempname;
    mkdir(Root);
    testCase.addTeardown(@() rmdir(Root, 's'));
    testCase.TestData.Root = Root;
end

function testDryRunFitsVisit(testCase)
    makeVisit(testCase, '101010v1', 'fits');
    [R, LogText] = ingest(testCase);

    testCase.verifyEqual(numel(R), 1);
    testCase.verifyEqual(R.Status, "dry run");
    testCase.verifyEqual([R.Nvisit, R.Nproc], [3, 5]);

    Spec = pipeline.last.insertDB.util.readColumnsCsv(columnsFile, "src_visit");
    testCase.verifyEqual(string(fieldnames(R.Visit)), Spec.Column);
    Classes = replace(Spec.Type, ["Float64", "Float32"], ["double", "single"]);
    testCase.verifyEqual(string(cellfun(@(F) class(R.Visit.(F)), fieldnames(R.Visit), 'UniformOutput',false)), lower(Classes));

    V = R.Visit;
    First = sscanf('1234567890123456789', '%lu');
    testCase.verifyEqual(V.id_coadd, [First; First; First + 1]);                   % exact, from text
    testCase.verifyEqual(V.id_visit_src, uint32([1; 2; 1]));
    testCase.verifyEqual(V.ra, [10; 20; 30]);
    testCase.verifyEqual(V.is_primary, uint8([1; 0; 1]));                          % renamed column
    testCase.verifyEqual(V.upix_hig, uint64([40000000001; 40000000002; 40000000003]));
    testCase.verifyEqual(V.jd, repmat(2461000.5, 3, 1));
    testCase.verifyLessThan(abs(V.bjd(1:2) - V.jd(1:2)), 0.007);
    testCase.verifyTrue(isnan(V.bjd(3)));                                          % no dec
    testCase.verifyEqual(V.poisson_bias_mag, single([1.0857/100; NaN; 1.0857/25]), 'RelTol',single(1e-5));
    testCase.verifyTrue(all(isnan(V.mag_psf)));                                    % not in the catalogue
    testCase.verifyEqual(V.flags, zeros(3, 1, 'uint32'));

    testCase.verifyEqual(R.Proc.id_proc, uint64([11; 11; 11; 12; 12]));
    testCase.verifyEqual(R.Proc.id_proc_src, uint32([1; 2; 3; 1; 2]));

    testCase.verifySubstring(LogText, 'src_visit: 61 columns from columns file');
    testCase.verifySubstring(LogText, 'catalogue column(s) missing in some catalogs');
    testCase.verifySubstring(LogText, 'mag_psf (2)');
    % the epoch photometry correction runs by default (these epochs have no PIPEVER)
    testCase.verifySubstring(LogText, '2 epoch catalogs have no version, also not in the coadd: not corrected');
end

function testMatEpochCataloguesGiveTheSameRows(testCase)
    makeVisit(testCase, '101010v1', 'fits');
    Rfits = ingest(testCase);
    rmdir(fullfile(testCase.TestData.Root, 'proc'), 's');
    makeVisit(testCase, '101010v1', 'mat');
    Rmat = ingest(testCase);

    testCase.verifyEqual(rmfield(Rmat.Proc, 'ingestion_time_jd'), rmfield(Rfits.Proc, 'ingestion_time_jd'));
end

function testMissingIdIsReported(testCase)
    makeVisit(testCase, '101010v1', 'fits', 'NoCoaddId',true);
    [R, LogText] = ingest(testCase);
    testCase.verifyEqual(R.Visit.id_coadd(3), uint64(0));
    testCase.verifySubstring(LogText, '1 catalog(s) without ID_COADD');
end

function testGates(testCase)
    Done = makeVisit(testCase, '101010v1', 'fits');
    writelines(["Injected into last1.src_visit"; "Injected into last1.src_proc"], fullfile(Done, '.ingested'));
    NoStatus = makeVisit(testCase, '111111v1', 'fits');
    delete(fullfile(NoStatus, '.status'));
    Moving = makeVisit(testCase, '121212v1', 'fits');
    writelines("ready-for-transfer", fullfile(Moving, '.status'));
    makeVisit(testCase, '131313v0', 'fits');                          % another reduction

    [R, LogText] = ingest(testCase);
    testCase.verifyEmpty(R);
    testCase.verifySubstring(LogText, '3 visit dirs (v1); 1 dirs of other reductions skipped');
    testCase.verifySubstring(LogText, '1 without .status, 1 transfer not finished, 1 done before');
end

function testExcludeVisits(testCase)
    % listed visits are skipped whatever disk their path names; an entry without
    % <camera>/<yyyy>/<mm>/<dd>/proc/<visit> is an error
    testCase.TestData.Root = fullfile(testCase.TestData.Root, 'LAST.01.01.01', '2026', '11', '04');
    makeVisit(testCase, '101010v1', 'fits');
    makeVisit(testCase, '111111v1', 'fits');
    [R, LogText] = ingest(testCase, 'ExcludeVisits', ...
        ["/bigdata3/projects/last/data/LAST.01.01.01/2026/11/04/proc/111111v1/", ...
         "/bigdata2/projects/last/data/LAST.01.01.02/2026/11/04/proc/101010v1"]);
    testCase.verifyNumElements(R, 1);
    testCase.verifyTrue(endsWith(R.Dir, '101010v1'));
    testCase.verifySubstring(LogText, '1 visit dirs skipped (in ExcludeVisits)');
    testCase.verifyError(@() ingest(testCase, 'ExcludeVisits', {'proc/111111v1'}), ...
                         'insertArchiveSourceCatalogs2DB:excludeVisits');
end

function testOnlyTheMissingTableIsBuilt(testCase)
    Dir = makeVisit(testCase, '101010v1', 'fits');
    writelines("Injected into last1.src_visit", fullfile(Dir, '.ingested'));
    R = ingest(testCase);
    testCase.verifyEmpty(R.Visit);
    testCase.verifyEqual([R.Nvisit, R.Nproc], [0, 5]);
end

function testStampsNameTheRouteTarget(testCase)
    % the default route is the object matcher; the stamps of the "db" route name DbName
    Dir = makeVisit(testCase, '101010v1', 'fits');
    writelines("Injected into last_test.src_visit", fullfile(Dir, '.ingested'));
    [Rmatcher, LogText] = ingest(testCase);
    testCase.verifyEqual([Rmatcher.Nvisit, Rmatcher.Nproc], [3, 5]);
    testCase.verifySubstring(LogText, 'object matcher domain last1');
    Rdb = ingest(testCase, 'Route',"db");
    testCase.verifyEqual([Rdb.Nvisit, Rdb.Nproc], [0, 5]);
end

function testReadErrorSkipsTheVisit(testCase)
    Bad = makeVisit(testCase, '101010v1', 'fits');
    delete(fullfile(Bad, '*proc_Cat_1.fits'));
    makeVisit(testCase, '111111v1', 'fits');
    R = ingest(testCase);
    testCase.verifyTrue(startsWith(R(1).Status, "read error: no epoch catalogues"));
    testCase.verifyEqual(R(2).Status, "dry run");
end

function testVisitWithoutCoaddsIsSkipped(testCase)
    % skipped before reading, counted, and not stamped
    NoCoadd = makeVisit(testCase, '101010v1', 'fits');
    delete(fullfile(NoCoadd, '*coadd_Cat_1.fits'));
    makeVisit(testCase, '111111v1', 'fits');
    [R, LogText] = ingest(testCase);
    testCase.verifyEqual(numel(R), 1);
    testCase.verifyEqual(R.Status, "dry run");
    testCase.verifySubstring(LogText, '0 done before, 1 without coadds');
    testCase.verifyFalse(isfile(fullfile(NoCoadd, '.ingested')));
end

function testSingleCatalogueVisit(testCase)
    % a visit with one coadd and one epoch catalogue gives column vectors
    Dir = makeVisit(testCase, '101010v1', 'fits');
    delete(fullfile(Dir, '*_002_sci_coadd_Cat_1.fits'));
    delete(fullfile(Dir, '*101030.000*proc_Cat_1.fits'));
    R = ingest(testCase);
    testCase.verifyEqual(R.Status, "dry run");
    testCase.verifyEqual([R.Nvisit, R.Nproc], [2, 3]);
    First = sscanf('1234567890123456789', '%lu');
    testCase.verifyEqual(R.Visit.id_coadd, [First; First]);
    testCase.verifyEqual(R.Visit.jd, [2461000.5; 2461000.5]);
    testCase.verifyEqual(R.Proc.id_proc, uint64([11; 11; 11]));
    testCase.verifySize(R.Proc.bjd, [3 1]);
end

function testImageProcRowsAreThoseOfTheImageFunction(testCase)
    % with ImageProcTable the epoch image headers give the rows insertArchiveImageHeaders2DB builds
    makeVisit(testCase, '101010v1', 'fits');
    R = ingest(testCase, 'ImageProcTable',"image_proc_c", 'CorrectEpochPhot',false);
    testCase.verifyEqual([R.Nvisit, R.Nproc, R.NimageProc], [3, 5, 2]);
    Logger = pipeline.last.insertDB.util.ingestLogger('LogDir',tempname(testCase.TestData.Root), 'ChLog',false, 'Console',false);
    RI = pipeline.last.insertDB.insertArchiveImageHeaders2DB(testCase.TestData.Root, 'DryRun',true, 'Tables',"image_proc", 'Logger',Logger);
    testCase.verifyEqual(rmfield(R.ImageProc, 'ingestion_time_jd'), rmfield(RI.Proc, 'ingestion_time_jd'));
end

function testVisitWithoutCoaddsGivesImageRowsOnly(testCase)
    NoCoadd = makeVisit(testCase, '101010v1', 'fits');
    delete(fullfile(NoCoadd, '*coadd_Cat_1.fits'));
    [R, LogText] = ingest(testCase, 'ImageProcTable',"image_proc_c");
    testCase.verifyTrue(R.NoCoadd);
    testCase.verifyEqual([R.Nvisit, R.Nproc, R.NimageProc], [0, 0, 2]);
    testCase.verifyEqual(R.ImageProc.id_coadd, zeros(2, 1, 'uint64'));
    testCase.verifySubstring(LogText, '(no coadds: image headers only)');
    testCase.verifySubstring(LogText, '0 without coadds; 0 coadd + 0 epoch + 2 image header rows (1 visits without coadds)');
end

function testImageProcStamp(testCase)
    % the stamp of the image headers names image_proc, whatever the table; old stamps do not count
    Dir = makeVisit(testCase, '101010v1', 'fits');
    writelines(["Injected into last1.src_visit"; "Injected into last1.src_proc"; "Injected into last_test.image_proc"], fullfile(Dir, '.ingested'));
    R = ingest(testCase, 'ImageProcTable',"image_proc_c");
    testCase.verifyEqual([R.Nvisit, R.Nproc, R.NimageProc], [0, 0, 2]);
    writelines("Corrected epoch headers injected into last_test.image_proc", fullfile(Dir, '.ingested'), 'WriteMode','append');
    [R, LogText] = ingest(testCase, 'ImageProcTable',"image_proc_c");
    testCase.verifyEmpty(R);
    testCase.verifySubstring(LogText, '1 done before');
end

function testDiscussionTextAsSpec(testCase)
    % the frozen columns file and an explicit .csv path give the same tables
    makeVisit(testCase, '101010v1', 'fits');
    A = ingest(testCase);
    B = ingest(testCase, 'Spec',columnsFile);
    testCase.verifyEqual(rmfield(A.Visit, 'ingestion_time_jd'), rmfield(B.Visit, 'ingestion_time_jd'));
end

function testUnknownConnector(testCase)
    testCase.verifyError(@() ingest(testCase, 'Route',"db", 'DbConnector',"odbc"), 'insertArchiveSourceCatalogs2DB:connector');
end

function testStageTimesGoToTheCentralLog(testCase)
    % performance rows of a run, caught by a ChLogger with a stand-in for the server
    makeVisit(testCase, '101010v1', 'fits');
    Sent = containers.Map('KeyType','double', 'ValueType','char');
    function [Ok, Err] = keep(Rows, ~, ~)
        Sent(Sent.Count + 1) = char(Rows);
        Ok = true;
        Err = '';
    end
    Logger = pipeline.last.insertDB.util.ingestLogger('LogDir',testCase.TestData.Root, 'Console',false, 'ChLog',false);
    Logger.ChLog = io.chlog.ChLogger.open('', 'Overrides',struct('client',struct('spool_dir',testCase.TestData.Root)), ...
        'Process','test_insertDB', 'InsertFcn',@keep, 'UseTimer',false);
    testCase.addTeardown(@() Logger.ChLog.close());

    R = pipeline.last.insertDB.insertArchiveSourceCatalogs2DB(testCase.TestData.Root, 'DryRun',true, ...
        'Perf',false, 'Logger',Logger);
    Logger.ChLog.flush();

    Lines = splitlines(strjoin(string(values(Sent)), newline));   % JSON lines of all the batches
    Rows = cellfun(@jsondecode, cellstr(Lines(strlength(strtrim(Lines)) > 0)), 'UniformOutput',false);
    Rows = Rows(cellfun(@(X) ~isempty(X.perf_op), Rows));
    Op = string(cellfun(@(X) X.perf_op, Rows, 'UniformOutput',false));
    for Stage = ["loadEphemeris", "readVisit", "readProc", "convertProc", "bjdProc", "visit", "run"]
        testCase.verifyTrue(any(Op == "insertSourceCatalogs." + Stage), "no row " + Stage);
    end
    Visit = Rows{Op == "insertSourceCatalogs.visit"};
    testCase.verifySubstring(Visit.corr_id, '101010v1');
    testCase.verifyEqual(Visit.attrs.proc_rows, num2str(R.Nproc));
    testCase.verifyGreaterThan(Visit.perf_us, 0);
end

function testUnknownRoute(testCase)
    testCase.verifyError(@() ingest(testCase, 'Route',"ftp"), 'insertArchiveSourceCatalogs2DB:route');
end

% helpers

function File = columnsFile
    File = fullfile(fileparts(which('pipeline.last.insertDB.insertArchiveSourceCatalogs2DB')), 'config', 'src_tables_columns.csv');
end

function [R, LogText] = ingest(testCase, varargin)
    LogDir = tempname(testCase.TestData.Root);
    Logger = pipeline.last.insertDB.util.ingestLogger('LogDir',LogDir, 'ChLog',false, 'Console',false);
    R = pipeline.last.insertDB.insertArchiveSourceCatalogs2DB(testCase.TestData.Root, 'DryRun',true, ...
            'Perf',false, 'Logger',Logger, varargin{:});
    Files   = dir(fullfile(LogDir, '**', '*.log'));
    LogText = '';
    for I = 1:numel(Files)
        LogText = [LogText, fileread(fullfile(Files(I).folder, Files(I).name))]; %#ok<AGROW>
    end
end

function Dir = makeVisit(testCase, Name, EpochForm, Args)
    % One visit dir: 2 coadd catalogues (2 and 1 sources) and 2 epoch catalogues (3 and 2 sources).
    arguments
        testCase
        Name
        EpochForm
        Args.NoCoaddId logical = false
    end
    Dir = fullfile(testCase.TestData.Root, 'proc', Name);
    mkdir(Dir);
    writelines("2026-11-05T03:25:29+00:00 transfered", fullfile(Dir, '.status'));

    Cols = {'RA', 'Dec', 'SN', 'primary', 'upix_hig'};
    Data = [10, 1, 10, 1, 40000000001; 20, 2, -1, 0, 40000000002; 30, NaN, 5, 1, 40000000003];
    Coadd = {Data(1:2,:), Data(3,:)};
    Ids   = ["1234567890123456789", "1234567890123456790"];
    for I = 1:2
        Keys = {'MIDJD', 2461000.5};
        if I == 1 || ~Args.NoCoaddId
            Keys = [Keys; {'ID_COADD', char(Ids(I))}]; %#ok<AGROW>
        end
        File = sprintf('LAST.01.01.01_20261104.101010.000_clear_1_000_001_%03d_sci_coadd_Cat_1.fits', I);
        writeCatalog(fullfile(Dir, File), Cols, Coadd{I}, Keys);
    end

    Names = ["LAST.01.01.01_20261104.101010.000_clear_1_000_001_001_sci_proc_Cat_1.fits"; ...
             "LAST.01.01.01_20261104.101030.000_clear_1_000_002_001_sci_proc_Cat_1.fits"];
    Sets  = {Data, Data(1:2,:)};
    if strcmp(EpochForm, 'fits')
        for I = 1:2
            writeCatalog(fullfile(Dir, char(Names(I))), Cols, Sets{I}, {'MIDJD', 2461000.5 + I/1000; 'ID_PROC', sprintf('%d', 10+I)});
        end
    else
        ProcCat  = struct('Catalog',Sets(:), 'ColNames',{Cols; Cols}, 'ColUnits',{repmat({''}, 1, 5); repmat({''}, 1, 5)});
        ProcHead = cell(2, 1);
        for I = 1:2
            ProcHead{I} = {'FILENAME', char(Names(I)), ''; 'MIDJD', 2461000.5 + I/1000, ''; 'ID_PROC', sprintf('%d', 10+I), ''};
        end
        Base = fullfile(Dir, 'LAST.01.01.01_20261104.101010.000_clear_1_000_001_000_sci_proc_');
        save([Base 'Cat_1.mat'], 'ProcCat');
        save([Base 'Head_1.mat'], 'ProcHead');
    end
end

function writeCatalog(File, Cols, Data, Keys)
    % A catalogue FITS file: the table in HDU 2, the image header in HDU 3
    F = matlab.io.fits.createFile(File);
    Closer = onCleanup(@() matlab.io.fits.closeFile(F));
    Ncol = numel(Cols);
    matlab.io.fits.createTbl(F, 'binary', 0, Cols, repmat({'1D'}, 1, Ncol), repmat({''}, 1, Ncol), 'catalog');
    for I = 1:Ncol
        matlab.io.fits.writeCol(F, I, 1, Data(:,I));
    end
    matlab.io.fits.createImg(F, 'byte_img', []);
    for I = 1:size(Keys, 1)
        matlab.io.fits.writeKey(F, Keys{I,1}, Keys{I,2});
    end
end
