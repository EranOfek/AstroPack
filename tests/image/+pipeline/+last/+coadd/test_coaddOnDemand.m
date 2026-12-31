function tests = test_coaddOnDemand
    % Unit tests for pipeline.last.coadd.coaddOnDemand.
    %
    % The database is a structure whose query function returns the crops of
    % two visits; buildRefImages is replaced by a function that returns a
    % synthetic coadd on the given pixel grid and records its arguments.
    % Tested: the grid window and the cut, the visit selection by the circle,
    % the filter sent to buildRefImages, the zero point, the files and the
    % summary, a list of image IDs, and bad options.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testCutAndHeader(testCase)
    % built at 1716 pix on the grid, cut to the requested size around the position
    S   = testCase.TestData;
    Req = S.Req;
    Req.params = struct('size_pix',600);
    R   = run(S, Req, 25.1);
    A   = R.Info.Args;

    testCase.verifyEqual([A.Naxis1 A.Naxis2], [1716 1716], 'The build window must be 1716 pix.');
    testCase.verifyEqual(A.RefWCS.CRPIX, R.Window.WCS.CRPIX, 'The build must use the window WCS.');
    testCase.verifyEqual(A.MinCoverage, 0, 'Visits covering part of the window must be used.');
    testCase.verifyEqual(string(A.StackMethod), "wrobust", 'wrobust is the default.');
    testCase.verifyEqual(size(R.Coadd.Image), [600 600], 'The output must be cut to size_pix.');
    [X, Y] = R.Coadd.WCS.sky2xy(Req.ra_deg, Req.dec_deg);
    testCase.verifyLessThanOrEqual(abs([X Y] - 301), 0.5 + 1e-6, 'The position must be at the central pixel.');
    XY = R.Coadd.CatData.getXY;
    testCase.verifyTrue(all(XY(:)>=0.5 & XY(:)<=600.5), 'The catalog must be cut to the output.');
    testCase.verifyEqual(sum(hypot(XY(:,1)-301, XY(:,2)-301) < 1e-6), 1, 'The source at the central build pixel must be at the central output pixel.');

    H = R.Coadd.HeaderData;
    testCase.verifyEqual(H.getVal('LEVEL'), 'coadd', 'LEVEL must be coadd.');
    testCase.verifyTrue(isnan(H.getVal('ID_REF')), 'ID_REF must be removed.');
    testCase.verifyEqual(H.getVal('GRIDCELL'), 101, 'The grid cell must be recorded.');
    testCase.verifyEqual(H.getVal('ZPSOURCE'), 'calib', 'Own calibration.');
    testCase.verifyEqual(H.getVal('JOBID'), char(S.JobId), 'The job ID must be in the header.');
end

function testVisitFilter(testCase)
    % both visits cover the position; the filter names them by their keys
    S = testCase.TestData;
    R = run(S, S.Req, 25.1);
    F = string(R.Info.Args.QueryFilter);

    testCase.verifyEqual(height(R.Selection.Visits), 2, 'Both visits contain the position.');
    testCase.verifyEqual(R.Selection.Visits.camnum, [2; 1], 'The sharpest visit first.');
    testCase.verifyTrue(startsWith(F, "(mountnum, camnum, diryear, dirmon, dirday, subdir) IN ("), 'The filter must select the visits.');
    testCase.verifyTrue(contains(F, "'000001v1'") && contains(F, "'000002v1'"), 'Both visits must be in the filter.');
    testCase.verifyFalse(contains(F, "id_coadd"), 'No crop list without image IDs.');
end

function testRadiusCoverage(testCase)
    % a visit whose crop does not cover the whole circle is rejected; the size grows with the radius
    S   = testCase.TestData;
    Req = S.Req;
    Req.params = struct('radius',120, 'size_pix',100, 'max_fwhm',2.8);
    R   = run(S, Req, 25.1);

    testCase.verifyEqual(R.Selection.RejectedCoverage, 1, 'The small crop does not cover the circle.');
    testCase.verifyEqual(R.Selection.RejectedFWHM, 0, 'The remaining visit passes the FWHM limit.');
    testCase.verifyEqual(R.Selection.Visits.camnum, 2, 'Only the visit that covers the circle.');
    testCase.verifyEqual(size(R.Coadd.Image), [192 192], 'The output must be at least 2*radius wide.');

    Req.params.max_fwhm = 2;
    R = run(S, Req, 25.1);
    testCase.verifyEqual([R.Selection.RejectedFWHM, height(R.Selection.Visits)], [1 0], 'The FWHM limit applies per visit.');
    testCase.verifyEqual(R.Nepoch, 0, 'No visit, no coadd.');
end

function testZeroPointFallback(testCase)
    % no own calibration: 25 from the input scaling for wrobust, none for rproper
    S = testCase.TestData;
    R = run(S, S.Req, NaN);
    F = R.Coadd.CatData.getCol({'FLUX_PSF','MAG_PSF'});

    testCase.verifyEqual(R.ZPSource, "input", 'wrobust falls back to the input zero point.');
    testCase.verifyEqual(R.Coadd.HeaderData.getVal('PT_ZP'), 25, 'PT_ZP must be 25.');
    testCase.verifyEqual(F(:,2), 25 - 2.5.*log10(F(:,1)), 'AbsTol',1e-9, 'Magnitudes from the zero point.');
    testCase.verifyTrue(any(contains(string(R.Warnings), "calibration of the coadd failed")), 'A warning.');

    Req = S.Req;
    Req.params = struct('stack_method','rproper');
    R = run(S, Req, NaN);
    testCase.verifyEqual(R.ZPSource, "none", 'rproper has no fallback.');
    testCase.verifyTrue(all(isnan(R.Coadd.CatData.getCol('MAG_PSF'))), 'No magnitudes without a zero point.');
end

function testFilesAndSummary(testCase)
    % the files named by the job, the catalog table and the summary
    S   = testCase.TestData;
    R   = run(S, S.Req, 25.1);
    Out = string(S.Req.output_dir);
    Exp = fullfile(Out, S.JobId + ["_Image.fits"; "_Mask.fits"; "_PSF.fits"; "_Cat.parquet"; ".json"]);

    testCase.verifyEqual(R.Files, Exp, 'The files must be named by the job.');
    testCase.verifyTrue(all(isfile(R.Files)), 'The files must exist.');
    testCase.verifyEqual(height(parquetread(R.Files(4))), R.Coadd.CatData.sizeCatalog, 'The catalog table must hold the catalog.');
    J = jsondecode(fileread(R.Files(5)));
    testCase.verifyEqual(J.nepoch, 2, 'The summary must give the number of visits.');
    testCase.verifyEqual(J.grid_cell, 101, 'The summary must give the grid cell.');
    testCase.verifyEqual(J.covered_fraction, 1, 'The synthetic coadd covers the whole image.');
    testCase.verifyFalse(any(contains(string(J.warnings), "difference image")), 'No diff warning with the default products.');

    Req = S.Req;
    Req.params = struct('products',{{'image'}}, 'output_format','csv');
    R = run(S, Req, 25.1);
    testCase.verifyEqual(numel(R.Files), 4, 'Only the image files and the summary.');
    testCase.verifyFalse(any(contains(string(R.Warnings), "difference image")), 'No diff warning without the diff product.');

    Req.params = struct('products',{{'image','diff'}});
    R = run(S, Req, 25.1);
    testCase.verifyEqual(numel(R.Files), 4, 'The diff product writes no file yet.');
    testCase.verifyTrue(any(contains(string(R.Warnings), "difference image")), 'Asking for diff must warn that it is not made yet.');
end

function testImageIds(testCase)
    % a list of crops: only these crops, the unknown ID reported
    S   = testCase.TestData;
    Req = rmfield(S.Req, {'jd_start','jd_end'});
    Req.image_ids = [string(S.Crops.id_coadd(1)); "99"];
    R   = run(S, Req, 25.1);
    F   = string(R.Info.Args.QueryFilter);

    testCase.verifyEqual(R.Selection.NotFound, "99", 'The unknown ID must be reported.');
    testCase.verifyTrue(contains(F, "id_coadd IN (" + string(S.Crops.id_coadd(1)) + ")"), 'Only the listed crop.');
    testCase.verifyEqual(height(R.Selection.Visits), 1, 'Only the visit of the listed crop.');
end

function testNoCrops(testCase)
    % nothing found: no build, a summary only
    S = testCase.TestData;
    NoRows.query = @(Q) S.Crops([],:);
    R = pipeline.last.coadd.coaddOnDemand(S.Req, 'DB',NoRows, 'RefTable',S.Grid, ...
            'BuildFun',@(varargin) error('test:coaddOnDemand:build', 'must not be called'));

    testCase.verifyEqual(R.Nepoch, 0, 'No coadd.');
    testCase.verifyEqual(R.Files, fullfile(string(S.Req.output_dir), S.JobId + ".json"), 'Only the summary.');
    J = jsondecode(fileread(R.Files(1)));
    testCase.verifyEqual(J.status, 'no_coadd', 'The summary must tell that no coadd was made.');
end

function testBadOptions(testCase)
    % a bad option is an error before any database access
    S   = testCase.TestData;
    Id  = 'pipeline:last:coadd:coaddOnDemand:request';
    F   = @(P) pipeline.last.coadd.coaddOnDemand(setfield(S.Req,'params',P), 'DB',struct(), 'RefTable',S.Grid); %#ok<SFLD>

    testCase.verifyError(@() F(struct('radius',-1)), Id, 'A negative radius must be an error.');
    testCase.verifyError(@() F(struct('size_pix',4000)), Id, 'A size above 3432 must be an error.');
    testCase.verifyError(@() F(struct('radius',2200)), Id, 'A radius that needs more than 3432 pix must be an error.');
    testCase.verifyError(@() F(struct('stack_method','sigclip')), Id, 'An unknown method must be an error.');
    testCase.verifyError(@() F(struct('max_nepoch',0)), Id, 'max_nepoch must be positive.');
    testCase.verifyError(@() F(struct('products',{{'jpg'}})), Id, 'An unknown product must be an error.');
end

%% Fixtures

function setupOnce(testCase)
    % one grid cell; two visits: camera 1 with a small crop (its edge 60" from
    % the position), camera 2 with a large crop; camera 2 is sharper
    S.Dir   = tempname;
    S.JobId = "123e4567-e89b-12d3-a456-426614174000";
    S.Req   = struct('ra_deg',150.05, 'dec_deg',20.03, 'jd_start',2461000, 'jd_end',2461010, ...
                     'job_id',S.JobId, 'output_dir',fullfile(S.Dir,'out'));
    S.Grid  = table(101, 150.0, 20.0, 0, true, 'VariableNames',{'REFID','RA','Dec','PA','use'});

    % crop corners from a TAN grid, in the order of the visit table
    Small = cropCorners(150.05 + 60/3600/cosd(20.03) - 0.05, 20.03, 0.1);   % position 60" from its east edge
    Large = cropCorners(150.05, 20.03, 0.6);
    Corner = [Small; Large];
    N = 2;
    S.Crops = table(uint64(2231576058288194048) + uint64([1; 2]), ["c1_Image_1.fits"; "c2_Image_1.fits"], ...
                    [2461001.1; 2461002.2], [3.0; 2.5], Corner(:,1), Corner(:,2), Corner(:,3), Corner(:,4), ...
                    Corner(:,5), Corner(:,6), Corner(:,7), Corner(:,8), ones(N,1), [1; 2], repmat(2026,N,1), ...
                    ones(N,1), [5; 6], ["000001v1"; "000002v1"], ...
                    'VariableNames',{'id_coadd','filename','midjd','fwhm','ra1','ra2','ra3','ra4','dec1','dec2','dec3','dec4', ...
                                     'mountnum','camnum','diryear','dirmon','dirday','subdir'});
    Crops = S.Crops;
    S.DB.query = @(Q) queryStub(Q, Crops);
    testCase.TestData = S;
end

function teardownOnce(testCase)
    if isfield(testCase.TestData, 'Dir') && isfolder(testCase.TestData.Dir)
        rmdir(testCase.TestData.Dir, 's');
    end
end

%% Helpers

function T = queryStub(Q, Crops)
    % The test database: all the crops, or those whose id_coadd is listed in the query
    T = Crops;
    if contains(Q, 'id_coadd IN (')
        T = Crops(contains(string(Q), string(Crops.id_coadd)), :);
    end
end

function R = run(S, Req, ZP)
    % coaddOnDemand with the test database and the synthetic build
    R = pipeline.last.coadd.coaddOnDemand(Req, 'DB',S.DB, 'RefTable',S.Grid, ...
            'BuildFun',@(RefID, varargin) fakeBuild(ZP, varargin{:}));
end

function C = cropCorners(RA, Dec, Size)
    % corners [RA1..RA4, Dec1..Dec4] of a square crop of Size deg centered on RA, Dec
    Npix = round(Size.*3600./1.25);
    W    = AstroWCS.buildSimpleWCS(RA, Dec, 'Naxis1',Npix, 'Naxis2',Npix, 'PixScale',1.25);
    [CR, CD] = W.xy2sky([0.5; Npix+0.5; Npix+0.5; 0.5], [0.5; 0.5; Npix+0.5; Npix+0.5], 'OutUnits','deg');
    C = [CR(:).', CD(:).'];
end

function [AI, Info] = fakeBuild(ZP, varargin)
    % A synthetic coadd on the WCS and size given, as buildRefImages would return;
    % the arguments are returned in Info.Args
    for I=1:2:numel(varargin)
        Info.Args.(varargin{I}) = varargin{I+1};
    end
    A  = Info.Args;
    Nx = A.Naxis1;
    Ny = A.Naxis2;

    % image products
    AI = AstroImage({zeros(Ny, Nx, 'single')});
    AI.Mask = zeros(Ny, Nx, 'uint32');
    AI.Var  = ones(Ny, Nx, 'single');
    AI.Back = zeros(Ny, Nx, 'single');
    AI.PSFData.Data = single(imUtil.kernel2.gauss(1.5, [15 15]));
    AI.WCS = A.RefWCS;
    AI.WCS.Success = true;
    AI.HeaderData = A.RefWCS.wcs2header;
    AI.HeaderData = replaceVal(AI.HeaderData, {'NEPOCH','PT_ZP','LEVEL','ID_REF','REFGRID','MIDJD','LIMMAG'}, ...
                               {2, ZP, 'ref', 5, 'grid', 2461001.5, 21});

    % catalog: a source at the window center, and 99 others; flux from S/N
    rng(3);
    Center = floor(Nx./2) + 1;
    X   = [Center; 1 + (Nx-1).*rand(99,1)];
    Y   = [Center; 1 + (Ny-1).*rand(99,1)];
    SN  = [40; 4 + 46.*rand(99,1)];
    Flux = 50.*SN;
    Mag  = 25.1 - 2.5.*log10(Flux);
    [RA, Dec] = A.RefWCS.xy2sky(X, Y, 'OutUnits','deg');
    AI.CatData = AstroCatalog({[X Y RA Dec Flux Mag SN]}, 'ColNames',{'X','Y','RA','Dec','FLUX_PSF','MAG_PSF','SN'});
    Info.Nepoch = 2;
end
