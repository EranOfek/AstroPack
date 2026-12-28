function tests = test_forcedPhotOnDemand
    % Unit tests for pipeline.last.phot.forcedPhotOnDemand.
    %
    % Synthetic coadd images of one star are written to a temporary folder in
    % the LAST folder layout. The database is replaced by a structure whose
    % query function returns their rows, as last1.image_visit would.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testLightCurve(testCase)
    % every image is measured, sorted by time, with the columns of the database rows
    S = testCase.TestData;
    R = pipeline.last.phot.forcedPhotOnDemand(S.Req, 'DB',S.DB, 'BasePath',S.Base);
    T = R.Table;

    testCase.verifyEqual(R.ImagesFound, 3, 'All images must be found.');
    testCase.verifyEqual(height(T), 3, 'All images must be measured.');
    testCase.verifyEqual(height(R.Failed), 0, 'No image may fail.');
    testCase.verifyEqual(T.jd, S.MidJD, 'AbsTol',1e-9, 'The table must be sorted by jd.');
    testCase.verifyEqual(T.image_id, string(S.Ids), 'image_id must be the exact id_coadd.');
    testCase.verifyEqual([T.ra_deg T.dec_deg], repmat([S.Req.ra_deg S.Req.dec_deg],3,1), 'The requested position.');
    testCase.verifyEqual([T.x T.y], [S.X S.Y], 'AbsTol',1e-3, 'The position must be fixed at the star.');
    testCase.verifyEqual(T.flux_psf, S.Flux.*S.Trans, 'RelTol',0.03, 'Wrong PSF flux.');
    testCase.verifyEqual(T.cropid, (1:3).', 'The columns of the database rows must follow their images.');
    testCase.verifyEqual(T.pipever, repmat(":lv1.4.1",3,1), 'pipever from the database.');
end

function testCalibration(testCase)
    % PT_ZP only: magnitudes and calibrated fluxes, NaN without PT_ZP
    S = testCase.TestData;
    R = pipeline.last.phot.forcedPhotOnDemand(S.Req, 'DB',S.DB, 'BasePath',S.Base);
    T = R.Table;

    testCase.verifyEqual(T.zp(1:2), S.ZP(1:2), 'AbsTol',1e-9, 'PT_ZP must be used.');
    testCase.verifyTrue(isnan(T.zp(3)), 'PH_ZP must not replace a missing PT_ZP.');
    testCase.verifyEqual(T.flux_cal(1:2), [S.Flux; S.Flux], 'RelTol',0.03, 'The calibrated flux must not depend on the transparency.');
    testCase.verifyEqual(T.mag_psf(1:2), T.zp(1:2)-2.5.*log10(T.flux_psf(1:2)), 'AbsTol',1e-9, 'Magnitude and flux differ.');
    testCase.verifyEqual(T.magerr_psf(1:2), 1.086.*T.fluxerr_psf(1:2)./T.flux_psf(1:2), 'RelTol',1e-9, 'Wrong magnitude error.');
    testCase.verifyTrue(isnan(T.mag_psf(3)) && isnan(T.flux_cal(3)), 'No magnitude without PT_ZP.');
    testCase.verifyEqual(numel(R.Warnings), 1, 'A warning on the image without PT_ZP.');
end

function testFlagsAndEdge(testCase)
    % mask bits around the position; near the edge no aperture photometry
    S = testCase.TestData;
    T = pipeline.last.phot.forcedPhotOnDemand(S.Req, 'DB',S.DB, 'BasePath',S.Base).Table;

    testCase.verifyClass(T.flags, 'uint32');
    testCase.verifyEqual(T.flags, uint32([4; 0; 0]), 'Wrong mask bits.');
    testCase.verifyEqual(T.edge_dist(3), S.X(3)-0.5, 'AbsTol',1e-3, 'Wrong edge distance.');
    testCase.verifyTrue(isnan(T.flux_aper_1(3)), 'No aperture photometry if the annulus is not in the image.');
end

function testSearchConstraints(testCase)
    % the JD range and the quality limits are sent to the database, nothing else
    S   = testCase.TestData;
    Req = S.Req;
    Req.params = struct('max_fwhm',3.5, 'min_limmag',19, 'max_airmass',1.8);
    Sql = sqlOf(Req);
    testCase.verifyTrue(contains(Sql, 'last1.image_visit'), 'The search must be in last1.image_visit.');
    Where = extractAfter(Sql, 'WHERE');
    testCase.verifyTrue(~isempty(regexp(Where, 'midjd>=\s*2461000\.5 AND midjd<=\s*2461001\.5', 'once')), 'The JD range must be a constraint.');
    testCase.verifyTrue(~isempty(regexp(Where, 'fwhm>=\s*0 AND fwhm<=\s*3\.5', 'once')), 'Wrong FWHM limit.');
    testCase.verifyTrue(~isempty(regexp(Where, 'limmag>=\s*19 ', 'once')), 'Wrong limiting magnitude limit.');
    testCase.verifyTrue(~isempty(regexp(Where, 'airmass<=\s*1\.8', 'once')), 'Wrong airmass limit.');

    Where = regexprep(extractAfter(sqlOf(S.Req), 'WHERE'), 'ORDER BY.*$', '');
    testCase.verifyFalse(contains(Where, 'fwhm') || contains(Where, 'ph_rms') || contains(Where, 'limmag') || contains(Where, 'airmass'), ...
                         'Without params there must be no quality limits.');
end

function testNoImagesAndMissingFiles(testCase)
    % no image, or files not found: the same columns, the failures reported
    S    = testCase.TestData;
    Cols = pipeline.last.phot.forcedPhotOnDemand(S.Req, 'DB',S.DB, 'BasePath',S.Base).Table.Properties.VariableNames;

    NoRows.query = @(Q) S.Visits([],:);
    R = pipeline.last.phot.forcedPhotOnDemand(S.Req, 'DB',NoRows, 'BasePath',S.Base);
    testCase.verifyEqual(R.ImagesFound, 0, 'No image found.');
    testCase.verifyEqual(R.Table.Properties.VariableNames, Cols, 'An empty table must have the same columns.');

    R = pipeline.last.phot.forcedPhotOnDemand(S.Req, 'DB',S.DB, 'BasePath',string(fullfile(S.Base,'missing')));
    testCase.verifyEqual(height(R.Failed), 3, 'Missing files must be reported as failed.');
    testCase.verifyEqual(sort(R.Failed.image_id), string(S.Ids), 'The failed images must be named.');
    testCase.verifyTrue(all(strlength(R.Failed.message)>0), 'The reason must be given.');
    testCase.verifyEqual(height(R.Table), 0, 'Nothing is measured without files.');
    testCase.verifyEqual(R.Table.Properties.VariableNames, Cols, 'The columns must not depend on the success.');
end

function testBadRequest(testCase)
    % a bad request is an error before any database access
    Id  = 'pipeline:last:phot:forcedPhotOnDemand:request';
    Req = testCase.TestData.Req;
    F   = @(R) pipeline.last.phot.forcedPhotOnDemand(R, 'DB',struct());

    testCase.verifyError(@() F(rmfield(Req,'jd_end')), Id, 'A missing field must be an error.');
    testCase.verifyError(@() F(setfield(Req,'ra_deg','150')), Id, 'A text coordinate must be an error.');
    testCase.verifyError(@() F(setfield(Req,'dec_deg',95)), Id, 'Dec beyond 90 must be an error.');
    testCase.verifyError(@() F(setfield(Req,'jd_end',Req.jd_start-1)), Id, 'jd_end before jd_start must be an error.');
    testCase.verifyError(@() F(setfield(Req,'params',struct('aper',5))), Id, 'An unknown parameter must be an error.');
    testCase.verifyError(@() F(setfield(Req,'params',struct('max_fwhm','4'))), Id, 'A text limit must be an error.');
    testCase.verifyError(@() F(setfield(Req,'params',struct('fixed_pos','yes'))), Id, 'fixed_pos must be logical.');
    testCase.verifyError(@() F(setfield(Req,'image_ids',"1")), Id, 'A JD range and image IDs together must be an error.');
    testCase.verifyError(@() F(setfield(rmfield(Req,{'jd_start','jd_end'}),'image_ids',2231576058288194049)), Id, ...
                         'A numeric image ID above 2^53 must be an error.');
    testCase.verifyError(@() F(setfield(rmfield(Req,{'jd_start','jd_end'}),'image_ids',{'12a'})), Id, 'A non-decimal image ID must be an error.');
    testCase.verifyError(@() F(setfield(Req,'job_id','job1')), Id, 'A job_id that is not a UUID must be an error.');
    testCase.verifyError(@() F(rmfield(Req,'output_dir')), Id, 'A missing output_dir must be an error.');
    testCase.verifyError(@() F(setfield(Req,'params',struct('output_format','xlsx'))), Id, 'An unknown output format must be an error.');
end

function testFilesWritten(testCase)
    % the table in the requested format and the summary, named by the job
    S   = testCase.TestData;
    R   = pipeline.last.phot.forcedPhotOnDemand(S.Req, 'DB',S.DB, 'BasePath',S.Base);
    Out = string(S.Req.output_dir);

    testCase.verifyEqual(R.Files, [fullfile(Out, S.JobId+".parquet"); fullfile(Out, S.JobId+".json")], 'Files named by the job.');
    P = parquetread(R.Files(1));
    testCase.verifyEqual(height(P), 3, 'The parquet file must have a line per image.');
    testCase.verifyEqual(string(P.image_id), R.Table.image_id, 'The parquet file must keep the exact image IDs.');
    testCase.verifyEqual(P.flux_psf, R.Table.flux_psf, 'AbsTol',1e-9, 'The parquet file must hold the table.');
    J = jsondecode(fileread(R.Files(2)));
    testCase.verifyEqual(J.job_id, char(S.JobId), 'The summary must name the job.');
    testCase.verifyEqual([J.images_found J.images_measured], [3 3], 'The summary must count the images.');

    Req = S.Req;
    Req.params = struct('output_format','csv');
    R = pipeline.last.phot.forcedPhotOnDemand(Req, 'DB',S.DB, 'BasePath',S.Base);
    testCase.verifyEqual(R.Files(1), fullfile(Out, S.JobId+".csv"), 'The csv file must be named by the job.');
    testCase.verifyEqual(height(readtable(R.Files(1))), 3, 'The csv file must have a line per image.');
end

function testImageIds(testCase)
    % a list of images instead of a JD range: exact IDs in the query, the missing ones reported
    S   = testCase.TestData;
    Req = rmfield(S.Req, {'jd_start','jd_end'});
    Req.image_ids = [string(S.Ids(1:2)); "2231576058288194099"];
    Req.params    = struct('max_fwhm',4);

    Sql = sqlOf(Req);
    testCase.verifyTrue(contains(Sql, "id_coadd IN (" + string(S.Ids(1)) + ", " + string(S.Ids(2)) + ", 2231576058288194099)"), ...
                        'The query must hold the exact image IDs.');
    testCase.verifyTrue(contains(Sql, 'fwhm'), 'The quality limits must apply to a list of images.');
    testCase.verifyFalse(contains(extractAfter(Sql, 'WHERE'), 'midjd'), 'No JD range with a list of images.');

    % the database returns the rows of the three test images
    R = pipeline.last.phot.forcedPhotOnDemand(Req, 'DB',S.DB, 'BasePath',S.Base);
    testCase.verifyEqual(R.NotFound, "2231576058288194099", 'The ID not found must be reported.');
    testCase.verifyEqual(numel(R.Warnings), 2, 'A warning on the ID not found, and on the image without PT_ZP.');
end

function testJavaClientRefused(testCase)
    % the Java client db.Db is refused before any query (a db.Db object connects only when used)
    Id = 'pipeline:last:queryDB:onDemandDB:java';

    testCase.verifyError(@() pipeline.last.phot.forcedPhotOnDemand(testCase.TestData.Req, 'DB',db.Db), Id, ...
        'A db.Db client must be refused.');
end

%% Fixtures

function setupOnce(testCase)
    % three coadds of one star: transparency 1, 0.7, 0.85; the third without
    % PT_ZP and with the star 12 pix from the edge
    rng(1);
    S.Dir   = tempname;
    S.Base  = string(fullfile(S.Dir, 'data'));
    Folder  = fullfile(S.Base, 'LAST.01.01.01', '2026', '01', '01', 'proc', '000000v1');
    mkdir(Folder);
    S.Flux  = 50000;
    S.Trans = [1; 0.7; 0.85];
    S.ZP    = 25 + 2.5.*log10(S.Trans);
    S.X     = [100.3; 80.6; 12];
    S.Y     = [90.2; 100.4; 90];
    S.MidJD = 2461000.5 + [0.1; 0.2; 0.3];
    S.Ids   = uint64(2231576058288194048) + uint64((1:3).');
    S.JobId = "123e4567-e89b-12d3-a456-426614174000";
    S.Req   = struct('action','forced_photometry', 'ra_deg',150, 'dec_deg',20, ...
                     'jd_start',2461000.5, 'jd_end',2461001.5, 'job_id',S.JobId, 'output_dir',fullfile(S.Dir,'out'));
    Scale   = 1.25./3600;       % [deg/pix]
    Nx      = 200;
    Ny      = 180;
    Sigma   = 1.4;
    PSF     = single(imUtil.kernel2.gauss(Sigma, [15 15]));
    [MatX, MatY] = meshgrid(1:Nx, 1:Ny);

    Corner  = zeros(3, 8);
    Name    = strings(3,1);
    for I=1:1:3
        Im = S.Flux.*S.Trans(I).*exp(-((MatX-S.X(I)).^2 + (MatY-S.Y(I)).^2)./(2.*Sigma.^2))./(2.*pi.*Sigma.^2);
        AI = AstroImage({single(Im + 200 + 10.*randn(Ny,Nx))});
        Mask = zeros(Ny, Nx, 'uint32');
        if I==1
            Mask(90,100) = 4;
        end
        AI.Mask = Mask;
        AI.PSFData.Data = PSF;
        % the star is at the reference pixel
        Head = {'CTYPE1','RA---TAN',''; 'CTYPE2','DEC--TAN',''; 'CUNIT1','deg',''; 'CUNIT2','deg',''; ...
                'CRVAL1',S.Req.ra_deg,''; 'CRVAL2',S.Req.dec_deg,''; 'CRPIX1',S.X(I),''; 'CRPIX2',S.Y(I),''; ...
                'CD1_1',Scale,''; 'CD1_2',0,''; 'CD2_1',0,''; 'CD2_2',Scale,''; 'EQUINOX',2000,''; 'RADESYS','ICRS',''; ...
                'GAIN',1,''; 'EXPTIME',300,''; 'MIDJD',S.MidJD(I),''; 'LIMMAG',20,''; 'PH_ZP',S.ZP(I)+0.125,''};
        if I<3
            Head = [Head; {'PT_ZP',S.ZP(I),''}]; %#ok<AGROW>
        end
        AI.HeaderData.Data = Head;

        Name(I) = sprintf("LAST.01.01.01_20260101.00000%d.000_clear_1_000_001_%03d_sci_coadd_", I, I);
        AI.write1(char(fullfile(Folder, Name(I)+"Image_1.fits")), 'Image');
        AI.write1(char(fullfile(Folder, Name(I)+"Mask_1.fits")), 'Mask');
        AI.write1(char(fullfile(Folder, Name(I)+"PSF_1.fits")), 'PSF');

        WCS = AstroWCS.header2wcs(AstroHeader(char(fullfile(Folder, Name(I)+"Image_1.fits")), 1));
        [RA, Dec]   = WCS.xy2sky([0.5; Nx+0.5; Nx+0.5; 0.5], [0.5; 0.5; Ny+0.5; Ny+0.5], 'OutUnits','deg');
        Corner(I,:) = [RA(:).', Dec(:).'];
    end

    % rows of last1.image_visit, not in time order
    N = 3;
    S.Visits = table(Name+"Image_1.fits", S.Ids, repmat("LAST.01.01.01",N,1), repmat(2026,N,1), ones(N,1), ones(N,1), ...
                     repmat("000000v1",N,1), repmat("1",N,1), ones(N,1), ones(N,1), ones(N,1), (1:N).', repmat(":lv1.4.1",N,1), ...
                     S.MidJD, repmat(3,N,1), repmat(1.2,N,1), Corner(:,1), Corner(:,2), Corner(:,3), Corner(:,4), ...
                     Corner(:,5), Corner(:,6), Corner(:,7), Corner(:,8), ...
                     'VariableNames',{'filename','id_coadd','projname','diryear','dirmon','dirday','subdir','fieldid', ...
                                      'nodenumb','mountnum','camnum','cropid','pipever','midjd','fwhm','airmass', ...
                                      'ra1','ra2','ra3','ra4','dec1','dec2','dec3','dec4'});
    Visits   = S.Visits([3 1 2],:);
    S.DB.query = @(Q) Visits;
    testCase.TestData = S;
end

function teardownOnce(testCase)
    if isfield(testCase.TestData, 'Dir') && isfolder(testCase.TestData.Dir)
        rmdir(testCase.TestData.Dir, 's');
    end
end

%% Helpers

function Sql = sqlOf(Req)
    % The SQL that the function sends to the database
    Fail.query = @throwSql;
    Sql = '';
    try
        pipeline.last.phot.forcedPhotOnDemand(Req, 'DB',Fail);
    catch ME
        Sql = ME.message;
    end
end

function T = throwSql(Q)
    % A query that stops with the SQL as the error message
    T = [];
    error('test:forcedPhotOnDemand:sql', '%s', Q);
end
