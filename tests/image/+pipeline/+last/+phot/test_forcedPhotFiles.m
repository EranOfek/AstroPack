function tests = test_forcedPhotFiles
    % Unit tests for pipeline.last.phot.forcedPhotFiles.
    %
    % Synthetic images with stars of known flux are written to a temporary
    % folder by AstroImage/write1, and measured through image cutouts.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testEqualToFullImage(testCase)
    % photometry on a cutout is the same as on the full image
    S = testCase.TestData;
    for FixedPos=[true false]
        T = pipeline.last.phot.forcedPhotFiles(S.Files, S.RA(1), S.Dec(1), 'FixedPos',FixedPos);
        testCase.verifyEqual(T.Status, repmat({'ok'},S.Nfile,1), 'All files must be measured.');
        for I=1:1:S.Nfile
            Full = fullImagePhot(S.Files{I}, S.RA(1), S.Dec(1), FixedPos);
            testCase.verifyEqual(T{I,{'FLUX_PSF','SN','FLUX_APER_3','FLAGS'}}, Full(1:4), 'RelTol',1e-5, 'Cutout and full image differ.');
            testCase.verifyEqual(T{I,{'X','Y'}}, Full(5:6), 'AbsTol',1e-3, 'Position is not in full image pixels.');
        end
    end
end

function testFluxAndCalibration(testCase)
    % flux of the star, zero point scaling, time and mask bits
    S = testCase.TestData;
    T = pipeline.last.phot.forcedPhotFiles(S.Files, S.RA(1), S.Dec(1));
    testCase.verifyEqual(T.FLUX_PSF, S.Flux.*S.Trans, 'RelTol',0.03, 'Wrong PSF flux.');
    testCase.verifyEqual(T.ZP, S.ZP, 'AbsTol',1e-9, 'PT_ZP must be used first, then PH_ZP.');
    % the images differ in transparency only: the calibrated fluxes are the same
    testCase.verifyEqual(T.FLUX_CAL, repmat(S.Flux,S.Nfile,1), 'RelTol',0.03, 'Wrong sign or size of the zero point scaling.');
    testCase.verifyEqual(T.JD, S.MidJD, 'AbsTol',1e-6, 'JD must be the middle of the observation.');
    testCase.verifyEqual(T.FLAGS, repmat(4,S.Nfile,1), 'Mask bits must be read around the position.');
end

function testFixedPosition(testCase)
    % the position does not move if FixedPos is true
    S      = testCase.TestData;
    Offset = 0.3./3600;    % [deg] 0.24 pix
    Tfix   = pipeline.last.phot.forcedPhotFiles(S.Files, S.RA(1), S.Dec(1)+Offset);
    Tfree  = pipeline.last.phot.forcedPhotFiles(S.Files, S.RA(1), S.Dec(1)+Offset, 'FixedPos',false);
    Yreq   = S.Y(1) + Offset./S.Scale;
    testCase.verifyEqual(Tfix.Y, repmat(Yreq,S.Nfile,1), 'AbsTol',1e-3, 'The position moved.');
    testCase.verifyLessThan(abs(Tfree.Y-S.Y(1)), 0.1, 'The free fit must return to the star.');
end

function testEdgeAndOutside(testCase)
    % near the edge the aperture photometry is NaN; outside is reported
    S  = testCase.TestData;
    T  = pipeline.last.phot.forcedPhotFiles(S.Files(1), S.RA(2), S.Dec(2));    % 9 pix from the edge
    testCase.verifyEqual(T.Status{1}, 'ok', 'The position is in the image.');
    testCase.verifyTrue(all(isnan(T{1,{'FLUX_APER_1','FLUX_APER_4','BACK_ANNULUS'}})), 'Aperture values must be NaN near the edge.');
    testCase.verifyEqual(T.FLUX_PSF, S.Flux, 'RelTol',0.03, 'PSF flux near the edge.');

    T  = pipeline.last.phot.forcedPhotFiles(S.Files(1), S.RA(1)+1, S.Dec(1));
    testCase.verifyEqual(T.Status{1}, 'outside', 'The position is not in the image.');
    testCase.verifyTrue(isnan(T.FLUX_PSF), 'No flux outside the image.');
end

function testBadFileDoesNotStop(testCase)
    % a missing file is reported, the others are measured in their order
    S     = testCase.TestData;
    Files = [S.Files(1); {fullfile(S.Dir,'missing_Image_1.fits')}; S.Files(2)];
    T     = pipeline.last.phot.forcedPhotFiles(string(Files), S.RA(1), S.Dec(1));
    testCase.verifyEqual(T.File, Files, 'The order of the files must be kept.');
    testCase.verifyEqual(strcmp(T.Status,'ok'), [true; false; true], 'Only the missing file must fail.');
    testCase.verifyNotEmpty(T.Status{2}, 'The reason must be given.');
end

function testPositionPerFileAndApertures(testCase)
    % a position per file, and other apertures than the default
    S = testCase.TestData;
    T = pipeline.last.phot.forcedPhotFiles(S.Files, S.RA([1 3]), S.Dec([1 3]), 'AperRadius',[4 30], 'Annulus',[32 36]);
    testCase.verifyEqual([T.X T.Y], [S.X([1 3]) S.Y([1 3])], 'AbsTol',0.01, 'Each file has its own position.');
    testCase.verifyTrue(ismember('FLUX_APER_2',T.Properties.VariableNames) && ~ismember('FLUX_APER_3',T.Properties.VariableNames), 'A column per aperture.');
    testCase.verifyEqual(T.FLUX_APER_1, S.Flux.*S.Trans, 'RelTol',0.05, 'The cutout must be large enough for the annulus.');
    testCase.verifyError(@() pipeline.last.phot.forcedPhotFiles(S.Files, [1 2 3], 1), 'pipeline:last:phot:forcedPhotFiles:coo');
end

%% Helpers

function setupOnce(testCase)
    % two images of the same stars, with different transparency
    rng(1);
    S.Dir   = tempname;
    mkdir(S.Dir);
    S.Nfile = 2;
    S.Flux  = 50000;
    S.Trans = [1; 0.7];
    S.ZP    = 25 + 2.5.*log10(S.Trans);
    S.Scale = 1.25./3600;       % [deg/pix]
    S.X     = [120.3; 9.5; 200.8];
    S.Y     = [150.2; 90.1; 60.4];
    Nx      = 300;
    Ny      = 260;
    JD      = 2461000.5;
    ExpTime = 20;
    S.MidJD = [JD + 0.5.*ExpTime./86400; JD + 0.01];
    Sigma   = 1.4;
    PSF     = single(imUtil.kernel2.gauss(Sigma, [15 15]));
    [MatX, MatY] = meshgrid(1:Nx, 1:Ny);

    S.Files = cell(S.Nfile,1);
    for I=1:1:S.Nfile
        Im = zeros(Ny, Nx);
        for K=1:1:numel(S.X)
            Im = Im + S.Flux.*S.Trans(I).*exp(-((MatX-S.X(K)).^2 + (MatY-S.Y(K)).^2)./(2.*Sigma.^2))./(2.*pi.*Sigma.^2);
        end
        AI      = AstroImage({single(Im + 200 + 10.*randn(Ny,Nx))});
        Mask    = zeros(Ny, Nx, 'uint32');
        Mask(150,120) = 4;
        AI.Mask = Mask;
        AI.PSFData.Data = PSF;
        Head    = {'CTYPE1','RA---TAN',''; 'CTYPE2','DEC--TAN',''; 'CUNIT1','deg',''; 'CUNIT2','deg',''; ...
                   'CRVAL1',150,''; 'CRVAL2',20,''; 'CRPIX1',Nx./2,''; 'CRPIX2',Ny./2,''; ...
                   'CD1_1',S.Scale,''; 'CD1_2',0,''; 'CD2_1',0,''; 'CD2_2',S.Scale,''; 'EQUINOX',2000,''; 'RADESYS','ICRS',''; ...
                   'GAIN',1,''; 'EXPTIME',ExpTime,''; 'JD',JD,''; 'PH_ZP',S.ZP(I),''};
        if I==2
            % both zero points and the mean time are given
            Head = [Head; {'PT_ZP',S.ZP(I),''; 'MIDJD',S.MidJD(I),''}]; %#ok<AGROW>
            Head{strcmp(Head(:,1),'PH_ZP'),2} = 20;
        end
        AI.HeaderData.Data = Head;

        Base = fullfile(S.Dir, sprintf('LAST.01.01.01_20260101.00000%d.000_clear_1_00%d_001_001_sci_proc_',I,I));
        S.Files{I} = [Base 'Image_1.fits'];
        AI.write1(S.Files{I}, 'Image');
        AI.write1([Base 'Mask_1.fits'], 'Mask');
        AI.write1([Base 'PSF_1.fits'], 'PSF');
    end
    Head = AstroHeader(S.Files{1}, 1);
    WCS  = AstroWCS.header2wcs(Head);
    [S.RA, S.Dec] = WCS.xy2sky(S.X, S.Y, 'OutUnits','deg');
    testCase.TestData = S;
end

function teardownOnce(testCase)
    if isfield(testCase.TestData, 'Dir')
        rmdir(testCase.TestData.Dir, 's');
    end
end

function Val = fullImagePhot(File, RA, Dec, FixedPos)
    % the same photometry on the full image
    AI     = AstroImage(File, 'Mask',strrep(File,'_Image_','_Mask_'), 'PSF',strrep(File,'_Image_','_PSF_'));
    AI.WCS = AstroWCS.header2wcs(AI.HeaderData);
    Args   = {};
    if FixedPos
        Args = {'PsfPhotMethod','2D', 'MaxStep',1e-6};
    end
    Cat = imProc.sources.forcedPhotNew(AI, 'Coo',[RA Dec], 'AddRefStarsDist',0, 'OutputType','AstroCatalog', ...
                                       'ColCell',{'FLUX_PSF','SN','FLUX_APER_3','FLAGS','X','Y'}, Args{:});
    Val = Cat.Catalog;
end
