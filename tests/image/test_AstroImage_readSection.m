function tests = test_AstroImage_readSection
    % Unit tests for reading a section of an image and its products (AstroImage 'CCDSEC' argument, issue #1569).
    %
    % An image with a WCS, and its products, are written to a temporary
    % folder by AstroImage/write1; a section read from the files is compared
    % with the same section of the full image.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testProductsAreCropped(testCase)
    % the same section is read from all the images, and the PSF is not cropped
    S  = testCase.TestData;
    AI = readAll(S, 'CCDSEC',S.Sec);
    for Prop={'Image','Back','Var','Mask','Exp'}
        Full = S.Full.(Prop{1});
        testCase.verifyEqual(AI.(Prop{1}), Full(S.Sec(3):S.Sec(4), S.Sec(1):S.Sec(2)), sprintf('%s: wrong section.',Prop{1}));
    end
    testCase.verifyEqual(AI.PSF, S.Full.PSF, 'The PSF must not be cropped.');
end

function testSkyPositions(testCase)
    % a pixel of the section has the same sky position as in the full image
    S    = testCase.TestData;
    AI   = readAll(S, 'CCDSEC',S.Sec);
    Full = readAll(S);
    X    = [1; 20; 41];
    Y    = [1; 33; 61];
    [RA, Dec]   = xy2sky(AstroWCS.header2wcs(AI.HeaderData), X, Y, 'OutUnits','deg');
    [RA0, Dec0] = xy2sky(AstroWCS.header2wcs(Full.HeaderData), X+S.Sec(1)-1, Y+S.Sec(3)-1, 'OutUnits','deg');
    testCase.verifyEqual([RA Dec], [RA0 Dec0], 'AbsTol',1e-9, 'Wrong WCS of the section.');
    testCase.verifyEqual([AI.HeaderData.getVal('NAXIS1'), AI.HeaderData.getVal('NAXIS2')], [41 61], 'NAXIS must be the size of the section.');
    testCase.verifyEqual(AI.HeaderData.getVal('ORIGSEC'), Full.HeaderData.getVal('ORIGSEC'), 'ORIGSEC must not change.');
end

function testCatalogIsCropped(testCase)
    % only the sources of the section, with X/Y in its pixels
    S    = testCase.TestData;
    AI   = readAll(S, 'CCDSEC',S.Sec);
    In   = S.XY(:,1)>=S.Sec(1) & S.XY(:,1)<=S.Sec(2) & S.XY(:,2)>=S.Sec(3) & S.XY(:,2)<=S.Sec(4);
    testCase.assumeTrue(any(In) && ~all(In));
    testCase.verifyEqual(AI.CatData.getCol({'X','Y','Flux'}), [S.XY(In,:)-S.Sec([1 3])+1, find(In)], 'AbsTol',1e-9, 'Wrong sources or positions.');
end

function testFullReadDoesNotChange(testCase)
    % without CCDSEC, and with all Inf, the full image is read and the header is not changed
    S = testCase.TestData;
    for Sec={[], [-Inf Inf -Inf Inf]}
        AI = readAll(S, 'CCDSEC',Sec{1});
        testCase.verifyEqual(AI.Image, S.Full.Image, 'The image must be read in full.');
        testCase.verifyEqual(AI.Mask, S.Full.Mask, 'The mask must be read in full.');
        testCase.verifyEqual(AI.HeaderData.Data, FITS.readHeader1(S.Files.Image, 1), 'The header must not change.');
        testCase.verifyEqual(size(AI.CatData.Catalog,1), size(S.XY,1), 'The catalog must not be cropped.');
    end
end

function testReadByCCDSEC(testCase)
    % each section has its own WCS reference pixel
    S   = testCase.TestData;
    Sec = [S.Sec; 1 10 1 20];
    AI  = AstroImage.readByCCDSEC(S.Files.Image, Sec);
    Ref = arrayfun(@(A) A.HeaderData.getVal('CRPIX1'), AI);
    testCase.verifyEqual(Ref(:), S.CRPIX(1)-Sec(:,1)+1, 'AbsTol',1e-9, 'Wrong CRPIX1.');
end

function testMexReader(testCase)
    % the mex reader gives the same section
    S  = testCase.TestData;
    AI = readAll(S, 'CCDSEC',S.Sec);
    AM = AstroImage(S.Files.Image, 'Mask',S.Files.Mask, 'CCDSEC',S.Sec, 'UseMex',true);
    testCase.verifyEqual(AM.Image, AI.Image, 'Different image.');
    testCase.verifyEqual(AM.Mask, AI.Mask, 'Different mask.');
    testCase.verifyEqual(AM.HeaderData.getVal('CRPIX2'), AI.HeaderData.getVal('CRPIX2'), 'AbsTol',1e-9, 'Different CRPIX2.');
end

function testScaledImageIsRejected(testCase)
    % the section of a binned background image is not known
    S = testCase.TestData;
    testCase.verifyError(@() AstroImage(S.Files.Image, 'Back',S.Files.Back, 'BackScale',2, 'CCDSEC',S.Sec), 'AstroImage:AstroImage:CropScaled');
end

function testHeaderWithoutWCS(testCase)
    % missing keywords are not added
    Head = AstroImage.cropHeaderCell({'NAXIS1',100,''; 'EXPTIME',20,''}, [11 30 1 20]);
    testCase.verifyEqual(Head, {'NAXIS1',20,''; 'EXPTIME',20,''}, 'Only existing keywords must be corrected.');
end

%% Helpers

function AI = readAll(S, varargin)
    % read the image with all its products
    F  = S.Files;
    AI = AstroImage(F.Image, 'Back',F.Back, 'Var',F.Var, 'Mask',F.Mask, 'Exp',F.Exp, 'PSF',F.PSF, 'Cat',F.Cat, varargin{:});
end

function setupOnce(testCase)
    % write an image and its products
    rng(1);
    Nx      = 120;
    Ny      = 150;
    S.Sec   = [31 71 42 102];
    S.CRPIX = [55.5 80.25];
    S.Dir   = tempname;
    mkdir(S.Dir);

    AI      = AstroImage({rand(Ny,Nx,'single')}, 'Back',{rand(Ny,Nx,'single')}, 'Var',{rand(Ny,Nx,'single')}, 'Exp',{rand(Ny,Nx,'single')});
    AI.Mask = uint32(randi(1000,Ny,Nx));
    AI.PSFData.Data    = single(imUtil.kernel2.gauss(1.5, [15 15]));
    AI.HeaderData.Data = {'CTYPE1','RA---TAN',''; 'CTYPE2','DEC--TAN',''; 'CUNIT1','deg',''; 'CUNIT2','deg',''; ...
                          'CRVAL1',150,''; 'CRVAL2',20,''; 'CRPIX1',S.CRPIX(1),''; 'CRPIX2',S.CRPIX(2),''; ...
                          'CD1_1',3e-4,''; 'CD1_2',1e-5,''; 'CD2_1',-1e-5,''; 'CD2_2',3e-4,''; ...
                          'EQUINOX',2000,''; 'RADESYS','ICRS',''; 'ORIGSEC','[1001 1120 2001 2150]',''};
    S.XY    = [rand(60,1).*Nx, rand(60,1).*Ny];
    AI.CatData = AstroCatalog({[S.XY, (1:60).']}, 'ColNames',{'X','Y','Flux'});

    for Prod={'Image','Back','Var','Mask','Exp','PSF','Cat'}
        S.Files.(Prod{1}) = fullfile(S.Dir, sprintf('LAST.01.01.01_20260101.000001.000_clear_1_001_001_001_sci_proc_%s_1.fits',Prod{1}));
        AI.write1(S.Files.(Prod{1}), Prod{1});
        if ~strcmp(Prod{1}, 'Cat')
            S.Full.(Prod{1}) = AI.(Prod{1});
        end
    end
    testCase.TestData = S;
end

function teardownOnce(testCase)
    if isfield(testCase.TestData, 'Dir')
        rmdir(testCase.TestData.Dir, 's');
    end
end
