function tests = test_AstroImage_readIP
    % Unit tests for AstroImage.readIP: reading of a section, and the 'Path' argument.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testFullImage(testCase)
    % without CCDSEC nothing is cropped
    S  = testCase.TestData;
    AI = AstroImage.readIP(S.Template, 'Path',S.Dir);
    testCase.verifyEqual(AI.Image, S.Image, 'Wrong image.');
    testCase.verifyEqual(AI.Mask, S.Mask, 'Wrong mask.');
    testCase.verifyEqual(AI.HeaderData.getVal('CRPIX1'), S.CRPIX(1), 'AbsTol',1e-9, 'The WCS must not change.');
    testCase.verifyEqual(size(AI.CatData.Catalog,1), size(S.XY,1), 'The catalog must not be cropped.');
end

function testSection(testCase)
    % the images, the WCS and the catalog are those of the section
    S   = testCase.TestData;
    Sec = S.Sec;
    AI  = AstroImage.readIP(S.Template, 'Path',S.Dir, 'CCDSEC',Sec);
    testCase.verifyEqual(AI.Image, S.Image(Sec(3):Sec(4), Sec(1):Sec(2)), 'Wrong section of the image.');
    testCase.verifyEqual(AI.Mask, S.Mask(Sec(3):Sec(4), Sec(1):Sec(2)), 'Wrong section of the mask.');
    testCase.verifyEqual(AI.PSF, S.PSF, 'RelTol',single(1e-5), 'The PSF must not be cropped.');
    testCase.verifyEqual([AI.HeaderData.getVal('CRPIX1'), AI.HeaderData.getVal('CRPIX2')], S.CRPIX-Sec([1 3])+1, 'AbsTol',1e-9, 'Wrong CRPIX.');
    testCase.verifyEqual([AI.HeaderData.getVal('NAXIS1'), AI.HeaderData.getVal('NAXIS2')], [41 61], 'Wrong NAXIS.');
    In  = S.XY(:,1)>=Sec(1) & S.XY(:,1)<=Sec(2) & S.XY(:,2)>=Sec(3) & S.XY(:,2)<=Sec(4);
    testCase.assumeTrue(any(In) && ~all(In));
    testCase.verifyEqual(AI.CatData.getCol({'X','Y','Flux'}), [S.XY(In,:)-Sec([1 3])+1, find(In)], 'AbsTol',1e-9, 'Wrong sources or positions.');
end

%% Helpers

function setupOnce(testCase)
    % write an image with a WCS, a mask, a PSF and a catalog
    rng(1);
    Nx      = 120;
    Ny      = 150;
    S.Sec   = [31 71 42 102];
    S.CRPIX = [55.5 80.25];
    S.Image = rand(Ny,Nx,'single');
    S.Mask  = uint32(randi(1000,Ny,Nx));
    S.PSF   = single(imUtil.kernel2.gauss(1.5, [15 15]));
    S.XY    = [rand(60,1).*Nx, rand(60,1).*Ny];
    S.Dir   = tempname;
    mkdir(S.Dir);

    AI              = AstroImage({S.Image});
    AI.Mask         = S.Mask;
    AI.PSFData.Data = S.PSF;
    AI.CatData      = AstroCatalog({[S.XY, (1:60).']}, 'ColNames',{'X','Y','Flux'});
    AI.HeaderData.Data = {'CTYPE1','RA---TAN',''; 'CTYPE2','DEC--TAN',''; 'CUNIT1','deg',''; 'CUNIT2','deg',''; ...
                          'CRVAL1',150,''; 'CRVAL2',20,''; 'CRPIX1',S.CRPIX(1),''; 'CRPIX2',S.CRPIX(2),''; ...
                          'CD1_1',3e-4,''; 'CD1_2',0,''; 'CD2_1',0,''; 'CD2_2',3e-4,''};
    Base       = 'LAST.01.01.01_20260101.000001.000_clear_1_001_001_001_sci_proc_';
    S.Template = [Base, '*'];
    for Prod={'Image','Mask','PSF','Cat'}
        AI.write1(fullfile(S.Dir, sprintf('%s%s_1.fits',Base,Prod{1})), Prod{1});
    end
    testCase.TestData = S;
end

function teardownOnce(testCase)
    rmdir(testCase.TestData.Dir, 's');
end
