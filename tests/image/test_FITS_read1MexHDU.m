function tests = test_FITS_read1MexHDU
    % Unit tests for the HDU number in FITS.read1 with the mex reader.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testSameHDU(testCase)
    % both readers read the same HDU and its header
    for HDU=1:1:3
        [Im, Head]       = FITS.read1(testCase.TestData.File, HDU);
        [ImM, HeadM, N]  = FITS.read1(testCase.TestData.File, HDU, 'UseMex',true);
        testCase.verifyEqual(ImM, Im, sprintf('Different image in HDU %d.',HDU));
        testCase.verifyEqual([getWhich(Head), getWhich(HeadM), N], [HDU HDU HDU], sprintf('Wrong header of HDU %d.',HDU));
    end
end

function testSectionOfHDU(testCase)
    % a section of the second HDU
    Sec = [3 12 5 9];
    Im  = FITS.read1(testCase.TestData.File, 2, 'CCDSEC',Sec);
    ImM = FITS.read1(testCase.TestData.File, 2, 'CCDSEC',Sec, 'UseMex',true);
    testCase.verifySize(ImM, [5 10], 'Wrong size of the section.');
    testCase.verifyEqual(ImM, Im, 'Different section.');
end

function testInfSection(testCase)
    % all Inf is the entire image
    Im  = FITS.read1(testCase.TestData.File, 1);
    ImM = FITS.read1(testCase.TestData.File, 1, 'CCDSEC',[-Inf Inf -Inf Inf], 'UseMex',true);
    testCase.verifyEqual(ImM, Im, 'The entire image must be read.');
end

function testEmptyFirstHDU(testCase)
    % the default HDU is the first one with an image, others are read as numbered
    File = testCase.TestData.FileEmpty;
    [~, Head1] = FITS.read1(File, 1, 'UseMex',true);
    [~, Head3] = FITS.read1(File, 3, 'UseMex',true);
    testCase.verifyEqual([getWhich(Head1), getWhich(Head3)], [2 3], 'Wrong HDU.');
end

%% Helpers

function Val = getWhich(Head)
    % the number which was written to the header of the HDU
    Val = Head{strcmp(Head(:,1),'WHICH'), 2};
end

function setupOnce(testCase)
    % a file with 3 images, and a file without an image in the first HDU
    rng(1);
    Dir = tempname;
    mkdir(Dir);
    testCase.TestData.Dir       = Dir;
    testCase.TestData.File      = fullfile(Dir, 'three.fits');
    testCase.TestData.FileEmpty = fullfile(Dir, 'empty1.fits');
    writeFile(testCase.TestData.File, false);
    writeFile(testCase.TestData.FileEmpty, true);
end

function writeFile(File, IsFirstEmpty)
    % write 3 HDUs with their number in the header
    Fptr = matlab.io.fits.createFile(File);
    for HDU=1:1:3
        if HDU==1 && IsFirstEmpty
            matlab.io.fits.createImg(Fptr, 'byte', []);
        else
            matlab.io.fits.createImg(Fptr, 'single', [20 30]);
            matlab.io.fits.writeImg(Fptr, rand(20,30,'single'));
        end
        matlab.io.fits.writeKey(Fptr, 'WHICH', HDU);
    end
    matlab.io.fits.closeFile(Fptr);
end

function teardownOnce(testCase)
    rmdir(testCase.TestData.Dir, 's');
end
