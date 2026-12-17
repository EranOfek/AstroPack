function tests = test_AstroImage_expNotShared
    % Unit tests for the exposure image (Exp) of AstroImage: every object must have its own (issue #1571).

    tests = functiontests(localfunctions);
end

%% Test Functions

function testExpIsNotShared(testCase)
    % setting Exp in one object does not change another one
    A = AstroImage({ones(10)}, 'Exp',{3.*ones(10)});
    B = AstroImage({ones(20)}, 'Exp',{5.*ones(20)});
    testCase.verifyEqual(A.Exp, 3.*ones(10), 'Exp of the first object changed.');
    testCase.verifyEqual(B.Exp, 5.*ones(20), 'Wrong Exp of the second object.');
    testCase.verifyEmpty(AstroImage({ones(5)}).Exp, 'An image read without Exp must not have one.');
end

function testArrayElements(testCase)
    % elements of an array do not share Exp
    AI        = AstroImage([2 2]);
    AI(1).Exp = 1;
    AI(4).Exp = 4;
    testCase.verifyEqual(AI(1).Exp, 1, 'Exp of the first element changed.');
    testCase.verifyEqual(AI(4).Exp, 4, 'Wrong Exp of the last element.');
    testCase.verifyTrue(isempty(AI(2).Exp) && isempty(AI(3).Exp), 'Exp appeared in other elements.');
end

function testCropOfAnotherObject(testCase)
    % cropping an image without Exp neither fails nor crops Exp of another object
    A = AstroImage({ones(50)}, 'Exp',{3.*ones(50)});
    B = AstroImage({ones(200)});
    B.crop([1 20 1 20]);
    testCase.verifySize(A.Exp, [50 50], 'Exp of another object was cropped.');
    C = AstroImage({ones(200)});
    C.crop([150 190 150 190]);
    testCase.verifySize(C.Image, [41 41], 'Wrong size of the cropped image.');
    testCase.verifyEmpty(C.Exp, 'Exp appeared after the crop.');
end

function testSumOfImages(testCase)
    % the sum has the sum of Exp, and the operands do not change
    A = AstroImage({ones(5)}, 'Exp',{ones(5)});
    B = AstroImage({ones(5)}, 'Exp',{2.*ones(5)});
    C = A + B;
    testCase.verifyEqual([A.Exp(1) B.Exp(1) C.Exp(1)], [1 2 3], 'Wrong Exp of the images or of their sum.');
end

function testCoaddsKeepTheirExp(testCase)
    % coadds of 2, 3 and 4 images keep their own number of images
    rng(1);
    for K=1:1:3
        AI = AstroImage([K+1 1]);
        for I=1:1:K+1
            AI(I) = AstroImage({1+0.1.*rand(10)}, 'Var',{ones(10)}, 'Back',{0.5.*ones(10)});
        end
        Coadd(K) = imProc.stack.coaddW(AI, 'StackMethod','sigmaclip', 'FluxMatch',[], 'AddMask',false, 'AddCoaddN',true); %#ok<AGROW>
    end
    testCase.verifyEqual(arrayfun(@(C) double(max(C.Exp(:))), Coadd), [2 3 4], 'Exp of the coadds was overwritten.');
end
