function tests = test_coadd_Proper_varMethod
    % Unit tests for the option VarMethod of imProc.stack.coadd_Proper (issue #1579).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: runtests('tests/image/+imProc/+stack/test_coadd_Proper_varMethod.m')
    tests = functiontests(localfunctions);
end

function testHaloIsNotNoise(testCase)
    % the coadd of images with a strong halo has a noise of 1 only with 'pixdiff'
    AI  = makeEpochs(3e5);
    Map = coaddNoise(AI, {'VarMethod','map'});
    Dif = coaddNoise(AI, {'VarMethod','pixdiff'});
    testCase.verifyLessThan(Map, 0.7);
    testCase.verifyEqual(Dif, 1, 'AbsTol',0.05);
end

function testOrdinaryFieldUnchanged(testCase)
    % without a halo both methods give the same scale
    AI  = makeEpochs(0);
    Map = coaddNoise(AI, {'VarMethod','map'});
    Dif = coaddNoise(AI, {'VarMethod','pixdiff'});
    testCase.verifyEqual(Dif, Map, 'RelTol',0.03);
end

function testDefaultIsMap(testCase)
    % the default result is the one of 'map'
    AI = makeEpochs(3e5);
    [~, Def] = coaddNoise(AI, {});
    [~, Map] = coaddNoise(AI, {'VarMethod','map'});
    testCase.verifyEqual(Def, Map);
end

function testUnknownMethod(testCase)
    AI = makeEpochs(0);
    testCase.verifyError(@() coaddNoise(AI, {'VarMethod','none'}), 'imProc:stack:coadd_Proper:VarMethod');
end

function AI = makeEpochs(HaloFlux)
    % Three registered images with a noise variance of 9 and a halo falling as 1/R^2
    % Input  : - Amplitude of the halo, HaloFlux/(R^2 + 30^2).
    % Output : - A 1 by 3 AstroImage with images, masks and PSFs.
    rng(3);
    Nx    = 512;
    [X,Y] = meshgrid(1:Nx, 1:Nx);
    Halo  = HaloFlux./((X-256).^2 + (Y-256).^2 + 30.^2);
    PSF   = imUtil.kernel2.gauss([1.5 1.5 0], [25 25]);
    AI    = AstroImage([1 3]);
    for Iim=1:numel(AI)
        AI(Iim).Image     = single(200 + Halo + 3.*randn(Nx,Nx));
        AI(Iim).MaskData.Image = zeros(Nx,Nx,'uint32');
        AI(Iim).PSFData.Data   = PSF;
        AI(Iim).HeaderData.replaceVal({'EXPTIME','JD'}, {20, 2461000+Iim});
    end
end

function [Noise, Image] = coaddNoise(AI, CoaddArgs)
    % Proper coadd of copies of the images and its pixel noise
    % Input  : - An AstroImage array.
    %          - A cell array of additional arguments of coadd_Proper.
    % Output : - The noise of the coadd far from the halo center.
    %          - The coadd image.
    Coadd = imProc.stack.coadd_Proper(AI.copy(), 'ZP',[], 'ProperMethod','fft', 'AddMask',false, ...
                    'BackArgs',{'Method',@imUtil.background.modeVar_LogHist, 'Block',[256 256], 'MethodArgs',{{},{}}}, CoaddArgs{:});
    Image = Coadd.Image;
    Noise = double(sqrt(imUtil.background.varPixDiff(Image(20:150,20:490), 'Lag',20)));
end
