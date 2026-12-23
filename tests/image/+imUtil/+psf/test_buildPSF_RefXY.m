function tests = test_buildPSF_RefXY
    % Test the selection of the PSF stars by reference positions ('RefXY' of
    % imUtil.psf.buildPSF), issue #1514
    % Author : Dana Kovaleva (Dec 2026)
    % Example: runtests('tests/image/+imUtil/+psf/test_buildPSF_RefXY')
    tests = functiontests(localfunctions);
end

function setupOnce(TestCase)
    % 40 narrow stars and 120 wide false sources on a grid
    rng(1);
    Size    = 900;
    [GX,GY] = meshgrid(40:62:860, 40:62:860);
    Ind     = randperm(numel(GX), 160);
    X       = GX(Ind).';
    Y       = GY(Ind).';
    Sigma   = [1.5.*ones(40,1); 5.*ones(120,1)];
    Image   = 100 + 3.*randn(Size, Size);
    [MX,MY] = meshgrid(-25:25, -25:25);
    for I=1:1:numel(X)
        Stamp = exp(-(MX.^2 + MY.^2)./(2.*Sigma(I).^2));
        Image(Y(I)+(-25:25), X(I)+(-25:25)) = Image(Y(I)+(-25:25), X(I)+(-25:25)) + 5000.*Stamp./sum(Stamp(:));
    end
    TestCase.TestData.Image = single(Image);
    TestCase.TestData.Real  = [X(1:40), Y(1:40)];
    TestCase.TestData.Args  = {'X',X, 'Y',Y, 'SN',repmat([100 200], numel(X), 1), 'Back',100, 'Var',9, 'RadiusPSF',12, 'Annulus',[16 20]};
end

function testRefXY(TestCase)
    % the false sources make the PSF wide; RefXY removes them
    D = TestCase.TestData;
    [~, PsfAll] = imUtil.psf.buildPSF(D.Image, D.Args{:});
    [Res, Psf]  = imUtil.psf.buildPSF(D.Image, D.Args{:}, 'RefXY',D.Real+0.7);
    verifyLessThan(TestCase, max(PsfAll(:))./sum(PsfAll(:)), 0.02);
    verifyEqual(TestCase, double(max(Psf(:))./sum(Psf(:))), 1./(2.*pi.*1.5.^2), 'RelTol',0.1);
    verifyEqual(TestCase, Res.StartNsrc, 40);
end

function testFallback(TestCase)
    % too few matched stars: the same PSF as without RefXY
    D = TestCase.TestData;
    [~, PsfAll] = imUtil.psf.buildPSF(D.Image, D.Args{:});
    [~, Psf]    = imUtil.psf.buildPSF(D.Image, D.Args{:}, 'RefXY',D.Real(1:10,:));
    verifyEqual(TestCase, Psf, PsfAll);
end
