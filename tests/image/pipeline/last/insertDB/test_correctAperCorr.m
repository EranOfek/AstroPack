function tests = test_correctAperCorr
    % Unit tests for pipeline.last.insertDB.util.correctAperCorr (issue #1535).
    %
    % Synthetic visit: one coadd catalog and three epoch catalogs of the same
    % crop with a known bilinear surface in the header, a known constant offset
    % of the epoch, half of the stars below the S/N cut and unrelated stars.
    % The epochs differ by the pipeline version only: "scalar" (one constant
    % applied), "surface" (the coadd's surface applied) and a present version.
    % Author : D. Kovaleva (Dec 2026)
    % Example: runtests('tests/image/pipeline/last/insertDB/test_correctAperCorr.m')
    tests = functiontests(localfunctions);
end

%% Test Functions

function testScalarGetsSurfaceAndEpochConstant(TestCase)
    % "scalar": MAG - applied constant + surface + epoch shift.
    D = localVisit();
    [Cat, Info] = localRun(D, 'CoaddCat',D.CoaddCat, 'CoaddHead',D.CoaddHead);
    verifyEqual(TestCase, Info.Kind(1), "scalar");
    verifyEqual(TestCase, Info.Status(1,:), repmat("corrected", 1, 2));
    verifyTrue(TestCase, Info.Fitted(1));
    verifyEqual(TestCase, Info.Nstars(1), sum(D.SN > 30), 'AbsTol', 2, 'Wrong number of matched stars.');
    verifyEqual(TestCase, Info.Shift(1,:), D.Off, 'AbsTol', 0.002, 'The epoch offset is not recovered.');
    verifyEqual(TestCase, Info.Applied(1,:), D.Applied, 'AbsTol', 1e-10);
    for It = 1:2
        Expected = D.Base(:,It) + D.Surf(:,It) + Info.Shift(1,It);
        verifyEqual(TestCase, Cat(1).getCol(D.Mags{It}), Expected, 'AbsTol', 1e-10);
    end
end

function testSurfaceGetsEpochShift(TestCase)
    % "surface": MAG + epoch shift; the header APC0 gets the epoch constant.
    D = localVisit();
    Old = D.Cat(2).getCol('MAG_PSF');
    [Cat, Info] = localRun(D, 'CoaddCat',D.CoaddCat, 'CoaddHead',D.CoaddHead);
    verifyEqual(TestCase, Info.Kind(2), "surface");
    verifyEqual(TestCase, Cat(2).getCol('MAG_PSF') - Old, repmat(Info.Shift(2,2), numel(Old), 1), 'AbsTol', 1e-10);
    verifyEqual(TestCase, D.Head(2).getVal('APC0_PS'), D.C0(2) + Info.Shift(2,2), 'AbsTol', 1e-12);
    verifyEqual(TestCase, Info.APC0(2,2), D.C0(2) + Info.Shift(2,2), 'AbsTol', 1e-12);
end

function testPresentVersionUnchanged(TestCase)
    % lv1.4.0-7 and later fit the constant themselves: left as they are.
    D = localVisit();
    Old = D.Cat(3).getCol('MAG_PSF');
    [Cat, Info] = localRun(D, 'CoaddCat',D.CoaddCat, 'CoaddHead',D.CoaddHead);
    verifyEqual(TestCase, Info.Status(3,:), repmat("version", 1, 2));
    verifyEqual(TestCase, Cat(3).getCol('MAG_PSF'), Old);
    verifyEqual(TestCase, D.Head(3).getVal('APC0_PS'), D.C0(2));
end

function testTooFewStarsKeepsTheCoaddConstant(TestCase)
    % Fewer than MinStars (10) stars passing the selection: shift 0, header unchanged.
    D = localVisit(8);
    [Cat, Info] = localRun(D, 'CoaddCat',D.CoaddCat, 'CoaddHead',D.CoaddHead);
    verifyFalse(TestCase, Info.Fitted(1));
    verifyEqual(TestCase, Info.Shift(1,:), [0 0]);
    verifyEqual(TestCase, Cat(1).getCol('MAG_PSF'), D.Base(:,2) + D.Surf(:,2), 'AbsTol', 1e-10);
    verifyEqual(TestCase, D.Head(1).getVal('APC0_PS'), D.C0(2));
end

function testWithoutCoaddKeepsTheCoaddConstant(TestCase)
    % No coadd catalogs: the "scalar" epochs get the coadd's surface, the "surface" ones nothing.
    D = localVisit();
    Old = D.Cat(2).getCol('MAG_PSF');
    [Cat, Info] = localRun(D);
    verifyEqual(TestCase, Cat(1).getCol('MAG_PSF'), D.Base(:,2) + D.Surf(:,2), 'AbsTol', 1e-10);
    verifyEqual(TestCase, Cat(2).getCol('MAG_PSF'), Old);
    verifyEqual(TestCase, Info.Shift(1:2,:), zeros(2,2));
end

function testHeaderOnly(TestCase)
    % CorrectCat false: the catalogs are not changed, the headers are.
    D = localVisit();
    Old = D.Cat(1).getCol('MAG_PSF');
    [Cat, Info] = localRun(D, 'CoaddCat',D.CoaddCat, 'CoaddHead',D.CoaddHead, 'CorrectCat',false);
    verifyEqual(TestCase, Cat(1).getCol('MAG_PSF'), Old);
    verifyEqual(TestCase, D.Head(1).getVal('APC0_PS'), Info.APC0(1,2), 'AbsTol', 1e-12);
end

%% Local helpers

function [Cat, Info] = localRun(D, varargin)
    % correctAperCorr on the two tags of the synthetic catalogs
    [Cat, Info] = pipeline.last.insertDB.util.correctAperCorr(D.Cat, D.Head, varargin{:}, ...
        'Tags',["A1","PS"], 'MagCols',["MAG_APER_1","MAG_PSF"], 'FluxCols',["FLUX_APER_1","FLUX_PSF"]);
end

function D = localVisit(Nbright)
    % One crop: coadd + epochs of versions lv1.2.4 ("scalar"), lv1.4.0-6 ("surface")
    % and lv1.4.0-7 (present). Tags A1 and PS only.
    if nargin < 1
        Nbright = [];
    end
    rng(1535);
    N = 400;  Sc = 1.25/3600;
    X = 1 + 1715*rand(N,1);  Y = 1 + 1715*rand(N,1);
    RA = 100 + (X - 858.5)*Sc/cosd(30);  Dec = 30 + (Y - 858.5)*Sc;
    F3 = 10.^(3 + 1.5*rand(N,1));
    xn = (X - 858.5)/857.5;  yn = (Y - 858.5)/857.5;
    D.C0  = [-0.25 0.18];
    Coef  = [D.C0(1) 0.05 0.01 0; D.C0(2) 0.03 -0.02 0.01];   % [APC0 APCX APCY APCXY] of A1, PS
    D.Surf = [Coef(1,1) + Coef(1,2)*xn + Coef(1,3)*yn + Coef(1,4)*xn.*yn, ...
              Coef(2,1) + Coef(2,2)*xn + Coef(2,3)*yn + Coef(2,4)*xn.*yn];
    D.Off  = [-0.004 0.007];
    D.Mags = {'MAG_APER_1', 'MAG_PSF'};
    D.SN   = 30 + 900*rand(N,1);  D.SN(1:2:end) = 10;
    if ~isempty(Nbright)
        D.SN(:) = 10;  D.SN(1:Nbright) = 100;
    end

    % coadd: the needed correction is the surface itself
    FxC = F3 .* 10.^(0.4*(D.Surf + 0.01*randn(N,2)));
    D.CoaddCat  = localCat(X, Y, RA, Dec, F3, FxC, 30 + 900*rand(N,1), zeros(N,2), 25 - 2.5*log10(F3));
    D.CoaddHead = localHead('', Coef, 0.012);

    % epochs: same stars, the needed correction is the surface plus the epoch offset
    Fx = F3 .* 10.^(0.4*(D.Surf + D.Off + 0.01*randn(N,2)));
    M3 = 25 - 2.5*log10(F3);
    D.Base    = 25 - 2.5*log10(Fx);
    D.Applied = [0.02 -0.03];
    Cats = {D.Base + D.Applied, D.Base + D.Surf, D.Base + D.Surf + D.Off};
    Vers = {':lv1.2.4', 'main:lv1.4.0-6-g46e16f2b5', 'main:lv1.4.0-7-gd407b8970'};
    for Ie = 1:3
        D.Cat(Ie)  = localCat(X, Y, RA, Dec, F3, Fx, D.SN, Cats{Ie}, M3);
        D.Head(Ie) = localHead(Vers{Ie}, Coef, []);
    end
    % unrelated bright stars 30 px away from any coadd star
    No = 200;  Xo = 1 + 1715*rand(No,1);  Yo = 1 + 1715*rand(No,1);
    Extra = localCat(Xo, Yo, 100 + (Xo - 858.5)*Sc/cosd(30) + 30*Sc, 30 + (Yo - 858.5)*Sc + 30*Sc, ...
                     1e4*ones(No,1), 1e4*ones(No,2), 100*ones(No,1), 20*ones(No,2), 15*ones(No,1));
    for Ie = 1:3
        Names = D.Cat(Ie).ColNames;
        D.Cat(Ie) = AstroCatalog({[D.Cat(Ie).Catalog; Extra.Catalog]}, 'ColNames', Names);
    end
    D.Base = [D.Base; 20*ones(No,2) - D.Applied];   % so that Base + Applied = 20 for the extra rows
    D.Surf = [D.Surf; nan(No,2)];
    for It = 1:2
        % the surface at the extra rows, evaluated as the function does
        xo = (Xo - 858.5)/857.5;  yo = (Yo - 858.5)/857.5;
        D.Surf(N+1:end, It) = Coef(It,1) + Coef(It,2)*xo + Coef(It,3)*yo + Coef(It,4)*xo.*yo;
    end
end

function Cat = localCat(X, Y, RA, Dec, F3, Fx, SN, Mx, M3)
    Z = zeros(size(X));
    Cat = AstroCatalog({[X Y RA Dec F3 Fx SN Z Z+1 Mx M3]}, ...
        'ColNames', {'X','Y','RA','Dec','FLUX_APER_3','FLUX_APER_1','FLUX_PSF','SN','FLAGS','PSF_CHI2DOF', ...
                     'MAG_APER_1','MAG_PSF','MAG_APER_3'});
end

function H = localHead(Ver, Coef, SNChi2)
    Tags = {'A1', 'PS'};  Keys = {'APC0_', 'APCX_', 'APCY_', 'APCXY_'};
    C = {'CROPID', 5, ''; 'CCDSEC', '[1 1716 1 1716]', ''};
    if ~isempty(Ver)
        C(end+1,:) = {'PIPEVER', Ver, ''};
    end
    if ~isempty(SNChi2)
        C(end+1,:) = {'SNCHI2', SNChi2, ''};
    end
    for It = 1:2
        for Ik = 1:4
            C(end+1,:) = {[Keys{Ik}, Tags{It}], Coef(It,Ik), ''}; %#ok<AGROW>
        end
    end
    H = AstroHeader();
    H.Data = C;
end
