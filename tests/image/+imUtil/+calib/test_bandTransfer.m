function tests = test_bandTransfer
    % Unit tests for imUtil.calib.bandTransfer and its helpers
    % (resolveBandCurve, bandSynMag, fitBandTransferColorLaw, picklesLibraryFnu).
    % Author : D. Kovaleva (Dec 2026)
    % Example: runtests('tests/image/+imUtil/+calib/test_bandTransfer.m')
    tests = functiontests(localfunctions);
end

function testIdentityIsZero(TestCase)
    % Source = target: every method must return exactly zero.
    Color = [0.3; 0.9; 1.8];
    for M = {'colorlaw','powerlaw'}
        DM = imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','r'}, 'Method', M{1}, 'Color', Color);
        verifyEqual(TestCase, DM, zeros(3,1), 'AbsTol', 1e-10, M{1});
    end
    L  = (3000:5:11000)';
    DM = imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','r'}, 'Method', 'spectrum', ...
            'Spec', [ones(size(L)), L./5000], 'SpecWave', L);
    verifyEqual(TestCase, DM, [0; 0], 'AbsTol', 1e-12);
end

function testFlatFnuIsZeroInAB(TestCase)
    % A flat F_nu spectrum has the same AB magnitude in every band.
    L  = (1150:5:25000)';
    DM = imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','g'}, 'Method', 'spectrum', ...
            'Spec', ones(size(L)), 'SpecWave', L, 'SpecUnits', 'fnu');
    verifyEqual(TestCase, DM, 0, 'AbsTol', 1e-10);
end

function testVegaIsZeroInVega(TestCase)
    % Vega has magnitude 0 in every Vega-system band, so its transfer is 0.
    V  = astro.mag.specVega;
    DM = imUtil.calib.bandTransfer({'SDSS','r'}, {'Johnson','V'}, 'Method', 'spectrum', ...
            'Spec', V(:,2), 'SpecWave', V(:,1), ...
            'SourceArgs', {'MagSystem','Vega'}, 'TargetArgs', {'MagSystem','Vega'});
    verifyEqual(TestCase, DM, 0, 'AbsTol', 1e-10);
end

function testPhotCalibTransCurveIsTheModel(TestCase)
    % The PhotCalibTrans curve (Norm dropped) equals the model's own
    % transmission, and a reference atmosphere with the fitted values
    % rebuilds the same curve.
    PC = localPC();
    W  = PC.TransWvl(:);
    Tm = PC.TransModel.evaluateAllFunParInput(W);
    Tm = Tm(:) ./ max(Tm);
    C  = imUtil.calib.resolveBandCurve(PC);
    verifyEqual(TestCase, interp1(C.Lambda, C.T, W), Tm, 'AbsTol', 1e-12);
    C2 = imUtil.calib.resolveBandCurve(PC, 'Atmosphere', struct('ZenithAngle_deg', 45));
    verifyEqual(TestCase, C2.T, C.T, 'AbsTol', 1e-12);
    verifyEqual(TestCase, C.MagSystem, 'RefSlope');
    verifyEqual(TestCase, C.RefSpecSlope, PC.RefSpecSlope);
end

function testPhotCalibTransMagMatchesEvaluateZP(TestCase)
    % A star whose spectrum IS the PhotCalibTrans reference has m_pc = 0;
    % in AB through the same throughput it is -(ZP(alpha)-ZP(0)), with the
    % ZPs from PhotCalibTrans.evaluateZP.
    PC  = localPC();
    C   = imUtil.calib.resolveBandCurve(PC);
    DM  = imUtil.calib.bandTransfer(PC, PC, 'Method', 'spectrum', 'Spec', C.RefFnu, ...
              'SpecWave', C.Lambda, 'SpecUnits', 'fnu', 'TargetArgs', {'MagSystem','AB'});
    ZPa = PC.evaluateZP('RefSpecSlopePerSource', PC.RefSpecSlope);
    ZP0 = PC.evaluateZP('RefSpecSlopePerSource', 0);
    % 1e-5 mag: the curve is resampled from TransWvl onto the 5 A grid.
    verifyEqual(TestCase, DM, -(ZPa - ZP0), 'AbsTol', 1e-5, ...
        'PhotCalibTrans->AB offset must equal -(ZP(alpha)-ZP(0)) from evaluateZP.');
end

function testAtmosphereNoneRemovesAtmosphere(TestCase)
    % Above the atmosphere the throughput is higher at every wavelength.
    PC  = localPC();
    Cf  = imUtil.calib.resolveBandCurve(PC, 'Atmosphere', 'fitted');
    Cn  = imUtil.calib.resolveBandCurve(PC, 'Atmosphere', 'none');
    % Curves are peak-normalized, so compare shapes: the ratio is the
    % atmosphere up to a constant, and it is not flat.
    Ok = Cf.T > 0.05;
    Ratio = Cf.T(Ok) ./ Cn.T(Ok);
    verifyGreaterThan(TestCase, max(Ratio) - min(Ratio), 0.01, ...
        'The atmosphere must change the band shape (blue more absorbed).');
end

function testTableEqualsNamedFilter(TestCase)
    % A [lambda T] table of a named filter gives the same transfer.
    A   = AstroTransmission.getFilt('SDSS', 'g');
    Tab = [A.Wave(:), A.Tran(:)];
    Col = [0.5; 1.0; 2.0];
    D1  = imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','g'}, 'Color', Col, 'Method', 'powerlaw');
    D2  = imUtil.calib.bandTransfer({'SDSS','r'}, Tab, 'Color', Col, 'Method', 'powerlaw');
    verifyEqual(TestCase, D2, D1, 'AbsTol', 1e-3);
end

function testResolvedCurveKeepsMagSystem(TestCase)
    % A resolved curve passed back in keeps its magnitude system.
    C  = imUtil.calib.resolveBandCurve({'SDSS','g'}, 'MagSystem', 'Vega');
    C2 = imUtil.calib.resolveBandCurve(C, 'Lambda', (3000:2:9000)');
    verifyEqual(TestCase, C2.MagSystem, 'Vega');
end

function testColorLawSanity(TestCase)
    % SDSS g-r of a solar-type star (BP-RP ~0.82) is ~0.45-0.5; the law is
    % monotonic over F-K stars; out-of-range colors give NaN.
    [DM, I] = imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','g'}, ...
                  'Color', [0.82; 0.5; 1.2; 10; NaN]);
    verifyGreaterThan(TestCase, DM(1), 0.4);
    verifyLessThan(TestCase, DM(1), 0.6);
    verifyLessThan(TestCase, DM(2), DM(1));
    verifyGreaterThan(TestCase, DM(3), DM(1));
    verifyTrue(TestCase, isnan(DM(4)) && isnan(DM(5)));
    verifyEqual(TestCase, I.MethodUsed, ["colorlaw";"colorlaw";"colorlaw";"";""]);
    verifyLessThan(TestCase, I.ColorLaw.RMS, 0.2);
end

function testPowerLawMatchesExactPowerLawSpectrum(TestCase)
    % For a true power-law spectrum, 'powerlaw' (from its synthetic BP-RP)
    % reproduces the exact 'spectrum' integral.
    L     = (1150:5:25000)';
    Alpha = [0.5, 2, 4];
    F     = (L ./ 5500) .^ Alpha;
    BP    = imUtil.calib.resolveBandCurve({'GAIA','BP'}, 'MagSystem', 'Vega');
    RP    = imUtil.calib.resolveBandCurve({'GAIA','RP'}, 'MagSystem', 'Vega');
    Col   = imUtil.calib.bandSynMag(F, BP) - imUtil.calib.bandSynMag(F, RP);
    Dex   = imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','g'}, 'Method', 'spectrum', ...
                'Spec', F, 'SpecWave', L, 'SpecUnits', 'fnu');
    [Dpl, I] = imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','g'}, 'Method', 'powerlaw', 'Color', Col);
    verifyEqual(TestCase, Dpl, Dex, 'AbsTol', 1e-3);
    verifyEqual(TestCase, I.Alpha, Alpha(:), 'AbsTol', 0.02);
end

function testHybridFallsBackToColorLaw(TestCase)
    % Sources without a covering spectrum get the color law.
    L    = (3360:20:10200)';                       % Gaia XP-like range
    Spec = [ones(size(L)), NaN(size(L))];
    [DM, I] = imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','g'}, 'Method', 'hybrid', ...
                  'Spec', Spec, 'SpecWave', L, 'SpecUnits', 'fnu', 'Color', [0.8; 0.8]);
    verifyEqual(TestCase, I.MethodUsed, ["spectrum"; "colorlaw"]);
    verifyEqual(TestCase, DM(1), 0, 'AbsTol', 1e-10);
    verifyTrue(TestCase, isfinite(DM(2)));
end

function testSpectrumCoverageRejects(TestCase)
    % A spectrum that misses most of the target band gives NaN.
    L  = (5000:10:9000)';
    [DM, I] = imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','u'}, 'Method', 'spectrum', ...
                  'Spec', ones(size(L)), 'SpecWave', L);
    verifyTrue(TestCase, isnan(DM));
    verifyLessThan(TestCase, I.Coverage(2), 0.99);
end

function testTemplateMethodRuns(TestCase)
    % Per-star Pickles templates: finite and close to the color law for
    % ordinary dwarfs.
    Col = [0.7; 1.0; 1.4];
    Dt  = imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','g'}, 'Method', 'template', ...
              'Color', Col, 'G', [12;12;12]);
    Dc  = imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','g'}, 'Color', Col);
    verifyTrue(TestCase, all(isfinite(Dt)));
    verifyLessThan(TestCase, max(abs(Dt - Dc)), 0.25);
end

function testErrors(TestCase)
    verifyError(TestCase, @() imUtil.calib.resolveBandCurve({'SDSS','g'}, ...
        'Atmosphere', struct('Airmas', 1.2)), 'imUtil:calib:resolveBandCurve:UnknownAtmField');
    verifyError(TestCase, @() imUtil.calib.resolveBandCurve({'SDSS','g'}, 'Atmosphere', 'fitted'), ...
        'imUtil:calib:resolveBandCurve:FittedNeedsPC');
    verifyError(TestCase, @() imUtil.calib.fitBandTransferColorLaw({'SDSS','r'}, {'SDSS','g'}, ...
        'Library', 'Phoenix'), 'imUtil:calib:fitBandTransferColorLaw:NotImplemented');
    verifyError(TestCase, @() imUtil.calib.bandTransfer({'SDSS','r'}, {'SDSS','g'}), ...
        'imUtil:calib:bandTransfer:NoColor');
end

% ---------------------------------------------------------------------
function PC = localPC()
    % A PhotCalibTrans with the default LAST transmission model.
    [FC, ~] = imUtil.calib.predefSeqCompositeFun();
    PC = PhotCalibTrans;
    PC.TransModel = tools.math.fun.CompositeFun.model(FC.LASTFunList, 'UseTran2D', false);
end
