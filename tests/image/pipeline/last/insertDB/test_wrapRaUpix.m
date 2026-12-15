function tests = test_wrapRaUpix
    % Correction of RA and of the healpix indices of old visits, issue #1564 (no database, no network)
    tests = functiontests(localfunctions);
end

function testWrongIndexIsRecomputed(testCase)
    % an image of 2023-11-06 processed with lv1.2.1: wrong index 322475 in its header
    T = struct('ra',-0.5636, 'dec',69.9119, 'upix_par',uint64(1), 'upix_low',uint64(322475), 'upix_hig',uint64(1));
    [T, Nupix, Nra] = pipeline.last.insertDB.util.wrapRaUpix(T);
    testCase.verifyEqual(T.ra, 359.4364, 'AbsTol',1e-10);
    testCase.verifyEqual(T.upix_low, uint64(513887));
    testCase.verifyEqual([Nupix, Nra], [1, 1]);
end

function testIndicesAgreeWithThePosition(testCase)
    % RA shifted by whole turns gives the same row; a row without indices gets them
    [RA, Dec] = meshgrid([0.001, 10, 123.4, 270, 359.999], [-89, -50, -30, 0, 41, 42, 70, 89.5]);
    Ref = makeRows(RA(:), Dec(:));
    for Shift = [-360, 360]
        T = Ref;
        T.ra  = Ref.ra + Shift;
        T.ra1 = Ref.ra1 + Shift;
        T.upix_par(:) = 1;   T.upix_low(:) = 1;   T.upix_hig(:) = 1;
        [T, Nupix, Nra] = pipeline.last.insertDB.util.wrapRaUpix(T);
        testCase.verifyEqual(T.ra,  Ref.ra,  'AbsTol',1e-9);
        testCase.verifyEqual(T.ra1, Ref.ra1, 'AbsTol',1e-9);
        testCase.verifyEqual([T.upix_par, T.upix_low, T.upix_hig], [Ref.upix_par, Ref.upix_low, Ref.upix_hig]);
        testCase.verifyEqual([Nupix, Nra], [numel(RA), numel(RA)]);
    end
    T = Ref;
    T.upix_par(2) = 0;   T.upix_low(2) = 0;   T.upix_hig(2) = 0;
    [T, Nupix, Nra] = pipeline.last.insertDB.util.wrapRaUpix(T);
    testCase.verifyEqual(T, Ref);
    testCase.verifyEqual([Nupix, Nra], [1, 0]);
end

function testGoodRowsAreNotChanged(testCase)
    % indices of rows with RA in range are kept as they are in the file, even if others are corrected
    T = makeRows([10; -0.5; 20], [50; 50; 50]);
    T.upix_low(1) = 7;
    T.ra1(1) = -0.1;   % only a corner is out of range
    [T, Nupix, Nra] = pipeline.last.insertDB.util.wrapRaUpix(T);
    testCase.verifyEqual(T.upix_low(1), uint32(7));
    testCase.verifyEqual(T.ra1(1), 359.9, 'AbsTol',1e-9);
    testCase.verifyEqual([Nupix, Nra], [1, 2]);
end

function testEdges(testCase)
    % tiny negative RA does not become 360; NaN, missing columns and empty columns pass
    T = makeRows([-1e-15; 360; NaN], [10; 10; 10]);
    T.upix_par(3) = 0;   T.upix_low(3) = 0;   T.upix_hig(3) = 0;
    [T, Nupix] = pipeline.last.insertDB.util.wrapRaUpix(T);
    testCase.verifyEqual(T.ra, [0; 0; NaN]);
    testCase.verifyEqual(T.upix_low(3), uint32(0));
    testCase.verifyEqual(Nupix, 2);

    S = struct('ra',-1, 'dec',0);
    testCase.verifyEqual(pipeline.last.insertDB.util.wrapRaUpix(S), struct('ra',359, 'dec',0));
    E = makeRows(zeros(0,1), zeros(0,1));
    testCase.verifyEqual(pipeline.last.insertDB.util.wrapRaUpix(E), E);
end

% helpers

function T = makeRows(RA, Dec)
    % rows in the column types of src_visit, with correct indices
    Index = @(Nside) celestial.healpix.ang2pix(Nside, RA, Dec, 'CooUnits','deg', 'UniqueID',true);
    T = struct('ra',RA, 'dec',Dec, 'ra1',RA + 0.1.*(RA < 359), ...
               'upix_par',uint16(Index(2^3)), 'upix_low',uint32(Index(2^8)), 'upix_hig',uint64(Index(2^16)));
end
