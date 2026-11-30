function tests = test_pix2ang
    % Unit tests for celestial.healpix.pix2ang.

    tests = functiontests(localfunctions);
end

%% Test Functions

function testCentersInValidRanges(testCase)
    % Pixel centers lie in lon [-pi,pi] (wrapped) and lat [-pi/2,pi/2].
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 16;
    Pix = int64(0:(12 * NSide^2 - 1));
    [Lon, Lat] = celestial.healpix.pix2ang(NSide, Pix);
    testCase.verifyLessThanOrEqual(Lat, pi/2);
    testCase.verifyGreaterThanOrEqual(Lat, -pi/2);
    testCase.verifyGreaterThanOrEqual(Lon, 0);
    testCase.verifyLessThanOrEqual(Lon, 2*pi + 1e-10);
end

function testRoundTripToAng2Pix(testCase)
    % Centers map back to the same pixel via ang2pix.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 32;
    Pix = int64([0, 10, 100, 500, 2000]);
    [Lon, Lat] = celestial.healpix.pix2ang(NSide, Pix);
    Rebuilt = celestial.healpix.ang2pix(NSide, Lon, Lat);
    testCase.verifyEqual(int64(Rebuilt(:)), Pix(:));
end

function testCooUnitsDegScaling(testCase)
    % CooUnits 'deg' scales output by 180/pi relative to radians.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 16;
    Pix = int64(197);
    [LonRad, LatRad] = celestial.healpix.pix2ang(NSide, Pix, 'CooUnits', 'rad');
    [LonDeg, LatDeg] = celestial.healpix.pix2ang(NSide, Pix, 'CooUnits', 'deg');
    testCase.verifyEqual(LonDeg, LonRad * 180/pi, 'AbsTol', 1e-10);
    testCase.verifyEqual(LatDeg, LatRad * 180/pi, 'AbsTol', 1e-10);
end

function testUniqueIdInput(testCase)
    % UniqueID=true decodes FullID before coordinate lookup.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 16;
    Pix = int64(100);
    UniqueId = celestial.healpix.pix2uniqueId(NSide, Pix);
    [Lon1, Lat1] = celestial.healpix.pix2ang(NSide, Pix);
    [Lon2, Lat2] = celestial.healpix.pix2ang(NSide, UniqueId, 'UniqueID', true);
    testCase.verifyEqual(Lon1, Lon2, 'AbsTol', 1e-12);
    testCase.verifyEqual(Lat1, Lat2, 'AbsTol', 1e-12);
end

function testIntegerTypesMatchDouble(testCase)
    % double, int64, uint64 and int32 pixel indices give identical results.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 2^16;
    Pix = [0, 1, 12345, 4*NSide^2, 12*NSide^2 - 1];
    for Type = {'nested', 'ring'}
        [LonD, LatD] = celestial.healpix.pix2ang(NSide, Pix, 'Type', Type{1});
        [LonI, LatI] = celestial.healpix.pix2ang(NSide, int64(Pix), 'Type', Type{1});
        [LonU, LatU] = celestial.healpix.pix2ang(NSide, uint64(Pix), 'Type', Type{1});
        [LonS, LatS] = celestial.healpix.pix2ang(16, int32(197), 'Type', Type{1});
        [LonR, LatR] = celestial.healpix.pix2ang(16, 197, 'Type', Type{1});
        testCase.verifyEqual([LonI, LatI], [LonD, LatD]);
        testCase.verifyEqual([LonU, LatU], [LonD, LatD]);
        testCase.verifyEqual([LonS, LatS], [LonR, LatR]);
    end
end

function testHighNsideAgainstHealpy(testCase)
    % uint64 pixels at Nside 2^20 and 2^29 (incl. polar pixels) match healpy 1.16.6.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    % Reference [Lon, Lat] (rad) from healpy.pix2ang for pixels
    % [0, 1, N^2-1, 4N^2+12345, 6N^2, 12N^2-2, 12N^2-1]
    Ref.k20.nested = [0.7853981633974483, 6.357828774561369e-07;
                      0.7853989124115048, 1.2715657551343185e-06;
                      0.7853981633974483, 1.570795548123078;
                      6.28318455816553,  -0.7296082436900662;
                      3.141592653589793, -0.7297268032350517;
                      5.497786394768081, -1.271565755356363e-06;
                      5.497787143782138, -6.357828776781815e-07];
    Ref.k20.ring   = [0.7853981633974483, 1.570795548123078;
                      2.356194490192345,  1.570795548123078;
                      4.3994192708820945, 0.9851109461510731;
                      3.1600865596609276, 0.3398369094541218;
                      3.1415934026038497, 0.0;
                      3.9269908169872414, -1.570795548123078;
                      5.497787143782138, -1.570795548123078];
    Ref.k29.nested = [0.7853981633974483, 1.2417633588057697e-09;
                      0.7853981648603663, 2.4835267176115394e-09;
                      0.7853981633974483, 1.570796325274053;
                      6.2831853057166684, -0.7297274229869251;
                      3.141592653589793, -0.7297276545609659;
                      5.497787142319219, -2.4835269396561444e-09;
                      5.497787143782138, -1.2417635808503746e-09];
    Ref.k29.ring   = [0.7853981633974483, 1.570796325274053;
                      2.356194490192345,  1.570796325274053;
                      6.2643747795934015, 0.9851107841272246;
                      3.1416287745000884, 0.3398369094541218;
                      3.141592655052711,  0.0;
                      3.9269908169872414, -1.570796325274053;
                      5.497787143782138, -1.570796325274053];

    for K = [20, 29]
        N2  = bitshift(uint64(1), 2*K);     % Nside^2, exact in uint64
        Pix = [uint64(0); uint64(1); N2 - 1; uint64(4)*N2 + 12345; uint64(6)*N2; ...
               uint64(12)*N2 - 2; uint64(12)*N2 - 1];
        for Type = {'nested', 'ring'}
            [Lon, Lat] = celestial.healpix.pix2ang(2^K, Pix, 'Type', Type{1});
            Expected = Ref.(sprintf('k%d', K)).(Type{1});
            testCase.verifyEqual([Lon, Lat], Expected, 'AbsTol', 1e-13, ...
                sprintf('Nside 2^%d %s', K, Type{1}));
        end
    end
end

function testLastPixelNeedsUint64(testCase)
    % At Nside 2^29 the last pixel index rounds up to 12*Nside^2 in double
    % (an invalid index -> NaN), while the uint64 index is exact.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    LastPix = bitshift(uint64(12), 58) - 1;
    [LonU, LatU] = celestial.healpix.pix2ang(2^29, LastPix);
    [LonD, LatD] = celestial.healpix.pix2ang(2^29, double(LastPix));
    testCase.verifyTrue(all(isfinite([LonU, LatU])));
    testCase.verifyTrue(all(isnan([LonD, LatD])));
end

function testInvalidPixelsGiveNaN(testCase)
    % Negative, too large or non-integer indices give NaN; valid ones are unaffected.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 16;
    NPix  = 12 * NSide^2;
    for Type = {'nested', 'ring'}
        [Lon, Lat] = celestial.healpix.pix2ang(NSide, [-1, 1.5, NaN, NPix, 197], 'Type', Type{1});
        [Lon0, Lat0] = celestial.healpix.pix2ang(NSide, 197, 'Type', Type{1});
        testCase.verifyTrue(all(isnan([Lon(1:4); Lat(1:4)])));
        testCase.verifyEqual([Lon(5), Lat(5)], [Lon0, Lat0]);
        [Lon, Lat] = celestial.healpix.pix2ang(NSide, int64([-1, NPix]), 'Type', Type{1});
        testCase.verifyTrue(all(isnan([Lon; Lat])));
        [Lon, Lat] = celestial.healpix.pix2ang(NSide, uint64(NPix), 'Type', Type{1});
        testCase.verifyTrue(all(isnan([Lon; Lat])));
    end
end

function testInvalidNsideErrors(testCase)
    % Nested ordering requires a power-of-2 Nside; Nside above 2^29 is rejected.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    testCase.verifyError(@() celestial.healpix.pix2ang(12, 0, 'Type', 'nested'), 'pix2ang_nest_mex:nside');
    testCase.verifyError(@() celestial.healpix.pix2ang(2^30, 0, 'Type', 'ring'), 'pix2ang_ring_mex:nside');
    [Lon, Lat] = celestial.healpix.pix2ang(12, 0, 'Type', 'ring');   % ring allows any integer Nside
    testCase.verifyTrue(all(isfinite([Lon, Lat])));
end
