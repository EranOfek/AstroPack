function tests = test_ang2pix
    % Unit tests for celestial.healpix.ang2pix.
    tests = functiontests(localfunctions);
end

%% Test Functions

function testRoundTripNested(testCase)
    % ang2pix(pix2ang(p)) returns the same pixel (nested ordering).
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 16;
    Pix = int64([0, 1, 100, 500, 1000]);
    [Lon, Lat] = celestial.healpix.pix2ang(NSide, Pix, 'Type', 'nested');
    Rebuilt = celestial.healpix.ang2pix(NSide, Lon, Lat, 'Type', 'nested');
    testCase.verifyEqual(int64(Rebuilt(:)), Pix(:));
end

function testRoundTripRing(testCase)
    % ang2pix(pix2ang(p)) round-trip for ring ordering.
    celestial.healpix.HealpixTestHelper.assumeMex(testCase, 'ang2pix_ring');
    celestial.healpix.HealpixTestHelper.assumeMex(testCase, 'pix2ang_ring');

    NSide = 16;
    Pix = int64([0, 50, 200]);
    [Lon, Lat] = celestial.healpix.pix2ang(NSide, Pix, 'Type', 'ring');
    Rebuilt = celestial.healpix.ang2pix(NSide, Lon, Lat, 'Type', 'ring');
    testCase.verifyEqual(int64(Rebuilt(:)), Pix(:));
end

function testCooUnitsDegMatchesRad(testCase)
    % CooUnits 'deg' and 'rad' produce identical pixel indices.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 8;
    LonDeg = 45.0;
    LatDeg = 30.0;
    PixDeg = celestial.healpix.ang2pix(NSide, LonDeg, LatDeg, ...
        'CooUnits', 'deg', 'Type', 'nested');
    PixRad = celestial.healpix.ang2pix(NSide, deg2rad(LonDeg), deg2rad(LatDeg), ...
        'Type', 'nested');
    testCase.verifyEqual(int64(PixDeg), int64(PixRad));
end

function testUniqueIdOption(testCase)
    % UniqueID=true returns pix2uniqueId encoding.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 16;
    Lon = 1.0;
    Lat = 0.5;
    Pix = celestial.healpix.ang2pix(NSide, Lon, Lat, 'UniqueID', true);
    Expected = celestial.healpix.pix2uniqueId(NSide, ...
        celestial.healpix.ang2pix(NSide, Lon, Lat));
    testCase.verifyEqual(Pix, Expected);
end

function testVectorInput(testCase)
    % Vector lon/lat yields vector pixel indices of the same size.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 8;
    Lon = [0, 0.5, 1.0, 1.5];
    Lat = [0, 0.2, -0.3, 0.4];
    Pix = celestial.healpix.ang2pix(NSide, Lon, Lat);
    testCase.verifyEqual(numel(Pix), numel(Lon));
end

function testHighNsideAgainstHealpy(testCase)
    % Nside 2^20 and 2^29 (incl. points 3e-10 rad from a pole and on both
    % sides of z=2/3) match healpy 1.16.6 ang2pix, nested and ring (issue #1519).
    celestial.healpix.HealpixTestHelper.assumeMex(testCase, 'ang2pix_nested');
    celestial.healpix.HealpixTestHelper.assumeMex(testCase, 'ang2pix_ring');

    Lon = [1; 4; 0.29999999999999999; 2.8999999999999999; 5.5; ...
           0.69999999999999996; 3.2999999999999998; 6.0999999999999996];
    Lat = [0.5; -1.1000000000000001; 1.5707963264948965; -1.5707963197948966; ...
           0.72972765622796631; 1.5207963267948965; -0.72972765622796631; 0];
    Ref.k20.nested = [0x1fd7021e0fs64; 0xa305d765abes64; 0xffffffffffs64; 0x90000000000s64; ...
                      0x36aaa995a99s64; 0xff97105f9es64; 0xaa96959aa55s64; 0x496a6a699a5s64];
    Ref.k20.ring   = [0x31f9a2a2f98s64; 0xb58e5099e7es64; 0x0s64; 0xbfffffffffds64; ...
                      0x200001805c5s64; 0x1eb6c75b0s64; 0xa0000019d0fs64; 0x600001e2253s64];
    Ref.k29.nested = [0x7f5c08783dcbe3s64; 0x28c175d96afabcecs64; 0x3ffffffffffffffs64; 0x2400000000000005s64; ...
                      0xdaaaa656a669965s64; 0x3fe5c417e7beb6es64; 0x2aa5a566a95559aas64; 0x125a9a9a66959666s64];
    Ref.k29.ring   = [0xc7e68d4545f306es64; 0x2d6393f91cac9e88s64; 0x0s64; 0x2fffffffffffffdfs64; ...
                      0x8000000300b8a5bs64; 0x7adab9c5d61b4s64; 0x28000000033a1fd0s64; 0x180000003c44a76as64];
    for K = [20, 29]
        for Type = {'nested', 'ring'}
            Pix = celestial.healpix.ang2pix(2^K, Lon, Lat, 'Type', Type{1});
            testCase.verifyEqual(Pix, Ref.(sprintf('k%d', K)).(Type{1}), ...
                sprintf('Nside 2^%d %s', K, Type{1}));
        end
    end
end

function testSingleInputMatchesDouble(testCase)
    % single coordinates give the same pixels as their double values (issue #1519).
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    Lon = single([1; 2; 3]);
    Lat = single([0.1; 0.5; -0.3]);
    testCase.verifyEqual(celestial.healpix.ang2pix(256, Lon, Lat), ...
                         celestial.healpix.ang2pix(256, double(Lon), double(Lat)));
end

function testInvalidNsideErrors(testCase)
    % Nside outside 1..2^29, non-integer, or not a power of 2 (nested) errors.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    testCase.verifyError(@() celestial.healpix.ang2pix(0, 1, 0.5), 'ang2pix_nest_mex:nside');
    testCase.verifyError(@() celestial.healpix.ang2pix(2^30, 1, 0.5), 'ang2pix_nest_mex:nside');
    testCase.verifyError(@() celestial.healpix.ang2pix(12, 1, 0.5), 'ang2pix_nest_mex:nside');
    testCase.verifyError(@() celestial.healpix.ang2pix(2.5, 1, 0.5, 'Type','ring'), 'ang2pix_ring_mex:nside');
    testCase.verifyEqual(size(celestial.healpix.ang2pix(12, 1, 0.5, 'Type','ring')), [1 1]);
end
