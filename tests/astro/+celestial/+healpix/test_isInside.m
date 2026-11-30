function tests = test_isInside
    % Unit tests for celestial.healpix.isInside (issue #1519).
    tests = functiontests(localfunctions);
end

%% Test Functions

function testCentresAndCorners(testCase)
    % Pixel centres and points just inside the corners are inside their own
    % pixel; points just outside the corners are not.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 16;
    Pix   = [0; 31; 197; 1000; 1535; 3071];
    for Type = {'nested', 'ring'}
        [Lon0, Lat0] = celestial.healpix.pix2ang(NSide, Pix, 'Type', Type{1});
        testCase.verifyTrue(all(celestial.healpix.isInside(NSide, Pix, Lon0, Lat0, 'Type', Type{1})));
        [CLon, CLat] = celestial.healpix.healpixVertices(NSide, Pix, Type{1});
        for Ic = 1:4
            [LonIn,  LatIn]  = localBlend(Lon0, Lat0, CLon(:,Ic), CLat(:,Ic), 0.99);
            [LonOut, LatOut] = localBlend(Lon0, Lat0, CLon(:,Ic), CLat(:,Ic), 1.01);
            testCase.verifyTrue(all(celestial.healpix.isInside(NSide, Pix, LonIn, LatIn, 'Type', Type{1})), ...
                sprintf('%s corner %d inside', Type{1}, Ic));
            testCase.verifyFalse(any(celestial.healpix.isInside(NSide, Pix, LonOut, LatOut, 'Type', Type{1})), ...
                sprintf('%s corner %d outside', Type{1}, Ic));
        end
    end
end

function testScalarIndexManyPoints(testCase)
    % A scalar Index is tested against all points; the output has the size of Lon.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 16;
    [Lon0, Lat0] = celestial.healpix.pix2ang(NSide, [197; 198], 'Type', 'nested');
    Lon = [Lon0(1) Lon0(2) Lon0(1); Lon0(2) Lon0(1) Lon0(2)];
    Lat = [Lat0(1) Lat0(2) Lat0(1); Lat0(2) Lat0(1) Lat0(2)];
    Flag = celestial.healpix.isInside(NSide, 197, Lon, Lat);
    testCase.verifyEqual(Flag, [true false true; false true false]);
end

function testIndexPerPoint(testCase)
    % Index with one pixel per point is compared element by element.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 16;
    Pix = [10; 20; 30];
    [Lon, Lat] = celestial.healpix.pix2ang(NSide, Pix, 'Type', 'nested');
    testCase.verifyEqual(celestial.healpix.isInside(NSide, Pix, Lon, Lat), [true; true; true]);
    testCase.verifyEqual(celestial.healpix.isInside(NSide, [10; 21; 30], Lon, Lat), [true; false; true]);
end

function testIndexTypesHighNside(testCase)
    % double, int64 and uint64 Index agree; uint64 works at Nside 2^29
    % next to the pole, where doubles cannot hold the index exactly.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    NSide = 2^29;
    Pix   = bitshift(uint64(1), 58) - 1;      % last pixel of face 0 (at the north pole)
    [Lon, Lat] = celestial.healpix.pix2ang(NSide, Pix, 'Type', 'nested');
    testCase.verifyTrue(celestial.healpix.isInside(NSide, Pix, Lon, Lat));
    testCase.verifyTrue(celestial.healpix.isInside(NSide, int64(Pix), Lon, Lat));
    testCase.verifyFalse(celestial.healpix.isInside(NSide, Pix - 1, Lon, Lat));

    NSide = 64;
    [Lon, Lat] = celestial.healpix.pix2ang(NSide, 777, 'Type', 'ring');
    testCase.verifyTrue(celestial.healpix.isInside(NSide, 777, Lon, Lat, 'Type','ring'));
    testCase.verifyTrue(celestial.healpix.isInside(NSide, int64(777), Lon, Lat, 'Type','ring'));
    testCase.verifyTrue(celestial.healpix.isInside(NSide, uint64(777), Lon, Lat, 'Type','ring'));
end

function testInvalidIndexIsFalse(testCase)
    % Negative, non-integer and NaN indices match no point.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    [Lon, Lat] = celestial.healpix.pix2ang(16, 0, 'Type', 'nested');
    L = repmat(Lon, 4, 1);
    B = repmat(Lat, 4, 1);
    testCase.verifyEqual(celestial.healpix.isInside(16, [-1; 0.5; NaN; 0], L, B), [false; false; false; true]);
    testCase.verifyFalse(celestial.healpix.isInside(16, int64(-1), Lon, Lat));
end

function testCooUnitsDeg(testCase)
    % CooUnits 'deg' gives the same result as radians.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    [Lon, Lat] = celestial.healpix.pix2ang(32, 4000, 'Type', 'nested');
    testCase.verifyTrue(celestial.healpix.isInside(32, 4000, rad2deg(Lon), rad2deg(Lat), 'CooUnits','deg'));
end

function testSizeMismatchErrors(testCase)
    % Index with a wrong number of elements, or Lon/Lat of different sizes, errors.
    celestial.healpix.HealpixTestHelper.assumeCoreAngPixMex(testCase);

    testCase.verifyError(@() celestial.healpix.isInside(16, [1 2], [1 2 3], [0 0 0]), ?MException);
    testCase.verifyError(@() celestial.healpix.isInside(16, 1, [1 2 3], [0 0]), ?MException);
end

%% Local Functions

function [Lon, Lat] = localBlend(Lon0, Lat0, Lon1, Lat1, F)
    % point centre + F*(corner - centre), in unit-vector space
    [X0, Y0, Z0] = sph2cart(Lon0, Lat0, 1);
    [X1, Y1, Z1] = sph2cart(Lon1, Lat1, 1);
    [Lon, Lat] = cart2sph(X0 + F.*(X1 - X0), Y0 + F.*(Y1 - Y0), Z0 + F.*(Z1 - Z0));
end
