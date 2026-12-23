% AstroPack Unit-Test
% Target Functions: celestial/coo/topocentricVector.m, celestial/time/barycentricJD.m,
%                   celestial/SolarSys/earthObserverPos.m, celestial/ephem/ephemKepler.m
%
% Brief Description:
% Compares the position and velocity of an observer relative to the Earth
% center with fixed reference numbers (issue #1577).
%
% Detailed Description:
% The reference numbers were calculated with the IAU SOFA library (pyerfa:
% gd2gc, gst06a, pn06a, obl06), so they do not depend on the rotation
% matrices of AstroPack. AstroPack agrees with them to about 2 m.
%
% Author : A.M. Krassilchtchikov (Dec 2026)
%--------------------------------------------------------------------------

function tests = test_topocentricVector
    tests = functiontests(localfunctions);
end

function testPositionAndVelocity(testCase)
    % all combinations of equinox and equatorial/ecliptic output
    Ref = refData;
    for I=1:1:numel(Ref)
        for K=1:1:size(Ref(I).Frames,1)
            [Equinox, IsEc, Pos, Vel] = Ref(I).Frames{K,:};
            [G, Gdot] = celestial.coo.topocentricVector(Ref(I).JD, Ref(I).GeoPos, ...
                                                        'Equinox',Equinox, 'Convert2ecliptic',IsEc);
            Msg = sprintf('JD=%.2f Equinox=%s ecliptic=%d', Ref(I).JD, Equinox, IsEc);
            verifyLessThan(testCase, norm(G - Pos(:)), 5, Msg);            % [m]
            if ~isempty(Vel)
                verifyLessThan(testCase, norm(Gdot - Vel(:)), 1e-3, Msg);  % [m/s]
            end
        end
    end
end

function testVectorOfEpochs(testCase)
    % a vector of epochs gives the same result as one epoch at a time
    Ref = refData;
    JD  = Ref(1).JD + (0:0.3:3).';
    [G, Gdot] = celestial.coo.topocentricVector(JD, Ref(1).GeoPos, 'Equinox','J2000');
    for I=1:1:numel(JD)
        [G1, Gdot1] = celestial.coo.topocentricVector(JD(I), Ref(1).GeoPos, 'Equinox','J2000');
        verifyEqual(testCase, G(:,I), G1);
        verifyEqual(testCase, Gdot(:,I), Gdot1);
    end
end

function testBarycentricVelocity(testCase)
    % the contribution of the observer to the barycentric velocity, for the
    % same moment in all input time scales
    Ref = refData;
    IP  = populatedINPOP;
    RA  = [0; 1; 3; 5];
    Dec = [0; 1; -0.5; 0.3];
    ObjDir = [cos(Dec).*cos(RA), cos(Dec).*sin(RA), sin(Dec)];
    for I=1:1:numel(Ref)
        [TTmUTC, TTmUT1] = celestial.time.tt_utc(Ref(I).JD);
        JD_TT  = Ref(I).JD + TTmUT1./86400;
        JD_UTC = JD_TT - TTmUTC./86400;
        Scale  = {'UTC',JD_UTC; 'TT',JD_TT; 'TDB',JD_TT};   % TT-TDB<2 ms
        for K=1:1:size(Scale,1)
            Arg = {'InTimeScale',Scale{K,1}, 'INPOP',IP, 'VelOutUnits','m/s'};
            [~, VelTopo] = celestial.time.barycentricJD(Scale{K,2}, RA, Dec, Arg{:}, 'GeoPos',Ref(I).GeoPos);
            [~, VelGeo]  = celestial.time.barycentricJD(Scale{K,2}, RA, Dec, Arg{:});
            verifyEqual(testCase, VelTopo - VelGeo, ObjDir*Ref(I).Frames{2,4}(:), 'AbsTol',1e-3, Scale{K,1});
        end
    end
end

function testEarlyDates(testCase)
    % TT-UTC is not available before 1992, and UT1-TAI before the 1950s:
    % the observer must still be within 1 s of Earth rotation (~0.03 m/s)
    IP     = populatedINPOP;
    GeoPos = [0.6 0.5 400];
    JD     = [2430000.5; 2435000.5; 2437400.5; 2440000.5; 2448000.5];
    DeltaT = [25; 31; 34; 39; 57];      % TT-UT1 [s], rounded
    RA     = 1;
    Dec    = 0.5;
    Arg    = {'INPOP',IP, 'VelOutUnits','m/s'};
    [BJD, VelTopo] = celestial.time.barycentricJD(JD, RA, Dec, Arg{:}, 'GeoPos',GeoPos);
    [~, VelGeo]    = celestial.time.barycentricJD(JD, RA, Dec, Arg{:});
    [~, Gdot]      = celestial.coo.topocentricVector(JD - DeltaT./86400, GeoPos, 'Equinox','J2000');
    Expected       = ([cos(Dec).*cos(RA), cos(Dec).*sin(RA), sin(Dec)]*Gdot).';
    verifyTrue(testCase, all(isfinite(BJD)));
    verifyEqual(testCase, VelTopo - VelGeo, Expected, 'AbsTol',0.05);
end

function testEarthObserverPos(testCase)
    % the observer relative to the Earth center, for TDB input
    Ref   = refData;
    IP    = populatedINPOP;
    AU    = IP.Constant.AU.*1000;   % [m]
    Frame = {'eq',2; 'ec',3};       % row in Ref.Frames
    for I=1:1:numel(Ref)
        TDB = Ref(I).JD + celestial.time.ttOffsets(Ref(I).JD)./86400;
        for K=1:1:size(Frame,1)
            Arg = {'RefFrame',Frame{K,1}, 'INPOP',IP};
            [PosTopo, VelTopo] = celestial.SolarSys.earthObserverPos(TDB, Arg{:}, 'GeoPos',Ref(I).GeoPos);
            [PosGeo, VelGeo]   = celestial.SolarSys.earthObserverPos(TDB, Arg{:});
            Pos = Ref(I).Frames{Frame{K,2},3}(:);
            Vel = Ref(I).Frames{Frame{K,2},4}(:);
            verifyLessThan(testCase, norm((PosTopo - PosGeo).*AU - Pos), 5, Frame{K,1});                % [m]
            verifyLessThan(testCase, norm((VelTopo - VelGeo).*AU./86400 - Vel), 1e-3, Frame{K,1});      % [m/s]
        end
    end
end

function testKeplerObserver(testCase)
    % ephemKepler must use the observer position: the topocentric direction
    % is the geocentric one shifted by the vector of the observer
    Ref   = refData;
    IP    = populatedINPOP;
    AU    = IP.Constant.AU.*1000;   % [m]
    OrbEl = celestial.OrbitalEl.loadSolarSystem('num', [1; 433; 9804]);
    TDB   = Ref(1).JD + celestial.time.ttOffsets(Ref(1).JD)./86400;
    Arg   = {'INPOP',IP, 'OutUnitsDeg',false};
    Topo  = celestial.ephem.ephemKepler(OrbEl, TDB, Arg{:}, 'GeoPos',Ref(1).GeoPos);
    Geo   = celestial.ephem.ephemKepler(OrbEl, TDB, Arg{:});
    Cat   = Geo.Catalog;
    Dir   = [cos(Cat.Dec).*cos(Cat.RA), cos(Cat.Dec).*sin(Cat.RA), sin(Cat.Dec)];
    Vec   = Dir.*Cat.Delta - Ref(1).Frames{2,3}./AU;
    Vec   = Vec./sqrt(sum(Vec.^2, 2));
    Cat   = Topo.Catalog;
    Dir   = [cos(Cat.Dec).*cos(Cat.RA), cos(Cat.Dec).*sin(Cat.RA), sin(Cat.Dec)];
    verifyLessThan(testCase, max(sqrt(sum((Dir - Vec).^2, 2))).*180./pi.*3600, 0.01);    % [arcsec]
end

function testPolarMotion(testCase)
    % Xp = 0.2 arcsec, Yp = 0.4 arcsec, 'Equinox'='date'
    ARCSEC = pi./(180.*3600);
    Ref = refData;
    Pos = [-1861104.35; -5202825.76; 3175666.52];   % [m]
    G   = celestial.coo.topocentricVector(Ref(1).JD, Ref(1).GeoPos, 'Xp',0.2.*ARCSEC, 'Yp',0.4.*ARCSEC);
    verifyLessThan(testCase, norm(G - Pos), 5);
end

function testPrecessionNutationMatrix(testCase)
    % rotm_coo: 'pd' is the inverse of 'Pd', and agrees with SOFA to 0.02 arcsec
    JD  = 2461397.75;
    Mat = [0.999978050722, 0.006076697641, 0.002640420355;
           -0.006076782831, 0.999981535891, 0.000024242248;
           -0.002640224289, -0.000040286977, 0.999996513790];
    MatPd = celestial.coo.rotm_coo('pd', JD);
    verifyEqual(testCase, MatPd*celestial.coo.rotm_coo('Pd', JD), eye(3), 'AbsTol',1e-12);
    verifyLessThan(testCase, norm(MatPd - Mat).*180./pi.*3600, 0.02);
end

%--------------------------------------------------------------------------
% Helper Functions
%--------------------------------------------------------------------------

function IP = populatedINPOP
    IP = celestial.INPOP;
    IP.populateTables({'Ear','Sun'}, 'FileData','pos');
    IP.populateTables({'Ear','Sun'}, 'FileData','vel');
    IP.populateTables('TT');
end

function Ref = refData
    % SOFA reference; JD is UT1, TT-UT1 = 69.2 and 69.1 s
    % Frames: equinox, is ecliptic, position [m], velocity [m/s]
    RAD = 180./pi;
    Ref(1).JD     = 2459970.75;
    Ref(1).GeoPos = [35.0407./RAD, 30.0530./RAD, 415];
    Ref(1).Frames = {'date',  false, [-1861110.43, -5202822.51, 3175668.28], [379.395808, -135.714315, 0.000000];
                     'J2000', false, [-1880644.96, -5193138.73, 3180007.51], [378.695383, -137.654127, -0.838179];
                     'J2000', true,  [-1880644.96, -3499678.30, 4983311.09], [378.695383, -126.628612, 53.986627];
                     'date',  true,  [-1861110.43, -3510378.37, 4983118.99], []};
    Ref(2).JD     = 2461397.75;
    Ref(2).GeoPos = [-70.7./RAD, -30.2./RAD, 2700];
    Ref(2).Frames = {'date',  false, [-1987016.29, 5149400.89, -3190913.00], [-375.500242, -144.895516, 0.000000];
                     'J2000', false, [-1964106.67, 5161303.12, -3185863.16], [-376.372486, -142.611006, 0.997242];
                     'J2000', true,  [-1964106.67, 3468140.46, -4976020.07], [-376.372486, -130.446372, 57.642326];
                     'date',  true,  [-1987016.29, 3455355.73, -4975818.73], []};
end
