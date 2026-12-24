function tests = test_findBadPsfVisits
    % Unit tests of pipeline.last.insertDB.util.findBadPsfVisits (issue #1514), on given
    % image_visit rows: no database is needed.
    tests = functiontests(localfunctions);
end

function testSelection(TestCase)
    % Each condition of the selection, one crop each
    R = localRows();
    [Crops, Visits] = pipeline.last.insertDB.util.findBadPsfVisits('Rows',R, 'BasePath','/arch');
    % the selected crops: very bright stars with and without SPATQ, star V<4 with SPATQ, planet with SPATQ
    verifyEqual(TestCase, sort(Crops.FileName), sort(["rigel", "rigel2", "mizar", "v314", "saturn"]'));
    % the cause and whether condition 2 was required
    verifyEqual(TestCase, Crops.Near(Crops.FileName == "saturn"), "Saturn");
    verifySubstring(TestCase, Crops.Near(Crops.FileName == "rigel"), "V=0.18 RA=78.634");
    verifyFalse(TestCase, Crops.NeedSpatQ(Crops.FileName == "mizar"));
    verifyTrue(TestCase, Crops.NeedSpatQ(Crops.FileName == "v314"));
    % the full path of the visit
    verifyEqual(TestCase, Crops.VisitPath(Crops.FileName == "saturn"), "/arch/LAST.01.05.04/2026/09/13/proc/223042v1");
    % one row per visit, with both crops
    verifyEqual(TestCase, height(Visits), 4);
    V = Visits(Visits.Visit == "201001v1", :);
    verifyEqual(TestCase, [V.Ncrops, V.MinPSF_AF_4], [2, 0.5]);
    verifyEqual(TestCase, V.Crops, "5 6");
end

function testDuplicateRowsCountOnce(TestCase)
    % A header inserted twice gives one crop
    R = localRows();
    R = [R; R(1,:)];
    Crops = pipeline.last.insertDB.util.findBadPsfVisits('Rows',R);
    verifyEqual(TestCase, sum(Crops.FileName == "rigel"), 1);
end

function testNothingFound(TestCase)
    % No crop passes: empty tables with their columns
    R = localRows();
    R.psf_af_4(:) = 0.9;
    [Crops, Visits] = pipeline.last.insertDB.util.findBadPsfVisits('Rows',R);
    verifyEqual(TestCase, height(Crops), 0);
    verifyEqual(TestCase, height(Visits), 0);
    verifyTrue(TestCase, all(ismember(["VisitPath", "Ncrops"], Visits.Properties.VariableNames)));
end

function testPathsAndFiles(TestCase)
    % Each visit gets the first root where its directory is; one found nowhere gets the
    % first root and PathExists false. The CSV files hold the tables.
    Dir = tempname;
    mkdir(fullfile(Dir, 'a', 'LAST.01.02.03', '2026', '04', '22', 'proc', '201001v1'));
    mkdir(fullfile(Dir, 'b', 'LAST.01.02.03', '2026', '04', '22', 'proc', '201001v1'));
    mkdir(fullfile(Dir, 'b', 'LAST.01.03.01', '2026', '05', '01', 'proc', '210000v1'));
    Clean = onCleanup(@() rmdir(Dir, 's'));
    Roots = string(fullfile(Dir, ["a", "b"]));
    [Crops, Visits] = pipeline.last.insertDB.util.findBadPsfVisits('Rows',localRows(), 'BasePath',Roots, ...
        'CropFile',fullfile(Dir, 'crops.csv'), 'VisitFile',fullfile(Dir, 'visits.csv'));
    verifyEqual(TestCase, Visits.PathExists, ismember(Visits.Visit, ["201001v1", "210000v1"]));
    verifyEqual(TestCase, Visits.VisitPath(Visits.Visit == "201001v1"), Roots(1) + "/LAST.01.02.03/2026/04/22/proc/201001v1");
    verifyEqual(TestCase, Visits.VisitPath(Visits.Visit == "210000v1"), Roots(2) + "/LAST.01.03.01/2026/05/01/proc/210000v1");
    verifyEqual(TestCase, Visits.VisitPath(Visits.Visit == "223042v1"), Roots(1) + "/LAST.01.05.04/2026/09/13/proc/223042v1");
    verifyEqual(TestCase, Crops.VisitPath(Crops.FileName == "mizar"), Roots(2) + "/LAST.01.03.01/2026/05/01/proc/210000v1");
    verifyEqual(TestCase, height(readtable(fullfile(Dir, 'crops.csv'))), height(Crops));
    verifyEqual(TestCase, height(readtable(fullfile(Dir, 'visits.csv'))), height(Visits));
end

%% Local helpers

function R = localRows()
    % image_visit rows: one crop per case of the selection. Stars: Rigel (V=0.18) at
    % 78.634 -8.202, Mizar (V=2.23) at 200.981 +54.925, a V=3.14 star at 140.264 +34.393;
    % Saturn at 12.526 +2.454 (J2000) at JD 2461297.438.
    % name                 camera           y    m   d   visit       crop  RA       Dec      JD          AF4  Q50  Q95
    C = {"rigel",          "LAST.01.02.03", 2026, 4, 22, "201001v1",  5,   78.80,   -8.10,   2461153.4,  0.5, 1, 5;   % star V<4, SPATQ: yes
         "rigel2",         "LAST.01.02.03", 2026, 4, 22, "201001v1",  6,   78.40,   -8.30,   2461153.4,  0.6, 1, 4;   % same visit: yes
         "mizar",          "LAST.01.03.01", 2026, 5, 1,  "210000v1",  3,   201.20,  54.80,   2461162.4,  0.6, 1, 2;   % V<2.6 without SPATQ: yes
         "mizar_cam0601",  "LAST.01.06.01", 2026, 5, 1,  "210000v1",  3,   201.20,  54.80,   2461162.4,  0.6, 1, 2;   % the same on 06.01: no
         "v314",           "LAST.01.01.01", 2026, 1, 5,  "200000v1",  13,  140.10,  34.50,   2461046.4,  0.6, 1, 5;   % V=3.14 with SPATQ: yes
         "v314_nospat",    "LAST.01.01.01", 2026, 1, 5,  "200000v1",  12,  140.10,  34.20,   2461046.4,  0.6, 1, 2;   % V=3.14 without SPATQ: no
         "far",            "LAST.01.01.01", 2026, 1, 5,  "200000v1",  1,   150.00,  20.00,   2461046.4,  0.5, 1, 9;   % no star or planet: no
         "rigel_goodpsf",  "LAST.01.01.02", 2026, 4, 22, "201001v1",  5,   78.80,   -8.10,   2461153.4,  0.9, 1, 9;   % PSF_AF_4 too high: no
         "saturn",         "LAST.01.05.04", 2026, 9, 13, "223042v1",  2,   12.70,   2.40,    2461297.438, 0.7, 1, 7;  % Saturn 0.18 deg: yes
         "saturn_far",     "LAST.01.05.04", 2026, 9, 13, "223042v1",  3,   14.00,   2.40,    2461297.438, 0.7, 1, 7}; % Saturn 1.5 deg: no
    R = cell2table(C, 'VariableNames', ["filename", "projname", "diryear", "dirmon", "dirday", "subdir", "cropid", ...
                                        "ra", "dec", "jd", "psf_af_4", "spatq50", "spatq95"]);
    R.fieldid = repmat("1000", height(R), 1);
    R.pipever = repmat(":lv1.2.3", height(R), 1);
end
