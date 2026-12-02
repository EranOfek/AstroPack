function tests = test_addSource_bulk
    % Unit tests for catsHTM.addSource on many sources at once,
    % catsHTM.htm_cell_of_points and VO.prep.addCatToMergedCat.
    %
    % Builds two synthetic catsHTM catalogs under tempname: a merged-style
    % catalog (RA, Dec, CatBit, CatRadius; level 5) and a source catalog
    % (RA, Dec, Pwd; level 4).

    tests = functiontests(localfunctions);
end

%% Fixture

function setupOnce(testCase)
    rng(42);
    TD.BaseDir  = tempname;
    TD.MrgName  = 'TESTMRG';
    TD.MrgRel   = '/TESTMRG/';
    TD.MrgLevel = 5;
    TD.SrcName  = 'TESTSRC';
    TD.SrcRel   = '/TESTSRC/';
    TD.SrcLevel = 4;

    % merged-style catalog: 2000 seed rows with bit 1, radius 3
    Nseed = 2000;
    [RA, Dec] = randomSky(Nseed);
    TD.MrgSeed = [RA, Dec, ones(Nseed,1), 3.*ones(Nseed,1)];
    writeCatalog(fullfile(TD.BaseDir, TD.MrgRel), TD.MrgName, TD.MrgLevel, ...
        TD.MrgSeed, {'RA','Dec','CatBit','CatRadius'}, {'rad','rad','','arcsec'});

    % source catalog: 300 rows with a probability column
    Nsrc = 300;
    [RA, Dec] = randomSky(Nsrc);
    TD.SrcCat = [RA, Dec, rand(Nsrc,1)];
    writeCatalog(fullfile(TD.BaseDir, TD.SrcRel), TD.SrcName, TD.SrcLevel, ...
        TD.SrcCat, {'RA','Dec','Pwd'}, {'rad','rad',''});

    testCase.TestData = TD;
end

function teardownOnce(testCase)
    if isfolder(testCase.TestData.BaseDir)
        rmdir(testCase.TestData.BaseDir, 's');
    end
end

%% Test Functions

function testCellOfPointsMatchesSearchPoint(testCase)
    % The vectorized descent gives the same leaf cell as htm_search_point.

    rng(7);
    [RA, Dec] = randomSky(400);
    HTM = celestial.htm.htm_build(5);

    Actual   = catsHTM.htm_cell_of_points(HTM, [RA, Dec]);
    Expected = zeros(numel(RA), 1);
    for I = 1:numel(RA)
        Expected(I) = celestial.htm.htm_search_point(HTM, [RA(I), Dec(I)]);
    end

    testCase.verifyEqual(Actual, Expected, 'Cell assignment differs from htm_search_point.');
end

function testBulkAddRowsAndIndex(testCase)
    % Many new rows: each lands in its cell, untouched cells are copied
    % verbatim, and the index Nsrc equals the written cell sizes.

    TD = testCase.TestData;
    OutDir = fullfile(TD.BaseDir, 'out_bulk');
    rng(11);
    Nnew = 1500;
    [RA, Dec] = randomSky(Nnew);
    NewRows = [RA, Dec, 8.*ones(Nnew,1), 2.*ones(Nnew,1)];

    R = catsHTM.addSource(TD.MrgName, NewRows, OutDir, ...
        'BaseDir', TD.BaseDir, 'CatRelDir', TD.MrgRel);

    testCase.verifyEqual(R.SourcesAdded, Nnew, 'SourcesAdded must count all rows.');
    Out = readCatalog(fullfile(OutDir, TD.MrgRel), TD.MrgName, fullfile(TD.BaseDir, TD.MrgRel));
    testCase.verifyEqual(size(Out.All, 1), size(TD.MrgSeed, 1) + Nnew, ...
        'Output must hold the seed rows plus the new rows.');
    testCase.verifyEqual(sortrows(Out.All), sortrows([TD.MrgSeed; NewRows]), 'AbsTol', 0, ...
        'Output rows must equal seed plus new rows.');
    testCase.verifyTrue(Out.CellsSorted, 'Every cell must be sorted by Dec.');
    testCase.verifyTrue(Out.CellsMatchIndex, 'Index Nsrc must equal the dataset sizes.');
    testCase.verifyTrue(Out.RowsInOwnCell, 'Every row must lie in the cell it is stored in.');
    testCase.verifyEmpty(dir(fullfile(OutDir, TD.MrgRel, '*.part')), 'No .part files may remain.');
end

function testResumeSkipExisting(testCase)
    % A rerun with SkipExisting rebuilds only the missing file and gives
    % the same index.

    TD = testCase.TestData;
    OutDir = fullfile(TD.BaseDir, 'out_resume');
    rng(12);
    [RA, Dec] = randomSky(800);
    NewRows = [RA, Dec, 8.*ones(800,1), 2.*ones(800,1)];

    R1 = catsHTM.addSource(TD.MrgName, NewRows, OutDir, 'BaseDir', TD.BaseDir, 'CatRelDir', TD.MrgRel);
    IndexFile = fullfile(OutDir, TD.MrgRel, sprintf('%s_htm.hdf5', TD.MrgName));
    Index1 = HDF5.load(IndexFile, sprintf('%s_HTM', TD.MrgName));

    Files = dir(fullfile(OutDir, TD.MrgRel, sprintf('%s_htm_*.hdf5', TD.MrgName)));
    delete(fullfile(Files(1).folder, Files(1).name));

    R2 = catsHTM.addSource(TD.MrgName, NewRows, OutDir, 'BaseDir', TD.BaseDir, ...
        'CatRelDir', TD.MrgRel, 'SkipExisting', true);
    Index2 = HDF5.load(IndexFile, sprintf('%s_HTM', TD.MrgName));

    testCase.verifyEqual(R2.FilesSkipped, numel(Files) - 1, 'All but the deleted file must be resumed.');
    testCase.verifyTrue(isfile(fullfile(Files(1).folder, Files(1).name)), 'The deleted file must be rebuilt.');
    testCase.verifyEqual(Index2, Index1, 'Index must be identical after resume.');
    testCase.verifyEqual(R2.SourcesAdded, R1.SourcesAdded, 'Net added rows must match.');
end

function testAddCatToMergedCatBitAndFilter(testCase)
    % The driver appends the filtered source rows with 2^Bit and the radius.

    TD = testCase.TestData;
    OutDir = fullfile(TD.BaseDir, 'out_driver');
    Filter = @(C, N) C(:, strcmp(N, 'Pwd')) > 0.5;

    R = VO.prep.addCatToMergedCat(TD.SrcName, 2, OutDir, ...
        'Bit', 5, 'RowFilter', Filter, ...
        'BaseDir', TD.BaseDir, 'CatRelDir', TD.SrcRel, ...
        'MergedCatName', TD.MrgName, 'MergedCatRelDir', TD.MrgRel);

    Selected = TD.SrcCat(TD.SrcCat(:,3) > 0.5, :);
    testCase.verifyEqual(R.Nsource, size(Selected, 1), 'Nsource must count the filtered rows.');
    testCase.verifyEqual(R.SourcesAdded, size(Selected, 1), 'All filtered rows must be added.');

    Out = readCatalog(fullfile(OutDir, TD.MrgRel), TD.MrgName, fullfile(TD.BaseDir, TD.MrgRel));
    Added = Out.All(Out.All(:,3) == 32, :);
    testCase.verifyEqual(sortrows(Added(:,1:2)), sortrows(Selected(:,1:2)), 'AbsTol', 0, ...
        'Added rows must be the filtered source positions.');
    testCase.verifyTrue(all(Added(:,4) == 2), 'Added rows must carry CatRadius 2.');
end

function testMergedCatBitOfWDEDR3(testCase)
    % WDEDR3 is bit 18 in the MergedCat bit dictionary (the default lookup).

    BD = BitDictionary('BitMask.MergedCat.Default');
    testCase.verifyEqual(BD.name2bit('WDEDR3'), 18, 'WDEDR3 must be bit 18.');
end

%% Helpers

function [RA, Dec] = randomSky(N)
    RA  = 2.*pi.*rand(N, 1);
    Dec = asin(2.*rand(N, 1) - 1);
end

function writeCatalog(CatDir, CatName, Level, Mat, ColCell, ColUnits)
    % Write a catsHTM catalog: data cells, index and ColCell file.
    if ~isfolder(CatDir)
        mkdir(CatDir);
    end
    HTM = celestial.htm.htm_build(Level);
    Cell = zeros(size(Mat, 1), 1);
    for I = 1:size(Mat, 1)
        Cell(I) = celestial.htm.htm_search_point(HTM, Mat(I, [1 2]));
    end
    UCell = unique(Cell);
    Nsrc  = zeros(numel(UCell), 2);
    for I = 1:numel(UCell)
        [FileName, DataName] = catsHTM.get_file_var_from_htmid(CatName, UCell(I), 100);
        CatCell = Mat(Cell == UCell(I), :);
        catsHTM.save_cat(fullfile(CatDir, FileName), DataName, CatCell, 2, 30);
        Nsrc(I, :) = [UCell(I), size(CatCell, 1)];
    end
    [IndexFileName, IndexVarName] = catsHTM.get_index_filename(CatName);
    catsHTM.save_htm_ind(HTM, fullfile(CatDir, IndexFileName), IndexVarName, {}, Nsrc);
    save(fullfile(CatDir, sprintf('%s_htmColCell.mat', CatName)), 'ColCell', 'ColUnits');
end

function Out = readCatalog(OutCatDir, CatName, SrcCatDir)
    % Read all cells of a modified catalog (OutDir files, falling back to
    % the source files that were not rewritten) and check consistency.
    [IndexFileName, IndexVarName] = catsHTM.get_index_filename(CatName);
    DataHTM = HDF5.load(fullfile(OutCatDir, IndexFileName), IndexVarName);
    HTM = celestial.htm.htm_build(celestial.htm.nhtm2level(size(DataHTM, 1)));
    Icell = find(DataHTM(:, 13) > 0);
    All = cell(numel(Icell), 1);
    Sorted = true;
    MatchIndex = true;
    InOwnCell = true;
    for I = 1:numel(Icell)
        [FileName, DataName] = catsHTM.get_file_var_from_htmid(CatName, Icell(I), 100);
        File = fullfile(OutCatDir, FileName);
        if ~isfile(File)
            File = fullfile(SrcCatDir, FileName);
        end
        C = HDF5.load(File, ['/' DataName]);
        All{I} = C;
        Sorted     = Sorted && issorted(C(:, 2));
        MatchIndex = MatchIndex && size(C, 1) == DataHTM(Icell(I), 13);
        InOwnCell  = InOwnCell && all(celestial.htm.in_polysphere(C(:, 1:2), HTM(Icell(I)).coo, 2));
    end
    Out.All = vertcat(All{:});
    Out.CellsSorted = Sorted;
    Out.CellsMatchIndex = MatchIndex;
    Out.RowsInOwnCell = InOwnCell;
end
