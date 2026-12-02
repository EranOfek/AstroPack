function Result = addCatToMergedCat(CatName, CatRadius, OutDir, Args)
    % Append the sources of one catsHTM catalog to the MergedCat catalog.
    %   MergedCat (built by catsHTM.mergeCats) holds one row per source of
    %   each merged catalog: [RA, Dec, CatBit, CatRadius], where CatBit is
    %   the catalog bit (2^Bit) and CatRadius [arcsec] is the radius within
    %   which imProc.match.match_catsHTMmerged gives a matched source that
    %   bit. This function adds the rows of a catalog that is missing from
    %   MergedCat (e.g., WDEDR3, issue #1520) without rebuilding it: it
    %   reads all sources of CatName, makes their MergedCat rows, and calls
    %   catsHTM.addSource, which writes fresh copies of the affected
    %   MergedCat files (and the index with updated Nsrc) under OutDir.
    %   BaseDir is never modified.
    %   Run it once per catalog: rows already in MergedCat are not checked,
    %   so a second run adds every source again.
    % Input  : - Name of the catsHTM catalog to add (e.g., 'WDEDR3').
    %          - Match radius [arcsec] stored in the CatRadius column for
    %            this catalog (use the CatRadius that catsHTM.mergeCats
    %            assigns to it, e.g., 2 for WDEDR3).
    %          - Writable output directory. The catalog subdirectories
    %            under BaseDir are mirrored.
    %          * ...,key,val,...
    %            'Bit' - 0-based bit index of the catalog in MergedCatMask.
    %                   If empty, looked up by CatName in BitDictionary.
    %                   Default is [].
    %            'BitDictionary' - Bit dictionary name used when Bit is
    %                   empty. Default is 'BitMask.MergedCat.Default'.
    %            'RowFilter' - Function handle @(Cat, ColCell) returning a
    %                   logical vector of the CatName rows to add, where Cat
    %                   is the matrix of one HTM cell and ColCell its column
    %                   names. If empty, add all rows.
    %                   E.g., @(C,N) C(:,strcmp(N,'Pwd')) > 0.75.
    %                   Default is [].
    %            'CatRelDir' - CatName subdirectory under BaseDir. If empty,
    %                   taken from the catsHTM.catalogs registry.
    %                   Default is ''.
    %            'MergedCatName' - Default is 'MergedCat'.
    %            'MergedCatRelDir' - MergedCat subdirectory under BaseDir.
    %                   If empty, taken from the catsHTM.catalogs registry.
    %                   Default is ''.
    %            'BaseDir' - catsHTM root (read only). If empty, use
    %                   ASTROPACK_CATSHTM_PATH or '/euclid/catsHTM'.
    %                   Default is ''.
    %            'SkipExisting' - Resume an interrupted run (passed to
    %                   catsHTM.addSource). Default is false.
    %            'DryRun' - Count the affected files and rows without
    %                   writing. Default is false.
    %            'Verbose' - Print progress. Default is false.
    % Output : - The catsHTM.addSource result structure, with the added
    %            fields:
    %            .CatName  - The added catalog name.
    %            .Bit      - The 0-based bit index used.
    %            .CatRadius - The radius [arcsec] used.
    %            .Nsource  - Number of CatName sources selected.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: R = VO.prep.addCatToMergedCat('WDEDR3', 2, '/Data/catsHTM_patch', 'Verbose',true);

    arguments
        CatName                   (1,:) char
        CatRadius                 (1,1) double
        OutDir                    (1,:) char
        Args.Bit                            = []
        Args.BitDictionary        (1,:) char    = 'BitMask.MergedCat.Default'
        Args.RowFilter                      = []
        Args.CatRelDir            (1,:) char    = ''
        Args.MergedCatName        (1,:) char    = 'MergedCat'
        Args.MergedCatRelDir      (1,:) char    = ''
        Args.BaseDir              (1,:) char    = ''
        Args.SkipExisting         (1,1) logical = false
        Args.DryRun               (1,1) logical = false
        Args.Verbose              (1,1) logical = false
    end

    % --- bit of this catalog
    Bit = Args.Bit;
    if isempty(Bit)
        BD  = BitDictionary(Args.BitDictionary);
        Bit = BD.name2bit(CatName);
    end
    if ~isscalar(Bit) || isnan(Bit) || Bit < 0 || Bit ~= round(Bit)
        error('VO:prep:addCatToMergedCat:NoBit', ...
            'No valid bit for catalog %s in %s.', CatName, Args.BitDictionary);
    end

    % --- read all sources of CatName (cell by cell, from BaseDir)
    [BaseDir, CatRelDir] = catsHTM.resolve_cat_paths(CatName, Args.BaseDir, Args.CatRelDir);
    SrcDir = fullfile(BaseDir, CatRelDir);
    [ColCell, ~] = catsHTM.load_colcell_from_dir(SrcDir, CatName);
    [IndexFileName, IndexVarName] = catsHTM.get_index_filename(CatName);
    DataHTM = HDF5.load(fullfile(SrcDir, IndexFileName), IndexVarName);
    Icell   = find(DataHTM(:, 13) > 0);   % NaN rows (non-leaf) are excluded
    Ncell   = numel(Icell);

    Rows = cell(Ncell, 1);
    for Ic = 1:Ncell
        [DataFileName, DataSetName] = catsHTM.get_file_var_from_htmid(CatName, Icell(Ic), 100);
        Cat = HDF5.load(fullfile(SrcDir, DataFileName), ['/' DataSetName]);
        if ~isempty(Args.RowFilter)
            Cat = Cat(Args.RowFilter(Cat, ColCell), :);
        end
        Rows{Ic} = Cat(:, [1 2]);
    end
    RADec   = vertcat(Rows{:});
    Nsource = size(RADec, 1);
    if Args.Verbose
        fprintf('addCatToMergedCat: %d %s source(s) from %d cell(s), bit %d, radius %g arcsec\n', ...
            Nsource, CatName, Ncell, Bit, CatRadius);
    end

    % --- MergedCat rows [RA, Dec, CatBit, CatRadius] and append
    NewRows = [RADec, (2.^Bit).*ones(Nsource, 1), CatRadius.*ones(Nsource, 1)];
    Result  = catsHTM.addSource(Args.MergedCatName, NewRows, OutDir, ...
                                'BaseDir', Args.BaseDir, ...
                                'CatRelDir', Args.MergedCatRelDir, ...
                                'SkipExisting', Args.SkipExisting, ...
                                'DryRun', Args.DryRun, ...
                                'Verbose', Args.Verbose);

    Result.CatName   = CatName;
    Result.Bit       = Bit;
    Result.CatRadius = CatRadius;
    Result.Nsource   = Nsource;
end
