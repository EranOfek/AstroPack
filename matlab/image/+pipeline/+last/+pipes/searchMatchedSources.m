function Result = searchMatchedSources(Input, Args)
    % Run lcUtil.searchMS on a set of MatchedSources files (visit catalogs).
    %   For each MatchedSources file the function:
    %     1. reads it with MatchedSources.read;
    %     2. locates the corresponding image of the same visit and CropID and
    %        reads its header (for the metadata columns that searchMS stamps);
    %     3. runs lcUtil.searchMS(MS, 'Header',H, ...).
    %   The results of all files are returned per file and, optionally,
    %   concatenated into one table per search type.
    %
    %   File-identification columns
    %   ---------------------------
    %   Every output table (Merged, FastAsteroids, SatGlints) gets the columns
    %   needed to locate the source's MergedMat file: ProjName (e.g.
    %   'LAST.01.01.01'), SubDir (the visit directory under proc, e.g.
    %   '220558v1'), TimeTag (the time field of the MergedMat file name), Year,
    %   Month, Day, and CropID. ProjName/TimeTag/CropID are parsed from the file
    %   name (FileNames.getValFromFileName); SubDir/Year/Month/Day are taken from
    %   the directory path (.../YYYY/MM/DD/proc/<SubDir>/), not from the time tag.
    %
    %   Identifying the image that matches a MatchedSources file
    %   --------------------------------------------------------
    %   A LAST visit directory holds one MergedMat (Product='MergedMat') and one
    %   coadd image (Level='coadd', Product='Image') per crop - CropID 1..24. The
    %   CropID is a field of the file name (see the FileNames class). For each
    %   MergedMat the matching header is taken from the coadd image of the SAME
    %   CropID in the same directory (CropID parsed with
    %   FileNames.getValFromFileName); that header carries the visit metadata
    %   (ID_VISIT, PT_ZP, PT_ARMS, AST_ARMS, ...) that searchMS copies into every
    %   output table. If no coadd of that crop is present, a proc (epoch) image of
    %   the same crop is used; if none is found the search runs with no header
    %   (searchMS then omits the metadata columns).
    %
    % Input  : - One of:
    %            * a char/string file name of a MatchedSources file;
    %            * a cell/string array of such file names;
    %            * a char directory - all files matching Args.FileTemplate are
    %              searched for (recursively by default);
    %            * an AstroFileName object (genFull is used to get the names).
    %          * ...,key,val,...
    %            'FileTemplate' - glob used when Input is a directory.
    %                   Default is '*merged_MergedMat*.hdf5'.
    %            'Recursive'  - Search the directory tree. Default is true.
    %            'ReadHeader' - Read the matching image header. Default is true.
    %            'ImageLevel','ImageProduct','ImageFileType' - The product whose
    %                   header is read for the metadata. Default 'coadd','Image','fits'.
    %            'HDU'        - FITS HDU of the header. Default is 1.
    %            'ReadAllFields' - Read every dataset of each MergedMat (the old
    %                   behaviour). Default is false.
    %            'ReadFields' - When ReadAllFields is false, read only these
    %                   datasets (JD is always added) - the columns the searches
    %                   use - which is much faster than reading all of them.
    %                   A listed field absent from a given file is skipped. If
    %                   you change FieldPSF/FieldAper/SNField through
    %                   searchMSArgs, add them here too. Default is
    %                   {'JD','RA','Dec','MAG_PSF','MAG_APER_3','MAGERR_PSF',
    %                   'MAGERR_APER_3','SN','FLAGS','FORCED','X','Y','X2','Y2',
    %                   'XY','PSF_CHI2DOF'}.
    %            'OrbEl','INPOP','GeoPos' - Forwarded to lcUtil.searchMS for the
    %                   minor-planet match. Default [].
    %            'ObsCoo','LSTType' - Observatory position [Lon,Lat] (deg) and
    %                   sidereal-time type forwarded to lcUtil.searchMS for the
    %                   astrometric-flare search. Empty ObsCoo uses the image
    %                   header OBSLON/OBSLAT. Default [], 'm'.
    %            'searchMSArgs' - Extra arguments forwarded to lcUtil.searchMS
    %                   (e.g. 'SearchAstFlare',false). Default is {}.
    %            'Concat'     - Vertically concatenate the per-file tables into
    %                   Result.Merged/FastAsteroids/SatGlints. Default true.
    %            'Verbose'    - Print progress. Default true.
    % Output : - A structure with fields:
    %            .Files   - string column of the MatchedSources files processed.
    %            .Search  - struct array (one per file): File, ImageFile,
    %                       Result (the lcUtil.searchMS output), ME (exception
    %                       or [] on success).
    %            .Merged, .FastAsteroids, .SatGlints - the concatenated tables
    %                       across all files (present when 'Concat').
    % Author : Claude Code for E. Ofek (Dec 2026)
    % Example: OrbEl = celestial.OrbitalEl.loadSolarSystem('merge');
    %          INPOP = celestial.INPOP.init;
    %          R = pipeline.last.pipes.searchMatchedSources('/path/to/proc', ...
    %                      'OrbEl',OrbEl, 'INPOP',INPOP);
    %          R.Merged          % merged trend+period catalog from all visits

    arguments
        Input
        Args.FileTemplate char          = '*merged_MergedMat*.hdf5';
        Args.Recursive logical          = true;
        Args.ReadHeader logical         = true;
        Args.ImageLevel char            = 'coadd';
        Args.ImageProduct char          = 'Image';
        Args.ImageFileType char         = 'fits';
        Args.HDU                        = 1;
        Args.ReadAllFields logical      = false;
        Args.ReadFields cell            = {'JD','RA','Dec','MAG_PSF','MAG_APER_3', ...
                                           'MAGERR_PSF','MAGERR_APER_3','SN','FLAGS','FORCED', ...
                                           'X','Y','X2','Y2','XY','PSF_CHI2DOF'};
        Args.OrbEl                      = [];
        Args.INPOP                      = [];
        Args.GeoPos                     = [];
        Args.ObsCoo                     = [];
        Args.LSTType char               = 'm';
        Args.searchMSArgs cell          = {};
        Args.Concat logical             = true;
        Args.Verbose logical            = true;
    end

    Files = resolveFiles(Input, Args);
    Nf    = numel(Files);
    if Args.Verbose
        fprintf('searchMatchedSources: %d MatchedSources file(s) to process\n', Nf);
    end

    Search = struct('File',cell(Nf,1), 'ImageFile',cell(Nf,1), 'Result',cell(Nf,1), 'ME',cell(Nf,1));
    for If=1:1:Nf
        File = Files{If};
        Search(If).File = File;
        try
            if Args.ReadAllFields
                MS = MatchedSources.read(File);
            else
                MS = MatchedSources.read(File, 'Fields', fieldsToRead(File, Args.ReadFields));
            end
            [H, ImageFile] = findVisitHeader(File, Args);
            Search(If).ImageFile = ImageFile;

            R = lcUtil.searchMS(MS, 'Header',H, ...
                'OrbEl',Args.OrbEl, 'INPOP',Args.INPOP, 'GeoPos',Args.GeoPos, ...
                'ObsCoo',Args.ObsCoo, 'LSTType',Args.LSTType, ...
                Args.searchMSArgs{:});
            % stamp the columns that locate the MergedMat file onto every table
            Info = parseVisitPath(File);
            R.Merged        = stampFileId(R.Merged, Info);
            R.FastAsteroids = stampFileId(R.FastAsteroids, Info);
            R.SatGlints     = stampFileId(R.SatGlints, Info);
            Search(If).Result = R;
            if Args.Verbose
                fprintf('  [%d/%d] %s  (Merged=%d)\n', If, Nf, ...
                        shortName(File), height(R.Merged));
            end
        catch ME
            Search(If).ME = ME;
            if Args.Verbose
                fprintf('  [%d/%d] FAILED %s: %s\n', If, Nf, shortName(File), ME.message);
            end
        end
    end

    Result.Files  = string({Search.File}.');
    Result.Search = Search;
    if Args.Concat
        Result.Merged        = concatField(Search, 'Merged');
        Result.FastAsteroids = concatField(Search, 'FastAsteroids');
        Result.SatGlints     = concatField(Search, 'SatGlints');
    end
end

% =====================================================================
function Flds = fieldsToRead(File, Wanted)
    % The wanted datasets that actually exist in the file. MatchedSources.read
    % errors on an absent dataset when 'Fields' is given, so a missing field is
    % dropped here (its column then falls back to NaN downstream). JD is always
    % requested - read needs it to populate MS.JD (its 'Fields' branch does not
    % load /JD on its own).
    Keep = unique([{'JD'}, Wanted(:).'], 'stable');
    Flds = Keep;
    try
        Info  = h5info(File);
        Avail = {Info.Datasets.Name};
        Flds  = Keep(ismember(Keep, Avail));
    catch
        % if the file cannot be probed, keep the wanted list as-is
    end
end

% =====================================================================
function Info = parseVisitPath(File)
    % File-identification fields of a MatchedSources file. ProjName/TimeTag/
    % CropID come from the file name; SubDir/Year/Month/Day from the directory
    % path (.../YYYY/MM/DD/proc/<SubDir>/), per the LAST/PAST archive layout.
    Info = struct('ProjName','', 'SubDir','', 'TimeTag','', ...
                  'Year','', 'Month','', 'Day','', 'CropID','');
    File = char(File);
    [~, Base, Ext] = fileparts(File);     % field 1 (ProjName) must come from the
    Name = [Base, Ext];                   % basename, not the full path
    try, Info.ProjName = char(FileNames.getValFromFileName(Name, 'ProjName')); catch, end
    try, Info.TimeTag  = char(FileNames.getValFromFileName(Name, 'Time'));     catch, end
    try, Info.CropID   = char(FileNames.getValFromFileName(Name, 'CropID'));   catch, end

    Dir   = fileparts(File);
    Parts = regexp(Dir, filesep, 'split');
    Parts = Parts(~cellfun(@isempty, Parts));
    Ip    = find(strcmp(Parts, 'proc'), 1, 'last');   % .../YYYY/MM/DD/proc/<SubDir>
    if ~isempty(Ip)
        if Ip < numel(Parts), Info.SubDir = Parts{Ip+1}; end
        if Ip-1 >= 1,         Info.Day    = Parts{Ip-1}; end
        if Ip-2 >= 1,         Info.Month  = Parts{Ip-2}; end
        if Ip-3 >= 1,         Info.Year   = Parts{Ip-3}; end
    elseif ~isempty(Parts)
        Info.SubDir = Parts{end};                       % no 'proc': use parent dir
    end
end

% =====================================================================
function T = stampFileId(T, Info)
    % Add the file-identification columns (one value repeated per row). Empty
    % tables keep their columns (0 rows) so the schema stays uniform for concat.
    if ~istable(T)
        return
    end
    N = height(T);
    T.ProjName = repmat(string(Info.ProjName), N, 1);
    T.SubDir   = repmat(string(Info.SubDir),   N, 1);
    T.TimeTag  = repmat(string(Info.TimeTag),  N, 1);
    T.Year     = repmat(string(Info.Year),     N, 1);
    T.Month    = repmat(string(Info.Month),    N, 1);
    T.Day      = repmat(string(Info.Day),      N, 1);
    T.CropID   = repmat(string(Info.CropID),   N, 1);
end

% =====================================================================
function Files = resolveFiles(Input, Args)
    % Build a cellstr of MatchedSources file names from the various inputs.
    if isa(Input, 'AstroFileName')
        Files = cellstr(string(Input.genFull));
    elseif (ischar(Input) || (isstring(Input) && isscalar(Input))) && isfolder(Input)
        if Args.Recursive
            D = dir(fullfile(char(Input), '**', Args.FileTemplate));
        else
            D = dir(fullfile(char(Input), Args.FileTemplate));
        end
        D = D(~[D.isdir]);
        Files = fullfile({D.folder}, {D.name});
    else
        Files = cellstr(string(Input));
    end
    Files = Files(:);
end

% =====================================================================
function [H, ImageFile] = findVisitHeader(MSFile, Args)
    % Header of the image of the SAME CropID as MSFile, in the same directory.
    % The CropID is parsed from the file name (FileNames.getValFromFileName); a
    % LAST visit directory holds one MergedMat and one coadd per crop (1..24).
    % Primary is the coadd of that crop; fallback is a proc (epoch) image of the
    % same crop. [] if neither is found or ReadHeader is false.
    H = [];  ImageFile = '';
    if ~Args.ReadHeader
        return
    end
    Dir    = fileparts(MSFile);
    CropID = FileNames.getValFromFileName(MSFile, 'CropID');

    ImageFile = matchImageByCrop(Dir, Args.ImageLevel, Args.ImageProduct, Args.ImageFileType, CropID);
    if isempty(ImageFile)
        % fallback: a proc (epoch) image of the same crop
        ImageFile = matchImageByCrop(Dir, 'proc', Args.ImageProduct, Args.ImageFileType, CropID);
    end

    if ~isempty(ImageFile)
        H = AstroHeader(ImageFile, Args.HDU);
    end
end

% =====================================================================
function ImageFile = matchImageByCrop(Dir, Level, Product, Ext, CropID)
    % The file in Dir of the given Level/Product/Ext whose CropID matches CropID.
    ImageFile = '';
    D = dir(fullfile(Dir, sprintf('*_%s_%s_*.%s', Level, Product, Ext)));
    D = D(~[D.isdir]);
    for k=1:1:numel(D)
        if strcmp(FileNames.getValFromFileName(D(k).name, 'CropID'), CropID)
            ImageFile = fullfile(D(k).folder, D(k).name);
            return
        end
    end
end

% =====================================================================
function T = concatField(Search, Field)
    % Vertically concatenate one table field across all successful files.
    % Files whose columns do not match the accumulated set are kept only in
    % Search (a warning is issued) rather than aborting the whole batch.
    T = table;
    for If=1:1:numel(Search)
        R = Search(If).Result;
        if isempty(R) || ~isfield(R, Field)
            continue
        end
        Tn = R.(Field);
        if isempty(Tn) || height(Tn)==0
            continue
        end
        if height(T)==0
            T = Tn;
        else
            try
                T = [T; Tn]; %#ok<AGROW>
            catch
                warning('searchMatchedSources:concat', ...
                    'Column mismatch concatenating %s from %s - kept in Search only', ...
                    Field, shortName(Search(If).File));
            end
        end
    end
end

% =====================================================================
function S = shortName(File)
    [~, B, E] = fileparts(char(File));
    S = [B, E];
end
