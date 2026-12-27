function [Files, Info] = saveProducts(AD, TCL1, Args)
    % Write the products of the (New, Ref) pairs of a visit: Image and Mask packed with Blosc2, the PSF in FITS, and TCL1.
    %   For each AstroDiff (e.g., AstroZOGY) pair three files are written:
    %   the Image (D) with its header and the Mask, each to a Blosc2
    %   NDArray file (.b2nd, see io.blosc2.write1), and the PSF to FITS,
    %   as in production. Run it after imProc.sub.pairProducts, which sets
    %   D to zero outside the reference (blocks of zeros take almost no
    %   space) and adds the pair keywords (REFID, FN, FR, NEW_ZP, REF_ZP,
    %   COVFRAC, OWNFRAC, NPAIRS) to the header.
    %   The files are named after the New, with the level 'coadd.zogyD' and
    %   the REFID after a '.' at the end of the FieldID (issue #1580), e.g.
    %   LAST.01.02.01_20260809.180951.212_clear_1626.N2.227696_000_001_001_sci_coadd.zogyD_Image_1.b2nd
    %   LAST.01.02.01_20260809.180951.212_clear_1626.N2.227696_000_001_001_sci_coadd.zogyD_Mask_1.b2nd
    %   LAST.01.02.01_20260809.180951.212_clear_1626.N2.227696_000_001_001_sci_coadd.zogyD_PSF_1.fits
    %   The FieldID may already carry '.' parts (here 'N2'), so the REFID is
    %   the part after the last '.'; AstroFileName.getBaseFieldID still
    %   gives the field. A pair without a REFID (field references) keeps
    %   the FieldID of the New. If two pairs would get the same name (e.g.,
    %   two field references of one New), nothing is written and an error
    %   is raised.
    %   The header goes only with the Image, as in production; the CROPID,
    %   FIELDID and OBJECT keywords are not changed.
    %   TCL1 is written to FITS, named as in PipelineDemon.saveDataProductsII
    %   (FieldID of the New, CropID 0, product 'Cat').
    %   Read the files back with:
    %   [D, Head] = io.blosc2.read1(ImageFile); Mask = io.blosc2.read1(MaskFile); PSF = FITS.read1(PSFFile);
    % Input  : - An AstroDiff object array of the pairs, with the New
    %            image file name in AD.New.ImageData.FileName.
    %          - TCL1 (AstroCatalog). If empty, it is not written.
    %            Default is AstroCatalog.
    %          * ...,key,val,...
    %            'Path' - The output directory. If empty, the directory of
    %                   the New image of each pair. Default is ''.
    %            'Level' - The level of the file names.
    %                   Default is 'coadd.zogyD'.
    %            'RefIDKey' - The header keyword of the REFID.
    %                   Default is 'REFID'.
    %            'SaveImage' - Write the Image files. Default is true.
    %            'SaveMask' - Write the Mask files. Default is true.
    %            'SavePSF' - Write the PSF files. Default is true.
    %            'SaveTCL1' - Write TCL1. Default is true.
    %            'write1Args' - A cell array of arguments to pass to
    %                   io.blosc2.write1 (e.g., 'NThreads'). Default is {}.
    % Output : - A structure of file names (full path), "" for a file not
    %            written:
    %            .Image, .Mask, .PSF - String arrays, one per pair.
    %            .TCL1 - The TCL1 file name.
    %          - Info: a structure:
    %            .Bytes - [Npair x 2] size of the Image and Mask files [bytes].
    %            .Time - The write time of the files of each pair [s].
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [AD, ADc, TCL1, TCL2, Status, Info] = pipeline.last.pipes.pipelineIIm(VisitPath, 'RefMode','all');
    %          Files = pipeline.last.transients.saveProducts(AD, TCL1);

    arguments
        AD
        TCL1                         = AstroCatalog;
        Args.Path                    = '';
        Args.Level                   = 'coadd.zogyD';
        Args.RefIDKey                = 'REFID';
        Args.SaveImage logical       = true;
        Args.SaveMask logical        = true;
        Args.SavePSF logical         = true;
        Args.SaveTCL1 logical        = true;
        Args.write1Args cell         = {};
    end

    Nad = numel(AD);
    Files.Image = strings(Nad,1);
    Files.Mask  = strings(Nad,1);
    Files.PSF   = strings(Nad,1);
    Files.TCL1  = "";
    Info.Bytes  = zeros(Nad,2);
    Info.Time   = zeros(Nad,1);

    % the file name of each pair (the product and file type are set per file)
    FN    = cell(Nad,1);
    Names = strings(Nad,1);
    for Iad=1:1:Nad
        FN{Iad}    = pairFileName(AD(Iad), Args.Level, Args.RefIDKey);
        Names(Iad) = string(fullfile(outPath(Args.Path, AD(Iad)), FN{Iad}.genFile));
    end

    % the names must be unique, or one pair would overwrite another
    [~, IndUnique] = unique(Names);
    if numel(IndUnique) < Nad
        Idup = setdiff((1:Nad).', IndUnique);
        error('pipeline:last:transients:saveProducts:SameName', ...
              'Pairs get the same file name (no REFID to tell them apart?): %s', Names(Idup(1)));
    end

    for Iad=1:1:Nad
        P  = outPath(Args.Path, AD(Iad));
        T0 = tic;

        % Image (D) with its header, packed
        if Args.SaveImage && ~isempty(AD(Iad).Image)
            FN{Iad}.Product  = "Image";
            FN{Iad}.FileType = "b2nd";
            File  = fullfile(P, FN{Iad}.genFile);
            Bytes = io.blosc2.write1(char(File), AD(Iad).Image, 'Header',AD(Iad).HeaderData, Args.write1Args{:});
            Info.Bytes(Iad,1) = numel(Bytes);
            Files.Image(Iad)  = string(File);
        end

        % Mask, packed, without header (as in production)
        if Args.SaveMask && ~isempty(AD(Iad).MaskData) && ~isempty(AD(Iad).MaskData.Image)
            FN{Iad}.Product  = "Mask";
            FN{Iad}.FileType = "b2nd";
            File  = fullfile(P, FN{Iad}.genFile);
            Bytes = io.blosc2.write1(char(File), AD(Iad).MaskData.Image, Args.write1Args{:});
            Info.Bytes(Iad,2) = numel(Bytes);
            Files.Mask(Iad)   = string(File);
        end

        % PSF in FITS without header, written as by imProc.io.saveProductImage in production
        if Args.SavePSF && ~AD(Iad).isemptyProperty('PSF')
            FN{Iad}.Product  = "PSF";
            FN{Iad}.FileType = "fits";
            File = fullfile(P, FN{Iad}.genFile);
            AD(Iad).write1(char(File), 'PSF', 'FileType','fits', 'WriteHeader',false, 'OverWrite',true, ...
                           'WriteMethodImages','Simple');
            Files.PSF(Iad) = string(File);
        end
        Info.Time(Iad) = toc(T0);
    end

    % TCL1, as PipelineDemon.saveDataProductsII names it
    if Args.SaveTCL1 && Nad>0 && ~isempty(TCL1) && ~TCL1.isemptyCatalog
        FNc = newFileName(AD(1));
        FNc.FileType = "fits";
        FNc.Level    = string(Args.Level);
        FNc.CropID   = 0;
        FNc.Product  = "Cat";
        File = fullfile(outPath(Args.Path, AD(1)), FNc.genFile);
        TCL1.write1(char(File), 'FileType','fits', 'OverWrite',true, 'WriteMethodTables','Standard');
        Files.TCL1 = string(File);
    end
end

function FN = pairFileName(AD, Level, RefIDKey)
    % The AstroFileName of a pair: the New's, with the level, and '.<REFID>' added to the FieldID
    FN = newFileName(AD);
    FN.Level = string(Level);
    RefID = AD.HeaderData.getVal(RefIDKey);
    if isnumeric(RefID) && isscalar(RefID) && isfinite(RefID)
        FN.FieldID = string(FN.FieldID) + "." + string(sprintf('%d', RefID));
    end
end

function FN = newFileName(AD)
    % The AstroFileName of the New image of a pair
    NewFile = AD.New.ImageData.FileName;
    if isempty(NewFile)
        error('pipeline:last:transients:saveProducts:NoFileName', ...
              'The New image of a pair has no file name (AD.New.ImageData.FileName)');
    end
    FN = AstroFileName.parseString2AstroFileName(NewFile);
end

function P = outPath(Path, AD)
    % The output directory: Path, or the directory of the New image
    if isempty(Path)
        P = fileparts(char(AD.New.ImageData.FileName));
    else
        P = char(Path);
    end
end
