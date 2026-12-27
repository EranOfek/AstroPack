function [AI, T] = readProducts(Input, Args)
    % Read the products of (New, Ref) pairs written by saveProducts: Image, Mask and PSF of each pair, as AstroImage.
    %   Reads the files written by pipeline.last.transients.saveProducts:
    %   the Image (D, with its header) and the Mask from Blosc2 .b2nd files
    %   (io.blosc2.read1) and the PSF from FITS. The REFID of each pair is
    %   the part of the FieldID after the last '.' (issue #1580).
    %   The input is either the products of the pairs (any of their files),
    %   or New coadd file names: then all the pairs of each New are found
    %   in its directory (or in 'Path'), i.e., the files with the New's
    %   time, counter, CCD and crop, the level 'coadd.zogyD' and the FieldID
    %   '<New FieldID>.<REFID>'.
    %   The result is an AstroImage per pair, not an AstroZOGY: the New and
    %   the Ref are not stored, so S, Scorr and Z2 cannot be remade.
    % Input  : - File names (char, string array or cell): pair product files
    %            (level 'coadd.zogyD' with a REFID in the FieldID; any
    %            product) or New coadd files (any product, e.g.
    %            '..._sci_coadd_Image_1.fits').
    %          * ...,key,val,...
    %            'Path' - For New file names: the directory of the pair
    %                   files. If empty, the directory of each New file.
    %                   Default is ''.
    %            'Level' - The level of the pair files. Default is 'coadd.zogyD'.
    %            'ReadMask' - Read the Mask. Default is true.
    %            'ReadPSF' - Read the PSF. Default is true.
    %            'NThreads' - Number of decompression threads of
    %                   io.blosc2.read1. Default is 1.
    % Output : - An AstroImage array, one per pair, with the Image and its
    %            header, the Mask (default bit dictionary) and the PSF. The
    %            image file name is in AI.ImageData.FileName.
    %          - A table, one row per pair: REFID, FieldID (with the REFID),
    %            CropID, ImageFile, MaskFile, PSFFile ("" for a missing file).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: % all the pairs of a New
    %          [AI, T] = pipeline.last.transients.readProducts('/path/LAST.01.02.01_20260809.180951.212_clear_1626.N2_000_001_001_sci_coadd_Image_1.fits');
    %          % one pair
    %          AI = pipeline.last.transients.readProducts('/path/LAST.01.02.01_20260809.180951.212_clear_1626.N2.227696_000_001_001_sci_coadd.zogyD_Image_1.b2nd');

    arguments
        Input
        Args.Path                    = '';
        Args.Level                   = 'coadd.zogyD';
        Args.ReadMask logical        = true;
        Args.ReadPSF logical         = true;
        Args.NThreads(1,1) double    = 1;
    end

    Input = string(Input);
    Input = Input(:);

    % the Image file of each pair
    ImageFiles = strings(0,1);
    for I=1:1:numel(Input)
        ImageFiles = [ImageFiles; pairImageFiles(Input(I), Args.Path, Args.Level)]; %#ok<AGROW>
    end
    ImageFiles = unique(ImageFiles, 'stable');

    Npair = numel(ImageFiles);
    T = table(nan(Npair,1), strings(Npair,1), strings(Npair,1), ImageFiles, strings(Npair,1), strings(Npair,1), ...
              'VariableNames',{'REFID','FieldID','CropID','ImageFile','MaskFile','PSFFile'});
    AI = AstroImage([Npair 1]);

    for Ipair=1:1:Npair
        % the names of the pair's files
        FN = AstroFileName(ImageFiles(Ipair));
        T.FieldID(Ipair) = string(FN.FieldID);
        T.CropID(Ipair)  = string(FN.CropID);
        [~, RefStr]      = splitRefID(T.FieldID(Ipair));
        T.REFID(Ipair)   = str2double(RefStr);
        [P, ~, ~] = fileparts(ImageFiles(Ipair));

        % Image (D) with its header
        [D, H] = io.blosc2.read1(char(ImageFiles(Ipair)), 'NThreads',Args.NThreads);
        AI(Ipair).Image = D;
        if ~isempty(H)
            AI(Ipair).HeaderData.Data = H;
        end
        AI(Ipair).ImageData.FileName = char(ImageFiles(Ipair));

        % Mask
        if Args.ReadMask
            FN.Product  = "Mask";
            FN.FileType = "b2nd";
            MaskFile = fullfile(P, FN.genFile);
            if isfile(MaskFile)
                AI(Ipair).MaskData.Image = io.blosc2.read1(char(MaskFile), 'NThreads',Args.NThreads);
                if isempty(AI(Ipair).MaskData.Dict)
                    AI(Ipair).MaskData.Dict = BitDictionary('BitMask.Image.Default');
                end
                T.MaskFile(Ipair) = string(MaskFile);
            end
        end

        % PSF
        if Args.ReadPSF
            FN.Product  = "PSF";
            FN.FileType = "fits";
            PSFFile = fullfile(P, FN.genFile);
            if isfile(PSFFile)
                AI(Ipair).PSFData.DataPSF = FITS.read1(char(PSFFile));
                T.PSFFile(Ipair) = string(PSFFile);
            end
        end
    end
end

function Files = pairImageFiles(File, Path, Level)
    % The Image files of the pairs: of a pair product file, or of all pairs of a New file
    FN = AstroFileName(File);
    [P, ~, ~] = fileparts(File);
    if strcmp(string(FN.Level), string(Level))
        % a pair product file: its Image file
        FN.Product  = "Image";
        FN.FileType = "b2nd";
        Files = string(fullfile(P, FN.genFile));
        if ~isfile(Files)
            error('pipeline:last:transients:readProducts:NoFile', 'No Image file of the pair: %s', Files);
        end
    else
        % a New file: all its pairs, FieldID '<New FieldID>.<REFID>'
        if ~isempty(Path)
            P = string(Path);
        end
        NewField    = string(FN.FieldID);
        FN.Level    = string(Level);
        FN.FieldID  = NewField + ".*";
        FN.Product  = "Image";
        FN.FileType = "b2nd";
        D = dir(fullfile(P, FN.genFile));
        Files = string(fullfile({D.folder}, {D.name}))';
        % keep only the FieldIDs '<New FieldID>.<one part>' (the glob also
        % matches a New field with more '.' parts)
        Keep = false(numel(Files),1);
        for I=1:1:numel(Files)
            Keep(I) = strcmp(splitRefID(string(AstroFileName(Files(I)).FieldID)), NewField);
        end
        Files = Files(Keep);
    end
end

function [Base, RefStr] = splitRefID(FieldID)
    % Split a pair FieldID at its last '.': the New's FieldID and the REFID ("" if there is no '.')
    Parts = split(FieldID, '.');
    if numel(Parts) < 2
        Base   = FieldID;
        RefStr = "";
    else
        Base   = join(Parts(1:end-1), '.');
        RefStr = Parts(end);
    end
end
