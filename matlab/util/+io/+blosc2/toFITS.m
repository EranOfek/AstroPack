function OutFiles = toFITS(InFile, OutFile, Args)
    % Convert a Blosc2 NDArray file (.b2nd) to a FITS file, with its FITS header.
    %   Reads the file with io.blosc2.read1 and writes the array, with the
    %   header stored in the file (if any), to a single-HDU FITS file
    %   (FITS.writeSimpleFITS; the data type is that of the array, e.g.
    %   uint32 for a mask). Each additional array of the file (e.g. 'MASK'
    %   written with write1 'Extra') goes to its own FITS file, named after
    %   the output file with '_<NAME>' added before the extension.
    % Input  : - The .b2nd file name.
    %          - The FITS file name. If empty, the input name with the
    %            extension '.fits' in place of '.b2nd'. Default is ''.
    %          * ...,key,val,...
    %            'OverWrite' - Overwrite existing FITS files. If false and a
    %                   file exists, an error is raised. Default is false.
    %            'WriteExtra' - Write the additional arrays. Default is true.
    % Output : - String array of the FITS files written: the main file
    %            first, then one per additional array.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: io.blosc2.toFITS('LAST..._coadd.zogyD_Image_1.b2nd');
    %          io.blosc2.toFITS('pair.b2nd', '/tmp/pair.fits', 'OverWrite',true);

    arguments
        InFile
        OutFile                      = '';
        Args.OverWrite logical       = false;
        Args.WriteExtra logical      = true;
    end

    InFile = char(InFile);
    % the default output name: the input with the extension .fits
    if isempty(OutFile)
        [P, Name, Ext] = fileparts(InFile);
        if ~strcmpi(Ext, '.b2nd')
            Name = [Name Ext];
        end
        OutFile = fullfile(P, [Name '.fits']);
    end
    OutFile = char(OutFile);

    [Array, Header, Extra] = io.blosc2.read1(InFile);

    % the main array with its header
    writeOne(Array, OutFile, Header, Args.OverWrite);
    OutFiles = string(OutFile);

    % each additional array to its own file, without header
    if Args.WriteExtra
        ExtraNames = fieldnames(Extra);
        [P, Name, Ext] = fileparts(OutFile);
        for I=1:1:numel(ExtraNames)
            ExtraFile = fullfile(P, sprintf('%s_%s%s', Name, ExtraNames{I}, Ext));
            writeOne(Extra.(ExtraNames{I}), ExtraFile, {}, Args.OverWrite);
            OutFiles(end+1,1) = string(ExtraFile); %#ok<AGROW>
        end
    end
end

function writeOne(Array, File, Header, OverWrite)
    % Write one array to a single-HDU FITS file, refusing to overwrite unless asked
    if isfile(File)
        if OverWrite
            delete(File);
        else
            error('io:blosc2:toFITS:Exists', 'The file %s exists (use ''OverWrite'',true)', File);
        end
    end
    % logical arrays are written as uint8, FITS has no logical image type
    if islogical(Array)
        Array = uint8(Array);
    end
    if isempty(Header)
        Header = cell(0,3);
    end
    FITS.writeSimpleFITS(Array, File, 'Header',Header, 'SanifyPath',false);
end
