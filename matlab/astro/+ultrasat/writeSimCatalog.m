function writeSimCatalog(FileName, Sources, Background, Args)
    % Write the source catalog and the background of a simulated ULTRASAT image into one FITS file
    %   The first (empty) HDU holds the header of the image, HDU 2 (SOURCES) a
    %   row per source, HDU 3 (BACKGROUND) a row per background component.
    %   Called by ultrasat.usim, which makes the tables; their columns are
    %   explained in the header of the file (the comments of TTYPEn).
    %   All the columns are numbers, so FITS.readTable1 reads both tables.
    %   An existing file is overwritten.
    % Input  : - File name.
    %          - A table of the sources. Each column is written with its class
    %            (double, single, int32 or int16), with the VariableUnits and the
    %            VariableDescriptions of the table. It may have no rows.
    %          - A table of the background components, in the same way.
    %          * ...,key,val,...
    %            'Header' - N x 3 cell {key, value, comment}, the header of the
    %                   first HDU. Default is {}.
    %            'SourceKeys' - the same, added to the header of SOURCES. Default is {}.
    %            'BackgroundKeys' - the same for BACKGROUND. Default is {}.
    % Output : null
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % Example: ultrasat.usim('Cat',1000, 'Exposure',[1 300]);
    %          Src  = FITS.readTable1('SimImage_tileB_Catalog.fits');
    %          Back = FITS.readTable1('SimImage_tileB_Catalog.fits', 'HDUnum',3);

    arguments
        FileName
        Sources table
        Background table
        Args.Header cell         = {};
        Args.SourceKeys cell     = {};
        Args.BackgroundKeys cell = {};
    end

    FileName = char(FileName);
    Fptr  = matlab.io.fits.createFile(['!' FileName]);
    Close = onCleanup(@() matlab.io.fits.closeFile(Fptr));
    % the first table makes also the empty first HDU
    writeTable(Fptr, Sources,    'SOURCES',    Args.SourceKeys);
    writeTable(Fptr, Background, 'BACKGROUND', Args.BackgroundKeys);
    if ~isempty(Args.Header)
        matlab.io.fits.movAbsHDU(Fptr, 1);
        HeaderField = HEAD.HeaderField;
        FITS.writeHeader(Fptr, FITS.prepareHeader(Args.Header, HeaderField, 'WriteTime',true), HeaderField);
    end
end

function writeTable(Fptr, T, ExtName, Keys)
    % append one table with its header keywords to an open FITS file
    Ncol  = width(T);
    Names = T.Properties.VariableNames;
    Form  = cell(1, Ncol);
    for Icol = 1:Ncol
        switch class(T.(Names{Icol}))
            case 'double'
                Form{Icol} = '1D';
            case 'single'
                Form{Icol} = '1E';
            case 'int32'
                Form{Icol} = '1J';
            case 'int16'
                Form{Icol} = '1I';
            otherwise
                error('writeSimCatalog: the column %s has an unsupported class %s, exiting..', Names{Icol}, class(T.(Names{Icol})));
        end
    end
    matlab.io.fits.createTbl(Fptr, 'binary', height(T), Names, Form, T.Properties.VariableUnits, ExtName);
    for Icol = 1:Ncol
        if height(T) > 0    % writeCol does not accept an empty column
            matlab.io.fits.writeCol(Fptr, Icol, 1, T.(Names{Icol}));
        end
        matlab.io.fits.writeKey(Fptr, sprintf('TTYPE%d', Icol), Names{Icol}, T.Properties.VariableDescriptions{Icol});
    end
    for Ikey = 1:size(Keys, 1)
        matlab.io.fits.writeKey(Fptr, Keys{Ikey,:});
    end
end
