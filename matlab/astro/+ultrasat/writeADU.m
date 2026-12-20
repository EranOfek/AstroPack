function writeADU(FileName, Value, LowGain, Args)
    % Write an ULTRASAT ADU image and its gain map into one FITS file, as the camera software does
    %   The first image holds the values in ADU (16 bit integers), the extension
    %   CHANNEL the gain of each pixel (8 bit, 0 = high gain, 1 = low gain).
    %   NB: the camera software writes unsigned 16 bit integers (BZERO = 32768), here
    %   they are signed; the values (0 - 16383) are the same when the file is read.
    %   An existing file is overwritten.
    % Input  : - File name.
    %          - The ADU values, without the gain bit (see ultrasat.counts2ADU).
    %          - The gain of each pixel: a scalar or a matrix of the size of the values.
    %          * ...,key,val,...
    %            'Header' - N x 3 cell {key, value, comment}, the header of the first
    %                   image. Default is {}.
    % Output : null
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % Example: [ADU, Info] = ultrasat.counts2ADU(Image, [], 'IncludeGainBit', false);
    %          ultrasat.writeADU('Image_ADU.fits', ADU, Info.LowGain, 'Header', Info.Header);
    %          Channel = FITS.read1('Image_ADU.fits', 2);

    arguments
        FileName
        Value {mustBeNumeric}
        LowGain
        Args.Header cell = {};
    end

    if isscalar(LowGain)
        LowGain = repmat(LowGain, size(Value));
    end
    if ~isequal(size(LowGain), size(Value))
        error('writeADU: the gain must be a scalar or of the size of the image, exiting..');
    end

    FileName = char(FileName);
    FITS.write(int16(Value), ['!' FileName], 'Header',Args.Header, ...
               'DataType','int16', 'Append',false, 'OverWrite',true, 'WriteTime',true);
    % the extension is written directly: FITS.write does not write the keyword EXTNAME
    Fptr  = matlab.io.fits.openFile(FileName, 'READWRITE');
    Close = onCleanup(@() matlab.io.fits.closeFile(Fptr));
    matlab.io.fits.createImg(Fptr, 'uint8', size(Value));
    matlab.io.fits.writeKey(Fptr, 'EXTNAME', 'CHANNEL', 'gain of each pixel: 0 = high, 1 = low');
    matlab.io.fits.writeImg(Fptr, uint8(LowGain));
end
