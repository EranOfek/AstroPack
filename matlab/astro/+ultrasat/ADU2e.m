function [Result, Counts] = ADU2e(ADU, Args)
    % convert an ULTRASAT ADU image into ADU values and the count number (electrons)
    % The two formats of ultrasat.counts2ADU cannot be told apart from the numbers, so the format
    % must be given (the header keyword ADUFMT of the simulated images; files without it made
    % before Dec 2026 are 'decimal', the files of the real camera are 'camera'):
    % 'camera'  - 14-bit words: the lowest bit is the gain (1 = low), the value goes in steps of 2 ADU;
    %             or the even values alone, 0 - 16382, with a separate gain mask
    % 'decimal' - with 13 bits we can only keep 3 precision digits (10 bits) and the exponent (3 bits),
    %             the top bit determines the gain, so we have a 14-bit binary;
    %             NB: the range of normally converted numbers is from 1 to 10^8
    % Input:  - the ADU image (or a cube of images)
    %       * ...,key,val,... 
    %       'Format'   - 'camera' or 'decimal'; must be given.
    %       'LowGain'  - the low gain conversion ratio [ADU/e-]: a scalar or a map. Default is 0.074.
    %       'HighGain' - the high gain conversion ratio [ADU/e-]: a scalar or a map. Default is 1.185.
    %       'GainMask' - the gain mask (1 = low gain) of the same size as the ADU image, needed
    %                    for ADU values without the gain bit (see ultrasat.counts2ADU). If empty,
    %                    the gain of each pixel is taken from the gain bit. Default is [].
    %       'Bias'     - [high low] bias levels [ADU] subtracted before the division by the gain,
    %                    or a 1x2 cell {High, Low} of scalars or maps
    %                    (see ultrasat.counts2ADU, whose default is [398.75 412.80]). Default is [0 0].
    %       'DroppedBit' - [ADU] the mean of the lowest bit dropped in the 'camera' format, added to
    %                    the value when the electrons are calculated. Default is 0.5, for a bias
    %                    measured in 14 bits; use 0 if the bias was measured from images in the
    %                    'camera' format. Not used for 'decimal'.
    %       A map has the size of the ADU image; for a cube it may be one map for all the images.
    % Output: - the converted value (ADU), the bias not subtracted
    %         - the count (electron) number: (ADU - bias) / gain
    % Author: A.M. Krassilchtchikov (Jul 2023)
    % Example: [Value, Counts] = ultrasat.ADU2e(ADU, 'Format','camera', 'Bias',[398.75 412.80]);
    %          [~, Counts] = ultrasat.ADU2e(Value, 'Format','camera', 'GainMask',Channel, ...
    %                                       'HighGain',HighMap, 'LowGain',LowMap, 'Bias',{BiasHigh, BiasLow});
    arguments
        ADU
        Args.Format      = '';
        Args.LowGain   {mustBeNumeric} = 0.074;
        Args.HighGain  {mustBeNumeric} = 1.185;
        Args.GainMask    = [];
        Args.Bias        = [0 0];
        Args.DroppedBit (1,1) {mustBeNumeric} = 0.5;
    end
    
    if ~any(strcmp(Args.Format, {'camera','decimal'}))
        error('ADU2e: give the Format of the ADU image, ''camera'' or ''decimal'' (see the help), exiting..');
    end
    
    ADU = single(ADU);
    
    % the values and the gain bit
    if strcmp(Args.Format, 'camera')
        if any(ADU < 0 | ADU > 2^14 - 1 | ADU ~= round(ADU), 'all')
            error('ADU2e: the camera format holds integers from 0 to 16383 only, exiting..');
        end
        IsLow  = mod(ADU, 2) > 0.5;
        Result = ADU - IsLow;
        Offset = single(Args.DroppedBit);
        if isempty(Args.GainMask) && ~any(IsLow, 'all')
            warning('ultrasat:ADU2e:NoGainBit', ['ADU2e: no pixel has the gain bit, all are taken as high gain; ', ...
                    'if the image holds the values alone, give its gain mask']);
        end
    else
        Bit14  = floor( ADU ./ 2^13 );
        Exp    = floor( ( ADU - Bit14 * 2^13 ) ./ 2^10 );
        Prec   = ADU - Bit14 .* 2^13 - Exp .* 2^10;
        Result = (Prec./10^2) .* 10.^(Exp);
        IsLow  = Bit14 > 0.5;
        Offset = single(0);
    end
    
    % the gain of each pixel
    if ~isempty(Args.GainMask)
        if ~isequal(size(Args.GainMask), size(ADU))
            error('ADU2e: the sizes of the gain mask and of the ADU image differ, exiting..');
        end
        Mask = Args.GainMask > 0.5;
        if any(IsLow & ~Mask, 'all')
            error('ADU2e: some pixels have the low gain bit, but are high gain in the gain mask, exiting..');
        end
        IsLow = Mask;
    end
    
    % the gain and the bias: scalars or maps
    if isnumeric(Args.Bias) && numel(Args.Bias) == 2
        Bias = {Args.Bias(1), Args.Bias(2)};
    elseif iscell(Args.Bias) && numel(Args.Bias) == 2
        Bias = Args.Bias;
    else
        error('ADU2e: Bias must be [high low] or a cell {High, Low}, exiting..');
    end
    SizeIm = [size(ADU,1) size(ADU,2)];
    IsPar  = @(P) isnumeric(P) && (isscalar(P) || isequal(size(P), size(ADU)) || isequal(size(P), SizeIm));
    if ~all(cellfun(IsPar, Bias))
        error('ADU2e: each bias must be a scalar or a map of the size of the ADU image, exiting..');
    end
    if ~IsPar(Args.HighGain) || ~IsPar(Args.LowGain)
        error('ADU2e: each gain must be a scalar or a map of the size of the ADU image, exiting..');
    end
    Sel    = @(High, Low) single(High) .* ~IsLow + single(Low) .* IsLow;
    Counts = (Result + Offset - Sel(Bias{1}, Bias{2})) ./ Sel(Args.HighGain, Args.LowGain);
    
end
