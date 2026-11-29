%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : +ultrasat/+services/+snr_calc/processRequest.m
% Author      : Chen Tishler
% Created     : 02/11/2025
% Modified    : 29/11/2026
% Description : SNR calculator request dispatcher (flat JSON API, matching
%               the too_planner pattern). Replaces processSnrJson.m.
%==========================================================================

function Output = processRequest(Input)
    % Process request: dispatch on action (flat JSON, no inner json_text).
    %
    % Input  : struct with .action ('health'|'snr') and action-specific fields.
    %            For 'snr':
    %              .ExpTime              - exposure time of one image [s], > 0
    %              .NumImages            - number of images, integer >= 1
    %              .R                    - 1-based index into the radial distance
    %                                      table (UltrasatPerf Rdeg, 1..25)
    %              .Source               - 'PicklesModels' | 'BlackBody'
    %              .PicklesModels        - spectrum name, e.g. 'A 0.0 V'
    %              .BlackBodyTemperature - temperature [K], e.g. '2000'
    %              .SnrMagnitude         - source AB magnitude, used for the SNR
    %              .LimitingMagnitude    - detection SNR, used for the limiting
    %                                      magnitude (legacy field name)
    % Output : struct with .status ('ok'|'error') and .message;
    %            for a successful 'snr' also .result_snr and
    %            .result_limiting_magnitude
    % Author : Chen Tishler (2026)
    % Example: Out = ultrasat.services.snr_calc.processRequest(struct('action','health'))

    Output = struct;
    Output.status  = 'error';
    Output.message = 'MATLAB: Exception in processRequest';

    try
        if ~isstruct(Input) || ~isscalar(Input) || ~isfield(Input, 'action')
            error('SnrCalc:BadRequest', 'processRequest: missing field: action');
        end

        switch char(string(Input.action))
            case 'health'
                % A reference calculation proves that the calculator and its
                % data files are usable, not only that MATLAB is running.
                Reference = struct('ExpTime', 300, 'NumImages', 3, 'R', 1, ...
                    'Source', 'PicklesModels', 'PicklesModels', 'A 0.0 V', ...
                    'SnrMagnitude', 22, 'LimitingMagnitude', 5);
                processSnr(Reference);
                Output.status  = 'ok';
                Output.message = 'health: OK';

            case 'snr'
                Output = processSnr(Input);

            otherwise
                Output.message = 'processRequest: unknown action';
        end

    catch Ex
        Output = struct;
        Output.status = 'error';
        if startsWith(Ex.identifier, 'SnrCalc:')
            % Our own messages are safe to show to the user
            Output.message = Ex.message;
        else
            % Internal errors may contain server paths: log them, do not return them
            Output.message = 'SNR calculation failed, see the MATLAB worker log';
        end
        io.msgLog(LogLevel.Error, 'processRequest: identifier=''%s'', message=''%s''', ...
            Ex.identifier, Ex.message);
    end
end

% ===========================================================================

function Output = processSnr(Input)
    % Validate the request, run the calculator and build the response.

    Calc = getCalculator();

    Params = struct;
    Params.ExpTime           = requireNumber(Input, 'ExpTime');
    Params.NumImages         = requireNumber(Input, 'NumImages');
    Params.R                 = requireNumber(Input, 'R');
    Params.Source            = spectrumName(Input);
    Params.SnrMagnitude      = requireNumber(Input, 'SnrMagnitude');
    Params.LimitingMagnitude = requireNumber(Input, 'LimitingMagnitude');

    if Params.ExpTime <= 0
        error('SnrCalc:BadValue', 'ExpTime must be positive');
    end
    if Params.NumImages < 1 || Params.NumImages ~= round(Params.NumImages)
        error('SnrCalc:BadValue', 'NumImages must be a positive integer');
    end
    NumR = numel(Calc.getRdeg());
    if Params.R < 1 || Params.R > NumR || Params.R ~= round(Params.R)
        error('SnrCalc:BadValue', 'R must be an integer between 1 and %d', NumR);
    end
    if Params.LimitingMagnitude <= 0
        error('SnrCalc:BadValue', 'LimitingMagnitude (detection SNR) must be positive');
    end
    if isempty(Calc.sourceIndex('Source', Params.Source))
        error('SnrCalc:BadSource', 'unknown source ''%s''', Params.Source);
    end

    ArgsCell = namedargs2cell(Params);
    Result = Calc.calcSNR(ArgsCell{:});

    % calcSNR reports failures in the message, not by throwing
    if startsWith(string(Result.message), "error")
        error('UltrasatPerf2GUI:calcSNR', '%s', char(Result.message));
    end

    Snr    = scalarOrNaN(Result.ResultSnr);
    LimMag = scalarOrNaN(Result.ResultLimitingMagnitude);
    if ~isfinite(Snr) && ~isfinite(LimMag)
        error('SnrCalc:NoResult', 'No finite result for these input values');
    end

    % jsonencode writes NaN/Inf as null
    Output = struct;
    Output.status                    = 'ok';
    Output.message                   = char(Result.message);
    Output.result_snr                = Snr;
    Output.result_limiting_magnitude = LimMag;
end

% ===========================================================================

function Calc = getCalculator()
    % Load the calculator (15 MB MAT file) once per MATLAB process.

    persistent Cached
    if isempty(Cached)
        io.msgLog(LogLevel.Info, 'processRequest: loading UltrasatPerf2GUI');
        Cached = UltrasatPerf2GUI();
    end
    Calc = Cached;
end

% ===========================================================================

function Value = requireNumber(Input, FieldName)
    % Return a finite numeric scalar field, or throw.

    if ~isfield(Input, FieldName)
        error('SnrCalc:MissingField', 'Missing required field: %s', FieldName);
    end
    Value = Input.(FieldName);
    if ~isnumeric(Value) || ~isscalar(Value) || ~isfinite(Value)
        error('SnrCalc:BadValue', 'Field %s must be a number', FieldName);
    end
    Value = double(Value);
end

% ===========================================================================

function Name = spectrumName(Input)
    % Translate the source fields to the spectrum name used by the calculator.

    switch requireText(Input, 'Source')
        case 'PicklesModels'
            Name = requireText(Input, 'PicklesModels');

        case 'BlackBody'
            Temperature = requireText(Input, 'BlackBodyTemperature');
            if isempty(regexp(Temperature, '^\d+$', 'once'))
                error('SnrCalc:BadValue', 'BlackBodyTemperature must be a whole number of kelvin');
            end
            Name = ['Planck spectrum T=', Temperature, '.000000'];

        otherwise
            error('SnrCalc:BadValue', 'Source must be PicklesModels or BlackBody');
    end
end

% ===========================================================================

function Text = requireText(Input, FieldName)
    % Return a non-empty text field (integers are accepted and converted), or throw.

    if ~isfield(Input, FieldName)
        error('SnrCalc:MissingField', 'Missing required field: %s', FieldName);
    end
    Value = Input.(FieldName);
    if isnumeric(Value) && isscalar(Value) && isfinite(Value) && Value == round(Value)
        Text = sprintf('%d', Value);
    elseif ischar(Value) && isrow(Value)
        Text = Value;
    else
        error('SnrCalc:BadValue', 'Field %s must be a text value', FieldName);
    end
end

% ===========================================================================

function Value = scalarOrNaN(Value)
    % Calculator results are scalars; an empty result becomes NaN.

    if isempty(Value)
        Value = NaN;
    else
        Value = double(real(Value(1)));
    end
end
