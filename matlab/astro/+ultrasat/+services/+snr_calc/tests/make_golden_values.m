%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : +ultrasat/+services/+snr_calc/tests/make_golden_values.m
% Author      : Chen Tishler
% Created     : 29/11/2026
% Modified    : 29/11/2026
% Description : Write reference results, computed by calling the calculator
%               directly (not through processRequest).
%==========================================================================

function make_golden_values()
    % Write golden_values.json next to this file.
    % Input  : none
    % Output : none (file golden_values.json)
    % Author : Chen Tishler (2026)
    % Example: make_golden_values()
    %
    % Regenerate only when the calculator or its data change on purpose.

    Calc = UltrasatPerf2GUI();

    Base = struct('action', 'snr', 'ExpTime', 300, 'NumImages', 3, 'R', 1, ...
        'Source', 'PicklesModels', 'PicklesModels', 'A 0.0 V', ...
        'SnrMagnitude', 22, 'LimitingMagnitude', 5);

    Requests = {};

    % All radial distances, for a few sources
    Selected = {'A 0.0 V', 'G 2.0 V', 'M 5.0 V'};
    for R = 1:25
        for I = 1:numel(Selected)
            Q = Base; Q.R = R; Q.PicklesModels = Selected{I};
            Requests{end+1} = Q; %#ok<AGROW>
        end
        for T = {'2000', '20000'}
            Requests{end+1} = blackBody(Base, R, T{1}); %#ok<AGROW>
        end
    end

    % All sources, at the center of the field of view
    [Pickles, Temperatures] = Calc.getSources();
    for I = 1:numel(Pickles)
        Q = Base; Q.PicklesModels = char(Pickles{I});
        Requests{end+1} = Q; %#ok<AGROW>
    end
    for I = 1:numel(Temperatures)
        Requests{end+1} = blackBody(Base, 1, char(Temperatures{I})); %#ok<AGROW>
    end

    % Limits of the numeric inputs
    Limits = {'ExpTime', [5 9000]; 'NumImages', [1 999]; ...
        'SnrMagnitude', [1 30]; 'LimitingMagnitude', [1 9999]};
    for I = 1:size(Limits, 1)
        for Value = Limits{I, 2}
            Q = Base; Q.(Limits{I, 1}) = Value;
            Requests{end+1} = Q; %#ok<AGROW>
        end
    end

    Lines = cell(1, numel(Requests));
    for I = 1:numel(Requests)
        Q = Requests{I};
        if strcmp(Q.Source, 'BlackBody')
            Spectrum = ['Planck spectrum T=', Q.BlackBodyTemperature, '.000000'];
        else
            Spectrum = Q.PicklesModels;
        end
        Result = Calc.calcSNR('ExpTime', Q.ExpTime, 'NumImages', Q.NumImages, 'R', Q.R, ...
            'Source', Spectrum, 'SnrMagnitude', Q.SnrMagnitude, ...
            'LimitingMagnitude', Q.LimitingMagnitude);
        assert(strcmp(Result.message, 'calcSNR: OK'), 'case %d: %s', I, Result.message);
        Lines{I} = jsonencode(struct('request', Q, 'result_snr', Result.ResultSnr, ...
            'result_limiting_magnitude', Result.ResultLimitingMagnitude));
    end

    FileName = fullfile(fileparts(mfilename('fullpath')), 'golden_values.json');
    Fid = fopen(FileName, 'wt');
    assert(Fid > 0, 'cannot write %s', FileName);
    fprintf(Fid, '[\n%s\n]\n', strjoin(Lines, sprintf(',\n')));
    fclose(Fid);
    fprintf('make_golden_values: %d cases written to %s\n', numel(Lines), FileName);
end

% ===========================================================================

function Q = blackBody(Base, R, Temperature)
    % Build a black-body request from the base request.

    Q = rmfield(Base, 'PicklesModels');
    Q.R = R;
    Q.Source = 'BlackBody';
    Q.BlackBodyTemperature = Temperature;
end
