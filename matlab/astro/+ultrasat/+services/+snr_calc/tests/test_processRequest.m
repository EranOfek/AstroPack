%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : +ultrasat/+services/+snr_calc/tests/test_processRequest.m
% Author      : Chen Tishler
% Created     : 29/11/2026
% Modified    : 29/11/2026
% Description : Tests for ultrasat.services.snr_calc.processRequest
%==========================================================================

function tests = test_processRequest
    % Function-based tests.
    % Example: runtests(<this folder>)
    tests = functiontests(localfunctions);
end


function testHealth(TestCase)
    Out = ultrasat.services.snr_calc.processRequest(struct('action', 'health'));
    verifyEqual(TestCase, Out.status, 'ok', Out.message);
end


function testGoldenValues(TestCase)
    % Requests decoded from JSON must give the calculator's reference results
    Cases = jsondecode(fileread(fullfile(fileparts(mfilename('fullpath')), 'golden_values.json')));
    if isstruct(Cases)
        Cases = num2cell(Cases);
    end
    verifyGreaterThan(TestCase, numel(Cases), 100);
    for I = 1:numel(Cases)
        Out = ultrasat.services.snr_calc.processRequest(Cases{I}.request);
        verifyEqual(TestCase, Out.status, 'ok', Out.message);
        verifyEqual(TestCase, Out.result_snr, Cases{I}.result_snr, 'AbsTol', 1e-9);
        verifyEqual(TestCase, Out.result_limiting_magnitude, ...
            Cases{I}.result_limiting_magnitude, 'AbsTol', 1e-9);
    end
end


function testKnownValue(TestCase)
    % Value also found in the production output files of 2023
    Out = ultrasat.services.snr_calc.processRequest(baseRequest());
    verifyEqual(TestCase, Out.result_snr, 6.42, 'AbsTol', 1e-9);
    verifyEqual(TestCase, Out.result_limiting_magnitude, 22.35, 'AbsTol', 1e-9);
end


function testExampleFiles(TestCase)
    Folder = fullfile(fileparts(fileparts(mfilename('fullpath'))), 'examples');
    Names = {'01_health.json', '02_snr.json', '03_snr_blackbody.json'};
    for I = 1:numel(Names)
        Request = jsondecode(fileread(fullfile(Folder, Names{I})));
        Out = ultrasat.services.snr_calc.processRequest(Request);
        verifyEqual(TestCase, Out.status, 'ok', [Names{I}, ': ', Out.message]);
    end
end


function testNumericTemperatureAccepted(TestCase)
    Request = blackBodyRequest(2000);
    Out = ultrasat.services.snr_calc.processRequest(Request);
    verifyEqual(TestCase, Out.status, 'ok', Out.message);
end


function testInvalidRequests(TestCase)
    % Every invalid input gives status 'error' and no result fields
    Base = baseRequest();
    Bad = { ...
        struct(), ...
        struct('action', 'nothing'), ...
        struct('action', 5), ...
        rmfield(Base, 'ExpTime'), ...
        change(Base, 'ExpTime', 0), ...
        change(Base, 'ExpTime', '300'), ...
        change(Base, 'ExpTime', [300 400]), ...
        change(Base, 'ExpTime', []), ...
        change(Base, 'NumImages', 0), ...
        change(Base, 'NumImages', 1.5), ...
        change(Base, 'R', 0), ...
        change(Base, 'R', 26), ...
        change(Base, 'R', 2.5), ...
        change(Base, 'LimitingMagnitude', -1), ...
        change(Base, 'SnrMagnitude', NaN), ...
        change(Base, 'Source', 'Other'), ...
        change(Base, 'PicklesModels', 'Z 9.9 X'), ...
        rmfield(Base, 'PicklesModels'), ...
        blackBodyRequest('12345'), ...
        blackBodyRequest('hot')};
    for I = 1:numel(Bad)
        Out = ultrasat.services.snr_calc.processRequest(Bad{I});
        verifyEqual(TestCase, Out.status, 'error', sprintf('case %d: %s', I, Out.message));
        verifyFalse(TestCase, isfield(Out, 'result_snr'), sprintf('case %d', I));
        verifyNotEmpty(TestCase, Out.message);
    end
end


function Request = baseRequest()
    Request = struct('action', 'snr', 'ExpTime', 300, 'NumImages', 3, 'R', 1, ...
        'Source', 'PicklesModels', 'PicklesModels', 'A 0.0 V', ...
        'SnrMagnitude', 22, 'LimitingMagnitude', 5);
end


function Request = blackBodyRequest(Temperature)
    Request = rmfield(baseRequest(), 'PicklesModels');
    Request.Source = 'BlackBody';
    Request.BlackBodyTemperature = Temperature;
end


function S = change(S, Name, Value)
    S.(Name) = Value;
end
