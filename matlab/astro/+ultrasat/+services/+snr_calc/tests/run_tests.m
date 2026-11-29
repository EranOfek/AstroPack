%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : +ultrasat/+services/+snr_calc/tests/run_tests.m
% Author      : Chen Tishler
% Created     : 29/11/2026
% Modified    : 29/11/2026
% Description : Run all MATLAB tests of the SNR calculator service
%==========================================================================

function run_tests()
    % Run the tests in this folder, throw if any test fails.
    % Input  : none (AstroPack must be on the MATLAB path)
    % Output : none
    % Author : Chen Tishler (2026)
    % Example: matlab -batch "cd('<this folder>'); run_tests"

    Results = runtests(fileparts(mfilename('fullpath')));
    disp(table(Results));
    assertSuccess(Results);
end
