%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : +ultrasat/+services/+snr_calc/scripts/snr_calc_app.m
% Author      : Chen Tishler
% Created     : 29/11/2026
% Modified    : 29/11/2026
% Description : Entry point of the compiled SNR calculator worker (mcc), see
%               build_app.m
%==========================================================================

function snr_calc_app()
    % Main function of the compiled application: run the service (blocking).
    %
    % Input  : none (environment: SOC_PATH, ASTROPACK_CONFIG_PATH)
    % Output : none
    % Author : Chen Tishler (2026)
    % Example: snr_calc_app()

    % Classes stored inside P90_UP_test_60_ZP_Var_Cern_21.mat. The compiler
    % cannot see them in the source, so they are listed here. Without this,
    % load() returns uint32 data instead of the objects.
    %#function UltrasatPerf AstroSpec AstFilter AstroDataType BitDictionary
    %#function Configuration LogFile LogLevel MaskImage MsgLogger Tran2D
    %#function io.Syslog io.chlog.ChLogger

    ultrasat.services.snr_calc.snr_calc_service();
end
