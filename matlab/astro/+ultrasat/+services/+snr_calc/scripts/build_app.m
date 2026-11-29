%==========================================================================
% Project     : ULTRASAT SOC
% Filename    : +ultrasat/+services/+snr_calc/scripts/build_app.m
% Author      : Chen Tishler
% Created     : 29/11/2026
% Modified    : 29/11/2026
% Description : Compile the SNR calculator worker with MATLAB Compiler
%==========================================================================

function build_app(OutDir)
    % Compile snr_calc_app into OutDir. Requires MATLAB Compiler.
    %
    % Input  : OutDir - output folder (created if missing)
    % Output : none (files in OutDir: snr_calc_app, run_snr_calc_app.sh, ...)
    % Author : Chen Tishler (2026)
    % Example: build_app('/tmp/snr_calc_build')
    %
    % The data folder (ASTROPACK_DATA_PATH) must be the one used at run time:
    % cats/spec/filter/AstFilterCat.m contains its path and is compiled in.

    arguments
        OutDir (1,:) char
    end

    assert(~isempty(ver('compiler')), 'MATLAB Compiler is not installed');
    snr_calc_setup_path();

    if ~isfolder(OutDir)
        mkdir(OutDir);
    end

    % Files that dependency analysis cannot find: loaded by name at run time
    Names = {'cats.spec.filter.AstFilterCat', 'vega_spec.mat'};
    Extra = cell(1, numel(Names));
    for I = 1:numel(Names)
        Extra{I} = which(Names{I});
        assert(~isempty(Extra{I}), 'file not found on the MATLAB path: %s', Names{I});
    end

    % Classes of the objects stored in the calculator MAT file are listed in
    % snr_calc_app.m (%#function)

    Options = {'-m', '-v', '-o', 'snr_calc_app', '-d', OutDir, which('snr_calc_app')};
    for I = 1:numel(Extra)
        Options = [Options, {'-a', Extra{I}}]; %#ok<AGROW>
    end

    fprintf('build_app: compiling into %s\n', OutDir);
    mcc(Options{:});
    fprintf('build_app: done\n');
end
