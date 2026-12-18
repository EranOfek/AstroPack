function build(Blosc2Dir, Args)
    % Build io.blosc2.mex.mex_blosc2 against the C-Blosc2 library.
    %   C-Blosc2 is linked statically, so the MEX file needs nothing at run time. See io/+blosc2/README.md for
    %   building the library itself.
    %   A MEX file built with an older MATLAB and an older C library (glibc) also runs with newer ones, not the
    %   reverse: the file in the repository is built with MATLAB R2020b and a compiler that targets glibc 2.17, so
    %   that it runs on the LAST nodes (R2020b, Ubuntu 20.04) and on newer machines.
    % Input  : - Directory holding include/blosc2.h, include/b2nd.h and lib/libblosc2.a.
    %          * ...,key,val,...
    %            'Compiler' - Path of the C compiler (gcc) to use instead of MATLAB's default, e.g. a conda-forge
    %                   gcc whose sysroot is an old glibc. Default is '' (MATLAB's default).
    % Author : Dana Kovaleva (Nov 2026)
    % Example: io.blosc2.mex.build('/home/dana/Soft/blosc2build/install')
    %          io.blosc2.mex.build('/home/dana/Soft/blosc2build/install', ...
    %                  'Compiler','/home/dana/miniforge3/envs/b2build/bin/x86_64-conda-linux-gnu-gcc')

    arguments
        Blosc2Dir {mustBeTextScalar}
        Args.Compiler {mustBeTextScalar} = '';
    end

    Blosc2Dir = char(Blosc2Dir);
    Here      = fileparts(mfilename('fullpath'));
    Inc       = fullfile(Blosc2Dir, 'include');
    Lib       = fullfile(Blosc2Dir, 'lib', 'libblosc2.a');
    if ~isfile(fullfile(Inc,'b2nd.h')) || ~isfile(Lib)
        error('io:blosc2:build', 'b2nd.h or libblosc2.a not found under %s', Blosc2Dir);
    end
    Opt = {};
    if ~isempty(Args.Compiler)
        Opt = {['GCC=' char(Args.Compiler)]};
    end
    mex(Opt{:}, '-R2018a', '-O', ['-I' Inc], fullfile(Here,'mex_blosc2.c'), Lib, '-lpthread', '-lm', '-ldl', '-lrt', ...
        '-outdir', Here);
end
