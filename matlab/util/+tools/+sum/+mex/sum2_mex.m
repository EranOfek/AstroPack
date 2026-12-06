% Sum of array.^2 over one of the dimensions, ignore NaNs.
%   Eqivalent to: sum(Array.^2, Dim, 'omitnan')
% Input  : - An array.
%          - Dim. Default is 1.
% Output : - sum of squares.
% Note   : - Not a drop-in replacement for sum(Array.^2):
%            NaNs are skipped (sum returns NaN), and with Dim=1 a row
%            vector is not summed (output is the squared elements).
%          - Each call costs ~8 us. Slower than sum(Array.^2) below
%            ~1e4 elements (x16 at 1e3), ~x1.4 faster at 1e6 (#887).
% Compilation: mex -R2018a CXXFLAGS='$CXXFLAGS -O3 -march=native -mavx2 -mfma -Ofast -ffast-math -fno-math-errno -fno-trapping-math -funroll-loops -fopenmp' LDFLAGS='$LDFLAGS -fopenmp' sum2_mex.cpp
% Author : ChatGPT + Eran Ofek (Apr 2026)
% Example: tools.sum.sum2_mex(Array,1);