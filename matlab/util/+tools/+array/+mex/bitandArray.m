% (MEX) Perform a bit-wise and operation along all elements in an array.
%   For less effient function use: tools.array.bitand_array
% Input  : - Array of any number of dimensions (uint8, 16, 32, 64).
%          - Dimension along to perform the operation (positive integer).
%            A dimension beyond ndims(A) returns A itself.
% Output : - Array of the same class, with size 1 along the dimension.
% Author : Eran Ofek (2025 Sep) 
% Compilation: mex -R2018a CXXFLAGS="$CXXFLAGS -O3 -std=c++11 -march=x86-64-v3 -mavx2 -mfma -fopenmp -fno-math-errno -fno-trapping-math" LDFLAGS="$LDFLAGS -fopenmp" bitandArray.cpp
% Example: Val2=tools.array.mex.bitandArray(A,1);
%          Mask=tools.array.mex.bitandArray(uint32(randi(255,10,10,5)),3);