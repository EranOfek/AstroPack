function Result = unitTest()
    % unitTest for the io.blosc2 package (read1, write1)
    %   Uses unitTest_image.b2nd: 37 x 53 float32, value(r,c) = ((r-1)*53 + (c-1))*0.25 - 100, rows 11..20 and
    %   columns 21..53 set to 0, with a FITS header (made with python-blosc2). Writes temporary files in tempdir.
    % Example: io.blosc2.unitTest
    io.msgStyle(LogLevel.Test, '@start', 'io.blosc2 test started');

    %% read1 on a file written by python-blosc2
    File = fullfile(fileparts(mfilename('fullpath')), 'unitTest_image.b2nd');
    [C, R] = meshgrid(0:52, 0:36);
    Expected = single((R*53 + C)*0.25 - 100);
    Expected(11:20, 21:53) = 0;

    % file name, read whole (default) and through the library
    [Im, H] = io.blosc2.read1(File);
    assert(isa(Im,'single') && isequal(size(Im), [37 53]));
    assert(isequal(Im, Expected));
    Im2 = io.blosc2.read1(File, 'ReadWhole',false);
    assert(isequal(Im2, Expected));

    % bytes already in memory
    Fid = fopen(File, 'r'); B = fread(Fid, Inf, '*uint8'); fclose(Fid);
    assert(isequal(io.blosc2.read1(B), Expected));

    % header as a 3-column cell
    assert(size(H,2) == 3);
    Get = @(Hd,Key) Hd{strcmp(Hd(:,1),Key), 2};
    assert(Get(H,'EXPTIME') == 20.5);
    assert(strcmp(Get(H,'OBJECT'), 'O''Brien field'));
    assert(Get(H,'ISREF') == true);
    assert(strcmp(Get(H,'LONGSTR'), repmat('x',1,100)));
    assert(strcmp(H{strcmp(H(:,1),'EXPTIME'),3}, 'exposure time [s]'));

    % header as text
    [~, Ht] = io.blosc2.read1(File, 'HeaderType','char');
    assert(ischar(Ht) && mod(numel(Ht),80) == 0 && startsWith(Ht,'EXPTIME ='));

    %% write1 -> read1: classes, shapes, special values
    Tmp = [tempname '.b2nd'];
    Cleanup = onCleanup(@() deleteIfExists(Tmp));

    Classes = {'single','double','int8','uint8','int16','uint16','int32','uint32','int64','uint64'};
    for I = 1:numel(Classes)
        A = cast(reshape(mod((1:(300*170)) * 7919, 251), 300, 170), Classes{I});
        A(1:100, 1:50) = 0;
        io.blosc2.write1(Tmp, A);
        Back = io.blosc2.read1(Tmp);
        assert(isa(Back, Classes{I}) && isequal(Back, A), 'round trip failed for %s', Classes{I});
    end
    % extreme integer values
    A = [intmin('int64') intmax('int64'); 0 -1];
    io.blosc2.write1(Tmp, A);
    assert(isequal(io.blosc2.read1(Tmp), A));
    A = uint32([0 1; intmax('uint32') 2^31]);
    io.blosc2.write1(Tmp, A);
    assert(isequal(io.blosc2.read1(Tmp), A));
    % logical
    A = rand(40, 33) > 0.5;
    io.blosc2.write1(Tmp, A);
    assert(isequal(io.blosc2.read1(Tmp), A));
    % NaN, Inf, -0: bit-exact
    A = single(randn(64, 65));
    A([1 5 9]) = NaN; A(2) = Inf; A(3) = -Inf; A(4) = -0;
    io.blosc2.write1(Tmp, A);
    Back = io.blosc2.read1(Tmp);
    assert(isequal(typecast(Back(:), 'uint32'), typecast(A(:), 'uint32')));
    % row, column, 3-D and 4-D arrays
    Shapes = {[1 50], [50 1], [7 9 4], [5 6 3 2], [3 4 1 2]};
    for I = 1:numel(Shapes)
        A = reshape(single(1:prod(Shapes{I})), Shapes{I});
        io.blosc2.write1(Tmp, A);
        Back = io.blosc2.read1(Tmp);
        assert(isequal(size(Back), size(A)) && isequal(Back, A), 'shape [%s] failed', num2str(Shapes{I}));
    end
    % orientation as in numpy: A(r,c) is stored at index r*Ncol + c (C order)
    A = single(reshape(0:11, 4, 3).');      % A(r,c) = (r-1)*4 + (c-1), size [3 4]
    B = io.blosc2.write1('', A);
    Flat = io.blosc2.mex.mex_blosc2('decode', B);     % C-order memory
    assert(isequal(Flat(:).', single(0:11)));

    %% parameters: codecs, filters, chunks, threads, bytes only
    A = single(randn(300, 257));
    A(:, 1:128) = 0;
    Codecs = {'lz4','lz4hc','zstd','zlib','blosclz'};
    for I = 1:numel(Codecs)
        io.blosc2.write1(Tmp, A, 'Codec',Codecs{I});
        assert(isequal(io.blosc2.read1(Tmp), A), 'codec %s failed', Codecs{I});
    end
    Filters = {'shuffle','bitshuffle','none'};
    for I = 1:numel(Filters)
        io.blosc2.write1(Tmp, A, 'Filter',Filters{I});
        assert(isequal(io.blosc2.read1(Tmp), A), 'filter %s failed', Filters{I});
    end
    io.blosc2.write1(Tmp, A, 'Chunks',[300 257], 'Blocks',[32 257], 'CLevel',9);
    assert(isequal(io.blosc2.read1(Tmp), A));
    io.blosc2.write1(Tmp, A, 'Chunks',[100 100], 'Blocks',[17 23], 'NThreads',4);
    assert(isequal(io.blosc2.read1(Tmp, 'NThreads',4), A));
    B = io.blosc2.write1('', A);
    assert(isa(B,'uint8') && iscolumn(B) && isequal(io.blosc2.read1(B), A));
    % zeros pack to almost nothing
    Bz = io.blosc2.write1('', zeros(1726, 1726, 'single'));
    assert(numel(Bz) < 50000);

    %% header, additional arrays and metadata
    Hw = {'EXPTIME', 20.5, 'exposure time [s]'; ...
          'NCOADD', 20, ''; ...
          'BIGINT', int64(123456789012), ''; ...
          'SMALL', 1.25e-12, 'small'; ...
          'OBJECT', 'O''Brien field', ''; ...
          'SHORT', 'ab', ''; ...
          'ISREF', true, ''; ...
          'NOVAL', NaN, 'blank value'; ...
          'LONGSTR', [repmat('x',1,90) '''' repmat('y',1,60)], 'a long one'; ...
          'COMMENT', 'a comment card', ''; ...
          'REFID', 'LAST.01.02.03_1626_000_001_014', 'reference'};
    Mask = uint32(randi(2^20, 300, 257));
    Mask(1:200, :) = 0;
    PSF  = single(rand(25, 25));
    io.blosc2.write1(Tmp, A, 'Header',Hw, 'Extra',struct('MASK',Mask,'PSF',PSF), 'Meta',struct('LAYOUT','pair v1'));
    [Back, Hr, Extra, Meta] = io.blosc2.read1(Tmp);
    assert(isequal(Back, A));
    assert(isequal(Extra.MASK, Mask) && isequal(Extra.PSF, PSF));
    assert(strcmp(Meta.LAYOUT, 'pair v1'));
    assert(Get(Hr,'EXPTIME') == 20.5 && Get(Hr,'NCOADD') == 20 && Get(Hr,'BIGINT') == 123456789012);
    assert(Get(Hr,'SMALL') == 1.25e-12);
    assert(strcmp(Get(Hr,'OBJECT'), 'O''Brien field') && strcmp(Get(Hr,'SHORT'), 'ab'));
    assert(Get(Hr,'ISREF') == true && isnan(Get(Hr,'NOVAL')));
    assert(strcmp(Get(Hr,'LONGSTR'), Hw{strcmp(Hw(:,1),'LONGSTR'),2}));
    assert(strcmp(Get(Hr,'REFID'), 'LAST.01.02.03_1626_000_001_014'));
    assert(any(strcmp(Hr(:,1),'COMMENT')));
    [~, Ht] = io.blosc2.read1(Tmp, 'HeaderType','char');
    assert(mod(numel(Ht),80) == 0 && endsWith(strtrim(Ht), 'END'));
    % header as text, and as an AstroHeader
    io.blosc2.write1(Tmp, A, 'Header',Ht);
    [~, Ht2] = io.blosc2.read1(Tmp, 'HeaderType','char');
    assert(strcmp(Ht2, Ht));
    if exist('AstroHeader', 'class')
        AH = AstroHeader;
        AH.Data = Hw;
        io.blosc2.write1(Tmp, A, 'Header',AH);
        [~, Hr2] = io.blosc2.read1(Tmp);
        assert(Get(Hr2,'EXPTIME') == 20.5);
    end
    % no header
    io.blosc2.write1(Tmp, A);
    [~, H0, E0, M0] = io.blosc2.read1(Tmp);
    assert(isempty(H0) && isempty(fieldnames(E0)) && isempty(fieldnames(M0)));

    io.msgStyle(LogLevel.Test, '@passed', 'io.blosc2 test passed');
    Result = true;
end

function deleteIfExists(File)
    if isfile(File)
        delete(File);
    end
end
