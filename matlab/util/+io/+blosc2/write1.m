function Bytes = write1(File, Array, Args)
    % Write a numeric array to a Blosc2 NDArray file (.b2nd), with a FITS header and more arrays in the metadata.
    %   Blosc2 packs the array losslessly, block by block (byte reordering + lz4 or zstd); blocks that are all zero
    %   take almost no space. The file opens in python-blosc2 (blosc2.open), and io.blosc2.read1 reads it back.
    %   The FITS header is stored as the variable-length metadata 'FITS_HEADER' (80-character cards, END
    %   included), each additional array as a Blosc2 frame in the metadata entry of its name
    %   (python: blosc2.ndarray_from_cframe(A.schunk.vlmeta['MASK'])).
    %   Orientation: the MATLAB array of size [N1 N2 ... Nk] is stored with shape (N1, N2, ..., Nk) in C order,
    %   as numpy and astropy see an image: Image(Y,X) in MATLAB is image[y,x] in numpy.
    % Input  : - File name. If empty, nothing is written and the file's bytes are only returned.
    %          - Array: numeric (real) or logical, 2-D or N-D (at most 16 dimensions).
    %          * ...,key,val,...
    %            'Header' - FITS header: 3-column cell {Key, Value, Comment}, AstroHeader, or char (80-character
    %                   cards). NaN or empty values are written as blank values. Default is {} (no header).
    %            'Extra' - Struct of additional arrays, one per field (e.g. struct('MASK',Mask,'PSF',PSF)), each
    %                   packed with the same parameters and stored in the metadata entry named after the field
    %                   (at most 31 characters). Default is struct().
    %            'Meta' - Struct of char values, stored as metadata strings. Default is struct().
    %            'Codec' - 'lz4' | 'lz4hc' | 'zstd' | 'zlib' | 'blosclz'. Default is 'lz4'.
    %            'CLevel' - Compression level 0-9. Default is 5.
    %            'Filter' - 'bitshuffle' | 'shuffle' | 'none'. Default is 'bitshuffle' (on LAST
    %                   pairs: D the same, the uint32 Mask 2.5 times smaller than with 'shuffle').
    %            'Chunks' - Chunk shape, one value per dimension of the MATLAB array, or 'auto': 256 in the first
    %                   two dimensions, 1 in the others (clipped to the array size). Default is 'auto'.
    %            'Blocks' - Block shape (each block is packed separately, inside a chunk), or 'auto': 64 in the
    %                   first two dimensions, 1 in the others (clipped to the chunk shape). Default is 'auto'.
    %            'NThreads' - Number of compression threads. Use 1 inside parfor workers. Default is 1.
    % Output : - The file's bytes (uint8 column).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: io.blosc2.write1('pair.b2nd', single(D), 'Header',H, 'Extra',struct('MASK',uint32(M)));
    %          B = io.blosc2.write1('', magic(4));

    arguments
        File
        Array {mustBeNumericOrLogical}
        Args.Header                  = {};
        Args.Extra struct            = struct();
        Args.Meta struct             = struct();
        Args.Codec                   = 'lz4';
        Args.CLevel(1,1) double      = 5;
        Args.Filter                  = 'bitshuffle';
        Args.Chunks                  = 'auto';
        Args.Blocks                  = 'auto';
        Args.NThreads(1,1) double    = 1;
    end

    Names  = {};
    Values = {};

    % FITS header
    HeaderText = header2text(Args.Header);
    if ~isempty(HeaderText)
        Names{end+1}  = 'FITS_HEADER';
        Values{end+1} = HeaderText;
    end

    % additional arrays: each its own frame
    ExtraNames = fieldnames(Args.Extra);
    for I = 1:numel(ExtraNames)
        Names{end+1}  = ExtraNames{I}; %#ok<AGROW>
        Values{end+1} = encode(Args.Extra.(ExtraNames{I}), Args, 'auto', 'auto'); %#ok<AGROW>
    end

    % metadata strings
    MetaNames = fieldnames(Args.Meta);
    for I = 1:numel(MetaNames)
        Val = Args.Meta.(MetaNames{I});
        if isstring(Val)
            Val = char(Val);
        end
        if ~ischar(Val)
            error('io:blosc2:write1:Meta', 'Meta values must be char (field %s)', MetaNames{I});
        end
        Names{end+1}  = MetaNames{I}; %#ok<AGROW>
        Values{end+1} = Val; %#ok<AGROW>
    end

    Bytes = encode(Array, Args, Args.Chunks, Args.Blocks, Names, Values);

    if ~isempty(File)
        Fid = fopen(char(File), 'w');
        if Fid < 0
            error('io:blosc2:write1:open', 'Cannot open %s for writing', char(File));
        end
        Count = fwrite(Fid, Bytes, 'uint8');
        fclose(Fid);
        if Count ~= numel(Bytes)
            error('io:blosc2:write1:write', 'Wrote %d of %d bytes to %s', Count, numel(Bytes), char(File));
        end
    end
end

function Bytes = encode(Array, Args, Chunks, Blocks, Names, Values)
    % pack one array into a frame; MATLAB order -> C order
    if nargin < 5
        Names  = {};
        Values = {};
    end
    if ~(isnumeric(Array) || islogical(Array)) || ~isreal(Array) || issparse(Array)
        error('io:blosc2:write1:Array', 'Arrays must be real, full, numeric or logical');
    end
    Size  = size(Array);
    Ndim  = numel(Size);
    if Ndim > 16
        error('io:blosc2:write1:Array', 'At most 16 dimensions');
    end
    if any(Size == 0)
        error('io:blosc2:write1:Array', 'Empty arrays cannot be written');
    end
    [Chunks, Blocks] = chunkShape(Size, Chunks, Blocks);
    if Ndim == 2
        Data = Array.';
    else
        Data = permute(Array, Ndim:-1:1);
    end
    Bytes = io.blosc2.mex.mex_blosc2('encode', Data, Size, Chunks, Blocks, dtypeOf(Array), ...
                                     char(Args.Codec), Args.CLevel, char(Args.Filter), Args.NThreads, Names, Values);
end

function [Chunks, Blocks] = chunkShape(Size, Chunks, Blocks)
    % chunk and block shapes (MATLAB order = the C-order shape (N1, ..., Nk))
    Ndim = numel(Size);
    if ischar(Chunks) || isstring(Chunks)
        Chunks = ones(1, Ndim);
        Chunks(1:2) = 256;
    end
    if ischar(Blocks) || isstring(Blocks)
        Blocks = ones(1, Ndim);
        Blocks(1:2) = 64;
    end
    if numel(Chunks) ~= Ndim || numel(Blocks) ~= Ndim
        error('io:blosc2:write1:Chunks', 'Chunks and Blocks need one value per dimension (%d)', Ndim);
    end
    Chunks = double(min(Chunks(:).', Size));
    Blocks = double(min(Blocks(:).', Chunks));
end

function Dtype = dtypeOf(Array)
    % NumPy dtype string of a MATLAB class (little-endian)
    switch class(Array)
        case 'single',  Dtype = '<f4';
        case 'double',  Dtype = '<f8';
        case 'int8',    Dtype = '|i1';
        case 'uint8',   Dtype = '|u1';
        case 'int16',   Dtype = '<i2';
        case 'uint16',  Dtype = '<u2';
        case 'int32',   Dtype = '<i4';
        case 'uint32',  Dtype = '<u4';
        case 'int64',   Dtype = '<i8';
        case 'uint64',  Dtype = '<u8';
        case 'logical', Dtype = '|b1';
        otherwise
            error('io:blosc2:write1:class', 'Class %s is not supported', class(Array));
    end
end

function Text = header2text(Header)
    % FITS header (cell, AstroHeader or char) -> 80-character cards ending with END; '' for no header
    if isa(Header, 'AstroHeader')
        Header = Header.Data;
    end
    if isstring(Header)
        Header = char(Header);
    end
    if ischar(Header)
        Text = Header(:).';
        if ~isempty(Text)
            Text = [Text, blanks(mod(-numel(Text), 80))];
            Cards = reshape(Text, 80, []).';
            if ~any(startsWith(cellstr(Cards), 'END '))  && ~any(strcmp(strtrim(cellstr(Cards)), 'END'))
                Text = [Text, pad80('END')];
            end
        end
        return
    end
    if isempty(Header)
        Text = '';
        return
    end
    if ~iscell(Header) || size(Header,2) < 2
        error('io:blosc2:write1:Header', 'Header must be a 3-column cell, an AstroHeader or char');
    end
    if size(Header,2) < 3
        Header(:,3) = {''};
    end
    Cards = cell(size(Header,1), 1);
    for I = 1:size(Header,1)
        Cards{I} = card(Header{I,1}, Header{I,2}, Header{I,3});
    end
    Text = [Cards{:}, pad80('END')];
end

function C = card(Key, Val, Com)
    % one header line -> one or more 80-character cards
    Key = upper(strtrim(char(Key)));
    if isstring(Val)
        Val = char(Val);
    end
    if isstring(Com)
        Com = char(Com);
    end
    if isempty(Com) || ~ischar(Com)
        Com = '';
    end
    if isempty(Key) || any(strcmp(Key, {'END'}))
        C = '';
        return
    end
    if any(strcmp(Key, {'COMMENT','HISTORY'}))
        % commentary card(s): the text is the value, or the comment
        if ischar(Val) && ~isempty(Val)
            Txt = Val;
        else
            Txt = Com;
        end
        Txt = Txt(:).';
        C   = pad80([sprintf('%-8s', Key), Txt(1:min(end,72))]);
        Txt = Txt(min(end,72)+1:end);
        while ~isempty(Txt)
            C   = [C, pad80([sprintf('%-8s', Key), Txt(1:min(end,72))])]; %#ok<AGROW>
            Txt = Txt(min(end,72)+1:end);
        end
        return
    end
    if numel(Key) > 8
        Prefix = ['HIERARCH ' Key ' = '];
    else
        Prefix = sprintf('%-8s= ', Key);
    end

    if ischar(Val)
        % quoted string, '' for a quote; continued with CONTINUE cards when too long
        Q = strrep(Val(:).', '''', '''''');
        Room = 80 - numel(Prefix) - 2;               % characters between the quotes on the first card
        if numel(Q) <= Room
            if numel(Q) < 8
                Q = [Q, blanks(8 - numel(Q))];
            end
            C = withComment([Prefix, '''', Q, ''''], Com);
            return
        end
        % long string: pieces of at most Room-1 characters + '&', not splitting a doubled quote
        C = '';
        First = true;
        while ~isempty(Q)
            if First
                Lead = Prefix;
            else
                Lead = 'CONTINUE  ';
            end
            Room = 80 - numel(Lead) - 3;
            N = min(numel(Q), Room);
            if N < numel(Q)
                % do not end the piece between the two characters of a doubled quote
                Nq = numel(regexp(Q(1:N), '''+$', 'match', 'once'));
                if mod(Nq, 2) == 1
                    N = N - 1;
                end
                C = [C, pad80([Lead, '''', Q(1:N), '&', ''''])]; %#ok<AGROW>
            else
                C = [C, withComment([Lead, '''', Q(1:N), ''''], Com)]; %#ok<AGROW>
            end
            Q = Q(N+1:end);
            First = false;
        end
        return
    end

    if islogical(Val) && isscalar(Val)
        Str = 'F';
        if Val
            Str = 'T';
        end
    elseif isnumeric(Val) && isscalar(Val) && isfinite(Val)
        if isinteger(Val) || (Val == round(Val) && abs(Val) < 1e15)
            Str = sprintf('%d', Val);
        else
            Str = upper(sprintf('%.16G', double(Val)));
            if isempty(regexp(Str, '[.E]', 'once'))
                Str = [Str '.'];
            end
        end
    else
        % NaN, Inf, empty or anything else: blank value (blank in FITS <-> NaN in MATLAB)
        Str = '';
    end
    C = withComment([Prefix, sprintf('%20s', Str)], Com);
end

function C = withComment(Card, Com)
    % append ' / comment' if there is room, then pad to 80
    if ~isempty(Com)
        Card = [Card, ' / ', Com];
    end
    C = pad80(Card(1:min(end,80)));
end

function C = pad80(S)
    C = [S, blanks(80 - numel(S))];
end
