function [Array, Header, Extra, Meta] = read1(File, Args)
    % Read a Blosc2 NDArray file (.b2nd): the array, its FITS header, the additional arrays and the metadata.
    %   Reads the files written by io.blosc2.write1 or by python-blosc2 (see io/+blosc2/README.md). Any numeric
    %   or logical dtype, 2-D or N-D. The FITS header, if any, is the variable-length metadata 'FITS_HEADER'
    %   (80-character cards); the other metadata entries holding a Blosc2 frame are the additional arrays.
    % Input  : - File name, or the whole file already read into memory as a uint8 vector.
    %          * ...,key,val,...
    %            'ReadWhole' - Read the whole file with fread, then unpack it. Faster over the network (one read
    %                   instead of many small ones); about the same from a local disk. Default is true.
    %            'HeaderType' - 'cell' (3-column cell array: key, value, comment) or 'char' (the header text).
    %                   Default is 'cell'.
    %            'NThreads' - Number of decompression threads. Use 1 inside parfor workers. Default is 1.
    % Output : - The array, of the class of its dtype. The stored shape (N1, ..., Nk) becomes a MATLAB array of
    %            size [N1 ... Nk], so an image is Image(Y,X), as numpy's image[y,x]; a 1-D array is a column.
    %          - Header, as set by 'HeaderType'; empty if the file has none.
    %          - Struct of the additional arrays, one field per metadata entry holding a Blosc2 frame
    %            (e.g. Extra.MASK); struct() if none.
    %          - Struct of the other metadata entries: strings as char, anything else as uint8 bytes.
    % Author : Dana Kovaleva (Nov 2026)
    % Example: Im = io.blosc2.read1('image.b2nd');
    %          [D, H, Extra] = io.blosc2.read1('pair.b2nd');  Mask = Extra.MASK;
    %          fid = fopen('image.b2nd'); B = fread(fid,Inf,'*uint8'); fclose(fid); Im = io.blosc2.read1(B);

    arguments
        File
        Args.ReadWhole(1,1) logical = true;
        Args.HeaderType             = 'cell';
        Args.NThreads(1,1) double   = 1;
    end

    if isstring(File)
        File = char(File);
    end
    if ischar(File) && Args.ReadWhole
        Fid = fopen(File, 'r');
        if Fid < 0
            error('io:blosc2:read1:open', 'Cannot open %s', File);
        end
        File = fread(Fid, Inf, '*uint8');
        fclose(Fid);
    end
    if ~(ischar(File) || isa(File,'uint8'))
        error('io:blosc2:read1:input', 'Input must be a file name or a uint8 vector');
    end

    if nargout > 1
        [Array, ~, Names, Values] = io.blosc2.mex.mex_blosc2('decode', File, Args.NThreads);
    else
        Array = io.blosc2.mex.mex_blosc2('decode', File, Args.NThreads);
    end
    Array = toMatlabOrder(Array);

    if nargout > 1
        IsHeader   = strcmp(Names, 'FITS_HEADER');
        HeaderText = '';
        if any(IsHeader)
            HeaderText = Values{find(IsHeader, 1)};
        end
        switch lower(Args.HeaderType)
            case 'char'
                Header = HeaderText;
            case 'cell'
                Header = headerText2cell(HeaderText);
            otherwise
                error('io:blosc2:read1:HeaderType', 'HeaderType must be ''cell'' or ''char''');
        end

        Extra = struct();
        Meta  = struct();
        for I = find(~IsHeader)
            Field   = matlab.lang.makeValidName(Names{I});
            Val     = Values{I};
            IsArray = false;
            if nargout > 2 && isa(Val, 'uint8') && numel(Val) > 4
                try
                    Extra.(Field) = toMatlabOrder(io.blosc2.mex.mex_blosc2('decode', Val, Args.NThreads));
                    IsArray = true;
                catch
                    IsArray = false;
                end
            end
            if ~IsArray
                Meta.(Field) = Val;
            end
        end
    end
end

function A = toMatlabOrder(A)
    % the MEX returns the C-order memory as a MATLAB array of the reversed shape
    if ismatrix(A)
        A = A.';
    else
        A = permute(A, ndims(A):-1:1);
    end
end

function Header = headerText2cell(Text)
    % FITS header text (80-character cards) -> 3-column cell {Key, Value, Comment}. Values: number, logical,
    % or char (quotes removed, '' -> '); long strings continued with CONTINUE cards are joined; a blank value
    % is NaN (blank in FITS <-> NaN in MATLAB).
    Ncard  = floor(numel(Text)/80);
    Header = cell(Ncard, 3);
    Nh     = 0;
    Done   = false;
    I      = 0;
    while ~Done && I < Ncard
        I    = I + 1;
        Card = Text((I-1)*80 + (1:80));
        Key  = strtrim(Card(1:8));
        if strcmp(Key, 'END')
            Done = true;
        elseif strcmp(Key, 'CONTINUE') && Nh > 0 && ischar(Header{Nh,2})
            [Val, Com] = parseValue(Card(11:end));
            Prev = Header{Nh,2};
            if endsWith(Prev, '&')
                Prev = Prev(1:end-1);
            end
            Header{Nh,2} = [Prev Val];
            if ~isempty(Com)
                Header{Nh,3} = Com;
            end
        else
            if strcmp(Card(9:10), '= ')
                [Val, Com] = parseValue(Card(11:end));
            elseif startsWith(Card, 'HIERARCH ') && contains(Card, '=')
                J   = strfind(Card, '=');
                Key = strtrim(Card(10:J(1)-1));
                [Val, Com] = parseValue(Card(J(1)+1:end));
            else
                Val = '';
                Com = strtrim(Card(9:end));
            end
            Nh = Nh + 1;
            Header(Nh,:) = {Key, Val, Com};
        end
    end
    Header = Header(1:Nh,:);
end

function [Val, Com] = parseValue(S)
    % value and comment of a card's value field
    S   = strtrim(S);
    Com = '';
    if startsWith(S, '''')
        % quoted string: '' inside means one quote
        Val  = '';
        I    = 2;
        Done = false;
        while ~Done && I <= numel(S)
            if S(I) == '''' && I < numel(S) && S(I+1) == ''''
                Val(end+1) = ''''; %#ok<AGROW>
                I = I + 2;
            elseif S(I) == ''''
                Done = true;
            else
                Val(end+1) = S(I); %#ok<AGROW>
                I = I + 1;
            end
        end
        Val  = deblank(Val);
        Rest = S(min(I+1,numel(S)+1):end);
        J = strfind(Rest, '/');
        if ~isempty(J)
            Com = strtrim(Rest(J(1)+1:end));
        end
    else
        J = strfind(S, '/');
        if ~isempty(J)
            Com = strtrim(S(J(1)+1:end));
            S   = strtrim(S(1:J(1)-1));
        end
        switch S
            case 'T'
                Val = true;
            case 'F'
                Val = false;
            case ''
                Val = NaN;
            otherwise
                Val = str2double(S);
                if isnan(Val) && ~strcmpi(S, 'nan')
                    Val = S;
                end
        end
    end
end
