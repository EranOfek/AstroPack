function HeaderStr = generateHeaderBlocks(HeaderCell, DataClass, DataSize)
    % Given a 3 column cell array of an header, create a string containing
    %       the entire FITS header blocks. COMMENT/HISTORY text is written
    %       without quotes; long text and long string values continue on
    %       further lines.
    % Input  : - A 3 columns cell array (3rd column ignored).
    % Output : - A string containing N*2880 bytes of the entire FITS header.
    % AUthor : Eran Ofek (Jan 2022)
    % Example: HeaderStr = io.fits.generateHeaderBlocks(AI.HeaderData.Data)
    
    arguments
        HeaderCell
        DataClass = [];
        DataSize  = [];
    end

    BYTE_PER_BLOCK = 2880;
    CHAR_PER_LINE  = 80;
    KEY_LENGTH     = 8;
    MAX_COMMENT_LENGTH = 72;   % text after "COMMENT " / "HISTORY "
    MAX_STRING_LENGTH  = 67;   % piece of a continued string value
    
    % clean header
    
    Flag = all(cellfun(@isempty, HeaderCell(:,1:2)),2);
    HeaderCell = HeaderCell(~Flag,:);
    
    Nlines = size(HeaderCell,1);

    % Each row gives one or more 80-character lines: COMMENT/HISTORY text
    % longer than 72 characters and string values longer than 68
    % characters continue on further lines (issue #1386)
    Lines = cell(Nlines,1);
    for Iline=1:1:Nlines
        Key   = HeaderCell{Iline,1};
        Value = HeaderCell{Iline,2};
        if isempty(Key)
            Key = ' ';
        end
        Line = repmat(' ',[1 CHAR_PER_LINE]);
        Line(1:numel(Key)) = Key;
        switch upper(Key)
            case {'COMMENT','HISTORY'}
                % "COMMENT text": no '=' and no quotes; empty text gives no line
                if ischar(Value)
                    Text = deblank(Value);
                else
                    Text = '';
                end
                Nseg = ceil(numel(Text)./MAX_COMMENT_LENGTH);
                Lines{Iline} = repmat(' ',[Nseg CHAR_PER_LINE]);
                for Iseg=1:1:Nseg
                    Seg = Text(((Iseg-1).*MAX_COMMENT_LENGTH+1):min(Iseg.*MAX_COMMENT_LENGTH, numel(Text)));
                    Lines{Iline}(Iseg,1:7) = upper(Key);
                    Lines{Iline}(Iseg,9:(8+numel(Seg))) = Seg;
                end

            case 'END'
                Lines{Iline} = Line;

            otherwise
                Line((KEY_LENGTH+1):1:(KEY_LENGTH+2)) = '= ';
                Lines{Iline} = Line;
                if ~isempty(Value)
                    switch class(Value)
                        case 'logical'
                            % fixed value logical in char 30
                            if Value
                                Char = 'T';
                            else
                                Char = 'F';
                            end
                            Lines{Iline}(30) = Char;
                        case {'char'}
                            Lines{Iline} = stringValueLines(Line, Value, MAX_STRING_LENGTH);
                        case {'int8','int16','int32','int64','uint8','uint16','uint32','uint64'}
                            % fixed value integer in chars 11 to 30
                            Lines{Iline}(11:30) = sprintf('%20d', Value);
                        case {'single','double'}
                            % search for integer values saves as real
                            if abs(Value - round(Value))<(10.*eps)
                                % assume value is an intefer
                                % fixed value integer in chars 11 to 30
                                Lines{Iline}(11:30) = sprintf('%20d', Value);
                            else
                                % fixed value read in chars 11 to 30
                                if abs(Value)>1e7 || abs(Value)<1e-4
                                    % use exponebts
                                    StrVal = sprintf('%16.13E',Value);
                                else
                                    %  
                                    StrVal = sprintf('%20.10f',Value);
                                end
                                Lines{Iline}(11:30) = sprintf('%20s',StrVal);
                            end
                    end
                end
        end
    end
    Lines = vertcat(Lines{:});

    % add the END keyword
    if Nlines>0 && strcmp(HeaderCell{Nlines,1}, 'END')
        % no need to add END keyword
    else
        Lines = [Lines; ['END', repmat(' ',[1 CHAR_PER_LINE-3])]];
    end

    % pad with blanks to whole blocks
    Nblocks   = ceil(size(Lines,1).*CHAR_PER_LINE./BYTE_PER_BLOCK);
    HeaderStr = repmat(' ',[1 Nblocks.*BYTE_PER_BLOCK]);
    Flat      = reshape(Lines.',1,[]);
    HeaderStr(1:numel(Flat)) = Flat;
end

%--------------------------------------------------------------------------
function Lines = stringValueLines(Line, Value, MaxLength)
    % Lines of a string value: 'text' from char 11, quotes doubled. A value
    % longer than MaxLength+1 characters is split into pieces of at most
    % MaxLength characters ending with '&', continued on CONTINUE lines
    % (HEASARC long-string convention); a doubled quote is never split.
    Esc = strrep(Value, '''', '''''');
    if numel(Esc) <= MaxLength+1
        Line(11:(12+numel(Esc))) = ['''' Esc ''''];
        Lines = Line;
    else
        % escaped length up to each original character
        CumLen = cumsum(1 + (Value==''''));
        Lines  = Line;
        First  = 1;
        Iseg   = 0;
        while First <= numel(Value)
            Iseg = Iseg + 1;
            Base = 0;
            if First > 1
                Base = CumLen(First-1);
            end
            Last = find(CumLen - Base <= MaxLength, 1, 'last');
            Seg  = strrep(Value(First:Last), '''', '''''');
            if Last < numel(Value)
                Seg = [Seg '&']; %#ok<AGROW>
            end
            if Iseg > 1
                Lines(Iseg,:) = ['CONTINUE', repmat(' ',[1 size(Lines,2)-8])];
            end
            Lines(Iseg,11:(12+numel(Seg))) = ['''' Seg ''''];
            First = Last + 1;
        end
    end
end