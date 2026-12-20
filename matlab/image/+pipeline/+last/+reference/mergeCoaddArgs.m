function ArgList = mergeCoaddArgs(ArgList, Key, Extra)
    % Append key/value pairs to the cell value of Key in a key/value list
    %   The pairs in Extra follow those of the last Key entry of ArgList, so
    %   they override the same keys there; if ArgList has no Key, the pair
    %   {Key, Extra} is added. Earlier Key entries are dropped, as procCoadd
    %   would take only the last one anyway.
    % Input  : - A 1-by-2N cell array of key/value pairs.
    %          - The key whose (cell) value is extended, e.g. 'coadd_WRobustArgs'.
    %          - A cell array of key/value pairs to append.
    % Output : - The updated key/value list.
    % Author : Dana Kovaleva (Nov 2026)
    % Example: L = pipeline.last.reference.mergeCoaddArgs({'coadd_WRobustArgs',{'Niter',2}}, 'coadd_WRobustArgs', {'ClearMaskBits',{'Negative'}})

    Ikey = find(cellfun(@(x) (ischar(x) || isstring(x)) && strcmpi(x, Key), ArgList(1:2:end)))*2 - 1;
    if isempty(Ikey)
        Val = {};
    else
        Val = ArgList{Ikey(end)+1};
        ArgList([Ikey, Ikey+1]) = [];
    end
    ArgList = [ArgList, {Key, [Val(:).', Extra(:).']}];
end
