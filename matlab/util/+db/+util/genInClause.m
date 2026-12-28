function Clause = genInClause(Columns, Values)
    % Generate an SQL IN condition: a column in a list of values, or a tuple of columns in a list of tuples
    %   For a WHERE clause, e.g., to select rows by a list of IDs, or by
    %   the keys of a list of visits. Text values are quoted (a ' inside
    %   is doubled); numeric values are written exactly (integers with
    %   %d, so that UInt64 IDs keep all their digits).
    % Input  : - Column name (a string), or a string array of column
    %            names for a tuple condition.
    %          - The values. For one column: a numeric vector, or a
    %            string array (cellstr) of text values. For several
    %            columns: a table with these columns, a row per tuple.
    %            Large integer IDs must be of an integer class (e.g.,
    %            uint64), not double.
    %            Empty for no values: the condition is then '1=0' (no
    %            row matches).
    % Output : - The condition, a string, e.g. "id IN (1, 2)" or
    %            "(camnum, subdir) IN ((1, '000001v1'), (2, '000002v1'))".
    % Author : Dana Kovaleva (Dec 2026)
    % Example: C = db.util.genInClause("id_coadd", uint64([2231576058288194049 2231576058288194050]))
    %          C = db.util.genInClause("subdir", ["000001v1","000002v1"])
    %          C = db.util.genInClause(["camnum","subdir"], table([1;2], ["000001v1";"000002v1"], 'VariableNames',{'camnum','subdir'}))

    arguments
        Columns string
        Values
    end

    % no values: a condition that no row matches
    if isempty(Values) || (istable(Values) && height(Values)==0)
        Clause = "1=0";
    elseif isscalar(Columns)
        % one column: a list of values
        Clause = Columns + " IN (" + strjoin(literals(Values), ", ") + ")";
    else
        % a tuple of columns: a list of tuples from the table rows
        if ~istable(Values) || ~all(ismember(Columns, string(Values.Properties.VariableNames)))
            error('db:util:genInClause:values', 'For several columns, the values must be a table with these columns');
        end
        Lit = strings(height(Values), numel(Columns));
        for I=1:1:numel(Columns)
            Lit(:,I) = literals(Values.(Columns(I)));
        end
        Tuples = "(" + join(Lit, ", ", 2) + ")";
        Clause = "(" + strjoin(Columns, ", ") + ") IN (" + strjoin(Tuples, ", ") + ")";
    end
end

%% Local functions

function Lit = literals(Values)
    % SQL literals of a vector of values, as a string column

    % text: quoted, with ' doubled
    if iscellstr(Values) || isstring(Values) || ischar(Values)
        Lit = "'" + replace(string(Values(:)), "'", "''") + "'";
    elseif isinteger(Values)
        % integer types: all the digits (string is exact also above 2^63, unlike %d)
        Lit = string(Values(:));
    elseif all(Values(:)==round(Values(:)) & abs(Values(:))<flintmax)
        % whole doubles: exact below 2^53
        Lit = compose("%d", Values(:));
    elseif isnumeric(Values)
        % other numbers: enough digits to be exact
        Lit = compose("%.17g", double(Values(:)));
    else
        error('db:util:genInClause:values', 'The values must be numeric or text');
    end
end
