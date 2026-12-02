function T = dropEmptyText(T)
    % Leave out the text columns that are empty in every row: the DB fills them
    % with the column default (''), and the ClickHouse mex cannot insert a column
    % of only empty char cells (it takes it for an array column)
    % Input  : - Structure of column arrays (pipeline.last.insertDB.util.headers2columns).
    % Output : - The same structure without the all-empty text columns.
    % Author : A.M. Krassilchtchikov (2026 Oct)
    % Example: DB.insert(TableName, pipeline.last.insertDB.util.dropEmptyText(T), Schema);
    F = fieldnames(T);
    for I = 1:numel(F)
        if iscell(T.(F{I})) && all(cellfun(@isempty, T.(F{I})))
            T = rmfield(T, F{I});
        end
    end
end
