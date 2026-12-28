function [T, NotFound] = searchOnDemandImages(Par, DB, Args)
    % Find the LAST coadd images (visit crops) of an on-demand request in last1.image_visit
    %   Either by position: the crops that contain the position (or each
    %   of several positions), in the JD range if given; or by the list of
    %   image IDs of the request. The quality limits of the request apply
    %   in both cases.
    % Input  : - The request, as read by pipeline.last.queryDB.readOnDemandRequest:
    %            a structure with the fields RA, Dec, RangeJD, ImageIds and
    %            Constraints.
    %          - A client of the LAST database with a query method (see
    %            pipeline.last.queryDB.onDemandDB).
    %          * ...,key,val,...
    %            'SelectFields' - Columns of last1.image_visit to return.
    %                   Must include id_coadd and filename, and ra1..ra4,
    %                   dec1..dec4 for a search by position.
    %                   Default is the columns of searchVisitsByCoo.
    %            'RA', 'Dec' - Positions to search [deg], instead of the
    %                   request position (ignored with image IDs).
    %                   Default is [] (the request position).
    %            'TableName' - The table of the visit crops.
    %                   Default is "last1.image_visit".
    % Output : - A table of the crops found, a row per crop (unique by
    %            id_coadd): for several positions, the crops that contain
    %            at least one of them.
    %          - Column string array of the requested image IDs that were
    %            not found or did not pass the quality limits (empty for a
    %            search by position).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: Par = pipeline.last.queryDB.readOnDemandRequest(Req);
    %          [T, NotFound] = pipeline.last.queryDB.searchOnDemandImages(Par, DB);

    arguments
        Par struct
        DB
        Args.SelectFields string = strings(1,0);
        Args.RA                  = [];
        Args.Dec                 = [];
        Args.TableName string    = "last1.image_visit";
    end

    NotFound = strings(0,1);
    if ~isempty(Par.ImageIds)
        % by image ID: the IDs as exact unsigned integers, and the quality limits
        Ids   = arrayfun(@(S) sscanf(S, '%lu'), Par.ImageIds);
        Where = db.util.genInClause("id_coadd", Ids);
        if ~isempty(Par.Constraints)
            Where = Where + " AND " + string(db.Db.genWhereClause(Par.Constraints, 'AddWhere',false));
        end
        Fields = "*";
        if ~isempty(Args.SelectFields)
            Fields = Args.SelectFields;
        end
        T = DB.query(char(db.Db.genQuery(char(Args.TableName), Fields, char(Where))));
        % the IDs not found or rejected by the limits
        if isempty(T)
            NotFound = Par.ImageIds;
        else
            NotFound = Par.ImageIds(~ismember(Par.ImageIds, string(T.id_coadd)));
        end
    else
        % by position: the crops that contain it, in the JD range if any
        RA  = Par.RA;
        Dec = Par.Dec;
        if ~isempty(Args.RA)
            RA  = Args.RA;
            Dec = Args.Dec;
        end
        Search = {};
        if ~isempty(Args.SelectFields)
            Search = {'SelectFields',Args.SelectFields};
        end
        C = pipeline.last.queryDB.searchVisitsByCoo(RA, Dec, 'TableName',Args.TableName, ...
                'QueryMethod','radec', 'Constraints',Par.Constraints, 'RangeJD',Par.RangeJD, 'DB',DB, Search{:});
        % the crops found for any of the positions
        T = vertcat(C{:});
    end

    % one row per crop (a row ingested twice, or found for two positions)
    if ~isempty(T)
        [~, Iu] = unique(string(T.id_coadd), 'stable');
        T = T(Iu,:);
    end
end
