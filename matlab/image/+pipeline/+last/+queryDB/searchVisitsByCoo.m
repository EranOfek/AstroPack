function [T, DB] = searchVisitsByCoo(RA, Dec, Args)
    % Search LAST visits by coordinates
    %   see also: pipeline.last.queryDB.searchVisits
    % Input  : - Either:
    %            J2000 RA [deg|rad|sexagesimal string]
    %            or: Object name string (in this case Dec (2nd argument) must be
    %            empty.
    %            or: A cell array of {fieldid, camnum, cropid}
    %            where cropid can be a vector of several elements.
    %            or: a table which which will be returned as is.
    %          - J2000.0 Dec, or empty Default is [].
    %          * ...,key,val,... 
    %            'UseCorners' - Logical indicating if to select only
    %                   images that search coordinates fall within the 4 corners of the image.
    %                   Default is true.
    %            'HalfWidth' -The [RA, Dec] half width of the crop image
    %                   size. This is used in case images are searched by
    %                   coordinates. Default is [0.55 0.55]./1
    %            'MaxNim' - Maximum number of visits to search.
    %                   Default is 1e6.
    %            'SortBy' - if number of images found exceeds 'MaxNim',
    %                   then will sort them by this column and choose the
    %                   top MaxNim. Default is 'fwhm'.
    %            'InUnits' - Units of RA/Dec coordinates. Default is 'deg'.
    %            'Constraints' - A two column cell array of constraints to
    %                   apply to the image search (by coordinates or
    %                   fieldid).
    %                   Use {} or [] in order to apply no constraints.
    %                   "default" selects the defaults of 'TableName':
    %                   last.visit_images: {'fwhm',[1.0 4.0]; 'airmass',[1 1.5];
    %                   'ph_rms',[0 0.03]; 'limmag',[20 23]}.
    %                   last1.* (v1, FWHM in arcsec): {'fwhm',[0 8];
    %                   'airmass',[1 2]; 'ph_rms',[0 0.03]; 'limmag',[18.5 23]}.
    %                   Default is "default".
    %            'RangeJD' - [JDmin JDmax] constraint on the 'ColJD' column.
    %                   Default is [] (none).
    %            'TableName' - Visit table: "last.visit_images", or a v1
    %                   table of the last1 database, e.g. "last1.image_visit"
    %                   (one row per coadd crop). Default is "last.visit_images".
    %            'SelectFields' - Columns to select. If empty, the
    %                   defaults of 'TableName'. Default is [].
    %            'ColJD' - JD column used by 'RangeJD'. If empty,
    %                   'jd_start' for last.visit_images and 'midjd' for
    %                   last1.* (jd_start is NaN in many v1 rows). Default is [].
    %            'UniqueCol' - Keep only the first row of each value of this
    %                   column (removes rows ingested twice). If empty,
    %                   'filename' for last1.* and none for
    %                   last.visit_images. Default is [].
    %            'DB' - A db.Db object. If empty, will be created and
    %                   opened, and returned. Default is [].
    %
    %            See code, for additional (hidden) arguments.
    %
    % Output : - A cell array of tables of the selected images used for the coaddition.
    %            Cell element per coordinate search.
    %          - The db.Db object.
    % Author : Eran Ofek (2024 Dec) 
    % Example: T=pipeline.last.queryDB.searchVisitsByCoo(120.8,10.5);
    %          T=pipeline.last.queryDB.searchVisitsByCoo('M31')
    %          T=pipeline.last.queryDB.searchVisitsByCoo('M31',[],'Constraints',{'jd_start',[2451545 2461000]; 'fwhm',[1 4]})
    %          T=pipeline.last.queryDB.searchVisitsByCoo(271.876044,45.859052,'QueryMethod','radec','TableName',"last1.image_visit",'RangeJD',[2461192.5 2461222.5])
    %
    %          % Tests:
    %          RA = 40.5229121965; Dec = -16.9563601815;
    %          D=db.Db; D.useDB('last');
    %          TTT=D.query('SELECT * FROM visit_images');
    %          Flag = celestial.coo.findInBox(RA, Dec, [TTT.ra1, TTT.ra2, TTT.ra3, TTT.ra4], [TTT.dec1, TTT.dec2, TTT.dec3, TTT.dec4]);
    %          T=pipeline.last.queryDB.searchVisitsByCoo(RA,Dec);

    arguments
        RA                             % J2000 RA [deg|rad|sexagesimal|{FieldID#, CamNum, CropID}|table]
        Dec                    = [];

        Args.InitSearchRadius  = 2000;  % [arcsec]
        Args.NSide_Low         = 2.^8;
        Args.QueryMethod       = 'upix'; %'radec';
        Args.UseCorners        = true;

        Args.HalfWidth         = 2.*[0.55 0.55]./1;
        Args.MaxNim            = []; %1e7;  % maximum number of images to add
        Args.SortBy            = 'fwhm';

        Args.Constraints       = "default";
        Args.RangeJD           = [];
        Args.InUnits           = 'deg';
        Args.DB                = [];

        Args.Server            = @VO.name.server_simbad;

        Args.TableName         = "last.visit_images";

        Args.SelectFields      = [];   % [] - defaults of TableName
        Args.ColJD             = [];   % [] - defaults of TableName
        Args.UniqueCol         = [];   % [] - defaults of TableName

        Args.ColCornerRA       = ["ra1","ra2","ra3","ra4"];
        Args.ColCornerDec      = ["dec1","dec2","dec3","dec4"];

    end
    RAD = 180./pi;

    % table dependent defaults
    Def = tableDefaults(Args.TableName);
    if isempty(Args.SelectFields)
        Args.SelectFields = Def.SelectFields;
    end
    if (ischar(Args.Constraints) || isstring(Args.Constraints)) && strcmpi(Args.Constraints, "default")
        Args.Constraints = Def.Constraints;
    end
    if isempty(Args.ColJD)
        Args.ColJD = Def.ColJD;
    end
    if isempty(Args.UniqueCol)
        Args.UniqueCol = Def.UniqueCol;
    end

    % resove coordinates
    % Output is J2000.0 RA/Dec
    DB = Args.DB;
    Ncrop = 1;
    if istable(RA)
        % assume input is the output of query
        % will coadd all the images listed in table
        T{1} = RA;
        
    else
        % create table by query DB

        
        [RA, Dec] = celestial.convert.cooResolve(RA, Dec, 'InUnits',Args.InUnits, 'OutUnits','deg', 'Server',Args.Server);
        
    
        % make DB and connect
        if isempty(Args.DB)
            DB = db.Db;
            %DB
            DB.connect;
            DB.useDB('last');
        else
            DB = Args.DB;
        end

        if ~isempty(Args.RangeJD)
            Nc = size(Args.Constraints,1);
            Args.Constraints{Nc+1,1} = Args.ColJD;
            Args.Constraints{Nc+1,2} = [Args.RangeJD];
        end
        
    
        
    
        Args.HalfWidth = convert.angular(Args.InUnits, 'deg', Args.HalfWidth);
        
        Ncoo = numel(RA);
        T    = cell(Ncoo,1);
        for Icoo=1:1:Ncoo

            % query by coordinates
            
            switch Args.QueryMethod
                case 'radec'
                    %tic;
                    PosConst    = db.search.queryCooBoxConstraints(RA(Icoo), Dec(Icoo), 'HalfWidth',Args.HalfWidth, 'ColRA','ra', 'ColDec','dec');
                    Constraints = [PosConst; Args.Constraints];
                    QuerySQL    = db.Db.genQuery(Args.TableName, Args.SelectFields, Constraints, 'SortBy',Args.SortBy, 'Top',Args.MaxNim);
                    %toc
                    %error('Search by coordinates not supported yet');
                    %tic;
                    T{Icoo} = DB.query(QuerySQL);
                    %toc
    
                case 'upix'
    
                    %tic;
                    [WhereClause,HP] = db.search.queryConeSearch_Healpix(RA(Icoo), Dec(Icoo), Args.InitSearchRadius,'NSide',Args.NSide_Low, 'HP_ColName','upix_low');
                    AddWhere    = db.Db.genWhereClause(Args.Constraints,'AddWhere',false);
                    if strlength(strtrim(string(AddWhere)))>0
                        WhereClause = sprintf('%s AND %s', WhereClause, AddWhere);
                    end
                    QuerySQL    = db.Db.genQuery(Args.TableName, Args.SelectFields, WhereClause);
                    %toc
            
                    %tic;
                    T{Icoo} = DB.query(QuerySQL);
                    %toc
    
                otherwise
                    error('Unknown QueryMethod option');
            end
          
            % refine selection by exact corners
            if Args.UseCorners
                Ncand = size(T{Icoo},1);
                Flag  = false(Ncand,1);
                for Icand=1:1:Ncand
                    Corners = [T{Icoo}.(Args.ColCornerRA{1})(Icand), T{Icoo}.(Args.ColCornerDec{1})(Icand);...
                               T{Icoo}.(Args.ColCornerRA{2})(Icand), T{Icoo}.(Args.ColCornerDec{2})(Icand);...
                               T{Icoo}.(Args.ColCornerRA{3})(Icand), T{Icoo}.(Args.ColCornerDec{3})(Icand);...
                               T{Icoo}.(Args.ColCornerRA{4})(Icand), T{Icoo}.(Args.ColCornerDec{4})(Icand)];
                    Flag(Icand) = celestial.htm.in_polysphere([RA(Icoo), Dec(Icoo)]./RAD, Corners./RAD);
                    %Flag1(Icand) = celestial.coo.findInBox(RA(Icoo), Dec(Icoo), Corners(:,1).', Corners(:,2).', 'InUnits','deg');

                end
                
                T{Icoo} = T{Icoo}(Flag,:);

            end

            % remove rows ingested more than once
            if ~isempty(Args.UniqueCol) && ~isempty(T{Icoo})
                [~, Iu] = unique(T{Icoo}.(Args.UniqueCol), 'stable');
                T{Icoo} = T{Icoo}(Iu,:);
            end

        end
    end

    if isempty(Args.DB) && nargout<2 && ~istable(RA)
        % disconnect DB
        DB.disconnect;
    end

end

function Def = tableDefaults(TableName)
    % Default columns, constraints, JD column and unique column of a visit table
    % Input  : - Table name, e.g. "last.visit_images" or "last1.image_visit".
    % Output : - Structure with fields SelectFields, Constraints, ColJD, UniqueCol.
    % Author : A.M. Krassilchtchikov (Dec 2026)

    if startsWith(string(TableName), "last1.")
        % v1 visit tables (one row per coadd crop); FWHM in arcsec
        Def.SelectFields = ["filename", "id_coadd", "projname", "nodenumb", "mountnum", "camnum", "cropid", "version",...
                            "subdir", "diryear", "dirmon", "dirday", "fieldid", "counter", "filter",...
                            "ra", "dec", "m_ra", "m_dec", "airmass", "exptime", "jd_start", "midjd", "ncoadd",...
                            "meanbck", "medbck", "stdbck", "meanvar", "medvar", "backmag", "n_stars",...
                            "ast_nsrc", "ast_arms", "ast_errm", "fwhm",...
                            "ph_zp", "ph_col1", "ph_medc", "ph_rms", "ph_nsrc", "limmag", "pt_zp", "pt_rms",...
                            "ra1", "ra2", "ra3", "ra4", "dec1", "dec2", "dec3", "dec4",...
                            "upix_par", "upix_low", "upix_hig"];
        Def.Constraints  = {'fwhm',[0 8]; 'airmass',[1 2]; 'ph_rms',[0 0.03]; 'limmag',[18.5 23]};
        Def.ColJD        = 'midjd';
        Def.UniqueCol    = 'filename';
    else
        Def.SelectFields = ["id_visit", "ra", "dec", "m_ra", "m_dec", "airmass", "exptime", "jd_start", "midjd", "filter", "fieldid", "counter",...
                            "nodenumb", "mountnum", "camnum", "ccdid", "cropid", "subdir", "server",...
                            "cloud", "transper_z", "fwhm_dimm_z", "ast_nsrc", "ast_arms", "ast_errm",...
                            "meanbck", "medbck", "stdbck", "meanvar", "medvar", "fwhm", "med_a", "med_b", "med_th", "nsrc",...
                            "ph_zp", "ph_col1", "ph_medc", "ph_rms", "ph_nsrc", "limmag", "backmag", "ncoadd",...
                            "ra1", "ra2", "ra3", "ra4", "dec1", "dec2", "dec3", "dec4", "optics_cln",...
                            "upix_partition", "upix_low", "upix_high"];
        Def.Constraints  = {'fwhm',[1.0 4.0]; 'airmass',[1 1.5]; 'ph_rms',[0 0.03]; 'limmag',[20 23]};
        Def.ColJD        = 'jd_start';
        Def.UniqueCol    = [];
    end
end
