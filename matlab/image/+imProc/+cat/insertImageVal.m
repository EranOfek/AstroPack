function Obj = insertImageVal(Obj, ColNameX, ColNameY, varargin)
    % Insert Image values at specific positions into an AstroCatalog
    %   Given an AstroCatalog, insert the values of some images at the
    %   positions specified in the AstroCatalog as new columns in the
    %   AstroCatalog.
    % Input  : - An AstroCatalog object, or an AstroImage with a catalog.
    %          - X column name, or a cell dictionary of X column names,
    %            or a vector of X positions (used for all catalogs).
    %            If empty, then use default.
    %            Default is AstroCatalog.DefNamesX
    %          - Y column name, or a cell dictionary of Y column names,
    %            or a vector of Y positions (used for all catalogs).
    %            If empty, then use default.
    %            Default is AstroCatalog.DefNamesY
    %          * Triplets of AstroImage, DataProp, ColName
    %            AstroImage is an AstroImage object containing an image
    %            from which to extract value. If this is a multi-element
    %            object, then each element should corresponds to an
    %            AstroCatalog element (a single image is used for all).
    %            DataProp is the image property, e.g., 'Image', 'Back',
    %            'Var', 'Mask', 'Exp'.
    %            ColName is the name of the new column.
    %            Positions are rounded to the nearest pixel; positions
    %            outside the image get NaN.
    % Output : - An AstroCatalog or AstroImage with catalog, with the new
    %            columns with values at the X/Y positions.
    % Author : Eran Ofek (Nov 2021)
    % Example: AC = AstroCatalog({[10 20; 30.4 40.6; 500 5]}, 'ColNames',{'X','Y'});
    %          AI = AstroImage({reshape(1:100*80,100,80)});
    %          AC = imProc.cat.insertImageVal(AC, [], [], AI, 'Image', 'VAL')

    if isempty(ColNameX)
        ColNameX = AstroCatalog.DefNamesX;
    end
    if isempty(ColNameY)
        ColNameY = AstroCatalog.DefNamesY;
    end
    
    Nvarg = numel(varargin);
    if Nvarg==0 || mod(Nvarg,3)~=0
        error('insertImageVal: image arguments must be triplets of AstroImage, DataProp, ColName');
    end
    
    Pos = Inf;  % append new columns at the end
    
    Nobj = numel(Obj);
    for Iobj=1:1:Nobj
        if isa(Obj, 'AstroImage')
            Cat = Obj(Iobj).CatData;
        else
            Cat = Obj(Iobj);
        end
        
        if isnumeric(ColNameX) && isnumeric(ColNameY)
            % X and Y already provided
            DataX = ColNameX(:);
            DataY = ColNameY(:);
        else
            % get X and Y from column names
            [DataX, DataY] = getXY(Cat, 'ColX',ColNameX, 'ColY',ColNameY);
            if isempty(DataX)
                error('insertImageVal: X/Y columns not found in catalog %d', Iobj);
            end
        end
        Nsrc = numel(DataX);
        if Nsrc~=size(Cat.Catalog,1)
            error('insertImageVal: %d X/Y positions, but catalog %d has %d rows', Nsrc, Iobj, size(Cat.Catalog,1));
        end
        
        for Iarg=1:3:Nvarg
            % Image = varargin{Iarg}
            % DataProp = varargin{Iarg+1}
            % ColName  = varargin{Iarg+2}
            Image = varargin{Iarg};
            Iim   = min(numel(Image), Iobj);
            % getImageVal rounds X/Y and returns NaN outside the image
            Val = getImageVal(Image(Iim), DataX, DataY, 'DataProp',varargin{Iarg+1}, 'ReturnNaN',true);
            if isscalar(Val)
                % scalar image property (e.g., a single background value)
                Val = repmat(Val, Nsrc, 1);
            end
            Cat = insertCol(Cat, Val(:), Pos, varargin{Iarg+2}, '');
        end
        if isa(Obj, 'AstroImage')
            Obj(Iobj).CatData = Cat;
        else
            Obj(Iobj) = Cat;
        end
    end
end
