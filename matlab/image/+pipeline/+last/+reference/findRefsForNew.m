function [RefMap, Info] = findRefsForNew(New, RefPath, Args)
    % Find the reference images of each New image: the nearest one, or all near enough.
    %   Two layouts of the reference images are supported:
    %   'field' - the references of each LAST field in RefPath/<FieldID>/,
    %       searched by a file name template made from the New file name
    %       (telescope, time and crop ID replaced by wild cards), as in
    %       pipeline.last.pipes.pipelineII. The centers (CRVAL) and the
    %       footprints of the references are read from the FITS headers
    %       only, not from the images.
    %   'grid' - the references of the LAST reference grid (see
    %       pipeline.last.reference.buildRefGrid) in RefPath/<REFID>/. The
    %       grid cells that overlap the New footprint are found in the grid
    %       table, and only their directories are listed; no FITS file is
    %       read. Grid cells without a reference file are counted in Info.
    %   The distance between the New and each reference is the distance
    %   between their centers (the New WCS CRVAL, and the reference CRVAL
    %   or grid cell center). The overlap is the fraction of the New
    %   footprint covered by the reference footprint, computed in the
    %   gnomonic projection about the New center.
    %   The function only reports: it reads no images, and the choice of
    %   what to do with a New without a reference is left to the caller.
    %   The 'field' search is moved from pipeline.last.pipes.pipelineII (section 4).
    % Input  : - An AstroImage object (array) of New images, with their
    %            file names (ImageData.FileName) and WCS.
    %          - The directory of the reference images (with one
    %            sub-directory per field or per grid cell).
    %          * ...,key,val,...
    %            'Layout' - 'field' | 'grid' (see above). Default is 'field'.
    %            'Mode' - 'nearest' - the reference with the nearest center.
    %                   'all' - all the references found, the nearest first.
    %                   Default is 'nearest'.
    %            'MaximumCenterOffset' - The maximum distance between the
    %                   New and Ref centers [deg]. Default is 0.86.
    %            'MinOverlapFrac' - With 'grid', only references with an
    %                   overlap fraction above this are used. Not used with
    %                   'field' (as in pipelineII). Default is 0.
    %            'SameTelOnly' - With 'field', a logical indicating if to
    %                   use only references of the same telescope (mount and
    %                   camera). If false, any LAST.01.*.0* telescope.
    %                   Not used with 'grid'. Default is false.
    %            'RefTable' - With 'grid', the grid table (with the columns
    %                   REFID, RA, Dec, RA1..RA4, Dec1..Dec4 [deg] and use).
    %                   If empty, read from 'RefTableName'. Default is [].
    %            'RefTableName' - Default is 'LAST_RefIm_Grid_v3.mat'.
    %            'GridFileTemplate' - With 'grid', the template of the
    %                   reference image files in each grid cell directory.
    %                   Default is '*_sci_*_Image_1.fits'.
    % Output : - RefMap: a table with one row per (New, Ref) pair found:
    %            .iNew - Index of the New image.
    %            .RefFile - Full name of the Ref Image file.
    %            .RefLevel - Level of the Ref file name ("ref" or "coadd").
    %            .RefIsBackgroundSubtracted - true if RefLevel is "ref".
    %            .CenterDist - Distance between the centers [deg].
    %            .OverlapFrac - Fraction of the New footprint covered by
    %                   the Ref footprint.
    %            .RefID - The grid cell (REFID) with 'grid', NaN with 'field'.
    %          - Info: a structure of arrays, one element per New image:
    %            .NRefsInField - Number of reference files found for the
    %                   field ('field'), or for the overlapping grid cells
    %                   ('grid').
    %            .NCellsNoFile - Number of overlapping grid cells without a
    %                   reference file ('grid'; 0 with 'field').
    %            .MinCenterDist - Distance to the nearest reference [deg].
    %            .NRefs - Number of rows of RefMap for this New.
    %            .Msg - A string message.
    % Author : Dana Kovaleva (Nov 2026)
    % Example: [RefMap, Info] = pipeline.last.reference.findRefsForNew(New, '/mnt/euclid/last/data/references/v4');
    %          [RefMap, Info] = pipeline.last.reference.findRefsForNew(New, '/Data/refs_pII/out', 'Layout','grid', 'Mode','all');

    arguments
        New AstroImage
        RefPath
        Args.Layout                   = 'field';
        Args.Mode                     = 'nearest';
        Args.MaximumCenterOffset      = 0.86;
        Args.MinOverlapFrac           = 0;
        Args.SameTelOnly logical      = false;
        Args.RefTable                 = [];
        Args.RefTableName             = 'LAST_RefIm_Grid_v3.mat';
        Args.GridFileTemplate         = '*_sci_*_Image_1.fits';
    end

    Nnew = numel(New);
    Info.NRefsInField  = zeros(size(New));
    Info.NCellsNoFile  = zeros(size(New));
    Info.MinCenterDist = nan(size(New));
    Info.NRefs         = zeros(size(New));
    Info.Msg           = strings(size(New));

    % The candidate references of each New: Cand(Inew) has the fields
    % File, Level, Coo (centers [deg]), Corners (cell of 4x2 [deg]), RefID
    switch lower(Args.Layout)
        case 'field'
            [Cand, Info] = candidatesField(New, RefPath, Args.SameTelOnly, Info);
        case 'grid'
            [Cand, Info] = candidatesGrid(New, RefPath, Args, Info);
        otherwise
            error('findRefsForNew:UnknownLayout', 'Unknown Layout %s', Args.Layout);
    end

    % Choose the references of each New
    Cols = cell(Nnew, 7);
    for Inew=1:1:Nnew
        Cols(Inew,:) = {zeros(0,1), strings(0,1), strings(0,1), false(0,1), zeros(0,1), zeros(0,1), zeros(0,1)};
        Info.NRefsInField(Inew) = numel(Cand(Inew).File);
        if Info.NRefsInField(Inew)==0
            if Info.Msg(Inew)==""
                Info.Msg(Inew) = "No reference images found";
            end
        elseif isempty(New(Inew).WCS) || isempty(New(Inew).WCS.CRVAL)
            Info.Msg(Inew) = "New image has no WCS";
        else
            NewRADec = New(Inew).WCS.CRVAL;
            Dist = rad2deg(celestial.coo.sphere_dist(Cand(Inew).Coo(:,1), Cand(Inew).Coo(:,2), ...
                                                     NewRADec(1), NewRADec(2), 'deg'));
            Info.MinCenterDist(Inew) = min(Dist);
            Overlap = overlapFrac(newCorners(New(Inew)), Cand(Inew).Corners, NewRADec);
            Use = Dist <= Args.MaximumCenterOffset;
            if strcmpi(Args.Layout, 'grid')
                Use = Use & Overlap > Args.MinOverlapFrac;
            end
            switch lower(Args.Mode)
                case 'nearest'
                    DistUse = Dist;
                    DistUse(~Use) = NaN;
                    [~, Ind] = min(DistUse);
                    Ind = Ind(Use(Ind));
                case 'all'
                    [~, Ord] = sort(Dist);
                    Ind = Ord(Use(Ord));
                otherwise
                    error('findRefsForNew:UnknownMode', 'Unknown Mode %s', Args.Mode);
            end
            if isempty(Ind)
                Info.Msg(Inew) = "No reference within MaximumCenterOffset";
            end
            Ind = Ind(:);
            Cols(Inew,:) = {repmat(Inew, numel(Ind), 1), Cand(Inew).File(Ind), Cand(Inew).Level(Ind), ...
                            Cand(Inew).Level(Ind)=="ref", Dist(Ind), Overlap(Ind), Cand(Inew).RefID(Ind)};
            Info.NRefs(Inew) = numel(Ind);
        end
    end

    RefMap = table(vertcat(Cols{:,1}), vertcat(Cols{:,2}), vertcat(Cols{:,3}), vertcat(Cols{:,4}), ...
                   vertcat(Cols{:,5}), vertcat(Cols{:,6}), vertcat(Cols{:,7}), ...
                   'VariableNames', {'iNew','RefFile','RefLevel','RefIsBackgroundSubtracted','CenterDist','OverlapFrac','RefID'});
end


function [Cand, Info] = candidatesField(New, RefPath, SameTelOnly, Info)
    % The references of the LAST field of each New, as in pipelineII
    Nnew = numel(New);
    Template = strings(size(New));
    for Inew=1:1:Nnew
        if isempty(New(Inew).ImageData.FileName)
            Info.Msg(Inew) = "New image has no file name";
        else
            Template(Inew) = refTemplate(New(Inew).ImageData.FileName, RefPath, SameTelOnly);
        end
    end

    % List the references and read their centers and footprints, once per template
    [UTemplate, ~, ITemplate] = unique(Template);
    UCand = repmat(emptyCand(), numel(UTemplate), 1);
    for Itemp=1:1:numel(UTemplate)
        if UTemplate(Itemp)~=""
            [FNrefs, DirSt] = AstroFileName.dir(char(UTemplate(Itemp)));
            if FNrefs.nFiles>0
                UCand(Itemp).File  = string(fullfile({DirSt.folder}, {DirSt.name}))';
                UCand(Itemp).Level = string(FNrefs.Level(:));
                Nref = numel(UCand(Itemp).File);
                UCand(Itemp).Coo     = nan(Nref,2);
                UCand(Itemp).Corners = cell(Nref,1);
                UCand(Itemp).RefID   = nan(Nref,1);
                for Iref=1:1:Nref
                    Head = AstroHeader(char(UCand(Itemp).File(Iref)), 1);
                    UCand(Itemp).Coo(Iref,:) = [Head.getVal('CRVAL1'), Head.getVal('CRVAL2')];
                    UCand(Itemp).Corners{Iref} = headerCorners(Head);
                end
            end
        end
    end
    Cand = UCand(ITemplate);
end


function [Cand, Info] = candidatesGrid(New, RefPath, Args, Info)
    % The references of the grid cells that overlap each New
    if isempty(Args.RefTable)
        RefTbl = io.files.load2(Args.RefTableName);
        if isstruct(RefTbl) && isfield(RefTbl, 'LAST_RefIm_Grid')
            RefTbl = RefTbl.LAST_RefIm_Grid;   % a file saved by buildRefGrid holds the sub-image grid too
        end
    else
        RefTbl = Args.RefTable;
    end
    if ismember('use', RefTbl.Properties.VariableNames)
        RefTbl = RefTbl(RefTbl.use,:);
    end

    Nnew = numel(New);
    Cand = repmat(emptyCand(), Nnew, 1);
    for Inew=1:1:Nnew
        if isempty(New(Inew).WCS) || isempty(New(Inew).WCS.CRVAL)
            Info.Msg(Inew) = "New image has no WCS";
        else
            NewRADec = New(Inew).WCS.CRVAL;
            Dist = rad2deg(celestial.coo.sphere_dist(RefTbl.RA, RefTbl.Dec, NewRADec(1), NewRADec(2), 'deg'));
            ICell = find(Dist <= Args.MaximumCenterOffset);
            CellCorners = cell(numel(ICell),1);
            for Icell=1:1:numel(ICell)
                R = RefTbl(ICell(Icell),:);
                CellCorners{Icell} = [R.RA1, R.Dec1; R.RA2, R.Dec2; R.RA3, R.Dec3; R.RA4, R.Dec4];
            end
            Overlap = overlapFrac(newCorners(New(Inew)), CellCorners, NewRADec);
            ICell = ICell(Overlap > Args.MinOverlapFrac);

            % list the reference files of the overlapping cells
            Files = cell(numel(ICell),1);
            Level = cell(numel(ICell),1);
            for Icell=1:1:numel(ICell)
                [FNrefs, DirSt] = AstroFileName.dir(fullfile(RefPath, sprintf('%d', RefTbl.REFID(ICell(Icell))), Args.GridFileTemplate));
                Files{Icell} = strings(0,1);
                Level{Icell} = strings(0,1);
                if FNrefs.nFiles>0
                    Files{Icell} = string(fullfile({DirSt.folder}, {DirSt.name}))';
                    Level{Icell} = string(FNrefs.Level(:));
                end
            end
            NFiles = cellfun(@numel, Files);
            Info.NCellsNoFile(Inew) = sum(NFiles==0);
            IRow = repelem(ICell(:), NFiles(:));
            Cand(Inew).File    = vertcat(strings(0,1), Files{:});
            Cand(Inew).Level   = vertcat(strings(0,1), Level{:});
            Cand(Inew).Coo     = [RefTbl.RA(IRow), RefTbl.Dec(IRow)];
            Cand(Inew).RefID   = RefTbl.REFID(IRow);
            Cand(Inew).Corners = cell(numel(IRow),1);
            for Irow=1:1:numel(IRow)
                R = RefTbl(IRow(Irow),:);
                Cand(Inew).Corners{Irow} = [R.RA1, R.Dec1; R.RA2, R.Dec2; R.RA3, R.Dec3; R.RA4, R.Dec4];
            end
        end
    end
end


function C = emptyCand()
    % An empty candidate list
    C.File    = strings(0,1);
    C.Level   = strings(0,1);
    C.Coo     = zeros(0,2);
    C.Corners = cell(0,1);
    C.RefID   = zeros(0,1);
end


function Corners = newCorners(Obj)
    % The 4 corners [RA, Dec] (deg) of an AstroImage, from its WCS
    [Ny, Nx] = Obj.sizeImage;
    [RA, Dec] = Obj.WCS.xy2sky([0.5; Nx+0.5; Nx+0.5; 0.5], [0.5; 0.5; Ny+0.5; Ny+0.5], 'OutUnits','deg');
    Corners = [RA(:), Dec(:)];
end


function Corners = headerCorners(Head)
    % The 4 corners [RA, Dec] (deg) of an image, from the WCS in its header
    W  = AstroWCS.header2wcs(Head);
    Nx = Head.getVal('NAXIS1');
    Ny = Head.getVal('NAXIS2');
    [RA, Dec] = W.xy2sky([0.5; Nx+0.5; Nx+0.5; 0.5], [0.5; 0.5; Ny+0.5; Ny+0.5], 'OutUnits','deg');
    Corners = [RA(:), Dec(:)];
end


function Frac = overlapFrac(NewCorners, RefCorners, CenterRADec)
    % The fraction of the New footprint covered by each Ref footprint,
    % in the gnomonic projection about CenterRADec (deg)
    Center = deg2rad(CenterRADec(:)');
    [X, Y] = celestial.proj.pr_gnomonic(deg2rad(NewCorners(:,1)), deg2rad(NewCorners(:,2)), 1, Center);
    PNew = polyshape(X, Y, 'Simplify', false);
    PNew = convhull(PNew);
    ANew = area(PNew);
    Frac = zeros(numel(RefCorners),1);
    for Iref=1:1:numel(RefCorners)
        [X, Y] = celestial.proj.pr_gnomonic(deg2rad(RefCorners{Iref}(:,1)), deg2rad(RefCorners{Iref}(:,2)), 1, Center);
        if all(isfinite([X(:); Y(:)]))
            PRef = convhull(polyshape(X, Y, 'Simplify', false));
            Frac(Iref) = area(intersect(PNew, PRef))./ANew;
        end
    end
end


function Template = refTemplate(NewFileName, RefPath, SameTelOnly)
    % The file name template of the reference images of a New image, as in pipelineII.
    % The FileType is reduced to its first extension ("fits.fz" -> "fits"),
    % as FileNames parsed it (issue #1315).
    FNref = AstroFileName.parseString2AstroFileName(NewFileName);
    FNref.FileType = extractBefore(FNref.FileType + ".", ".");

    % Telescope as a wild card if references of other telescopes are allowed
    if ~SameTelOnly
        FNref.ProjName = replaceBetween(FNref.ProjName(1),"LAST.01.",".0","*");
    end

    % Wild card time and crop ID
    FNref.Time   = "*.*.*";
    FNref.CropID = "*";

    % Only the LAST field ID; the dot extension of an Object name is removed
    FieldID = split(FNref.FieldID(1),'.');
    FieldID = char(FieldID(1));

    FNref.FieldID = FieldID;
    Template = string(fullfile(RefPath, FieldID, char(FNref.genFile)));
    Template = replace(Template,'_coadd_','_*_');
end
