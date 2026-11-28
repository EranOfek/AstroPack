function [RefMap, Info] = findRefsForNew(New, RefPath, Args)
    % Find the reference images of each New image: the nearest one, or all near enough.
    %   For each New image, the reference images of its LAST field are
    %   searched in RefPath/<FieldID>/ by a file name template made from the
    %   New file name (telescope, time and crop ID replaced by wild cards).
    %   The distance between the New and each reference is the distance
    %   between their WCS CRVAL; the CRVAL of the references is read from
    %   the FITS headers only, not from the images.
    %   The function only reports: it reads no images, and the choice of
    %   what to do with a New without a reference is left to the caller.
    %   Moved from pipeline.last.pipes.pipelineII (section 4).
    % Input  : - An AstroImage object (array) of New images, with their
    %            file names (ImageData.FileName) and WCS.
    %          - The directory of the reference images (with one
    %            sub-directory per field).
    %          * ...,key,val,...
    %            'Mode' - 'nearest' - the reference with the nearest center.
    %                   'all' - all the references within
    %                   'MaximumCenterOffset', the nearest first.
    %                   Default is 'nearest'.
    %            'MaximumCenterOffset' - The maximum distance between the
    %                   New and Ref centers [deg]. Default is 0.86.
    %            'SameTelOnly' - A logical indicating if to use only
    %                   references of the same telescope (mount and camera).
    %                   If false, any LAST.01.*.0* telescope.
    %                   Default is false.
    % Output : - RefMap: a table with one row per (New, Ref) pair found:
    %            .iNew - Index of the New image.
    %            .RefFile - Full name of the Ref Image file.
    %            .RefLevel - Level of the Ref file name ("ref" or "coadd").
    %            .RefIsBackgroundSubtracted - true if RefLevel is "ref".
    %            .CenterDist - Distance between the centers [deg].
    %          - Info: a structure of arrays, one element per New image:
    %            .NRefsInField - Number of reference files found for the field.
    %            .MinCenterDist - Distance to the nearest reference [deg].
    %            .NRefs - Number of rows of RefMap for this New.
    %            .Msg - A string message.
    % Author : Dana Kovaleva (Nov 2026)
    % Example: [RefMap, Info] = pipeline.last.reference.findRefsForNew(New, '/mnt/euclid/last/data/references/v4');

    arguments
        New AstroImage
        RefPath
        Args.Mode                     = 'nearest';
        Args.MaximumCenterOffset      = 0.86;
        Args.SameTelOnly logical      = false;
    end

    Nnew = numel(New);
    Info.NRefsInField  = zeros(size(New));
    Info.MinCenterDist = nan(size(New));
    Info.NRefs         = zeros(size(New));
    Info.Msg           = strings(size(New));

    % The reference file template of each New
    Template = strings(size(New));
    for Inew=1:1:Nnew
        if isempty(New(Inew).ImageData.FileName)
            Info.Msg(Inew) = "New image has no file name";
        else
            Template(Inew) = refTemplate(New(Inew).ImageData.FileName, RefPath, Args.SameTelOnly);
        end
    end

    % List the references and read their centers, once per template
    [UTemplate, ~, ITemplate] = unique(Template);
    RefFiles = cell(numel(UTemplate),1);
    RefLevel = cell(numel(UTemplate),1);
    RefCoo   = cell(numel(UTemplate),1);
    for Itemp=1:1:numel(UTemplate)
        RefFiles{Itemp} = strings(0,1);
        RefLevel{Itemp} = strings(0,1);
        RefCoo{Itemp}   = zeros(0,2);
        if UTemplate(Itemp)~=""
            [FNrefs, DirSt] = AstroFileName.dir(char(UTemplate(Itemp)));
            if FNrefs.nFiles>0
                RefFiles{Itemp} = string(fullfile({DirSt.folder}, {DirSt.name}))';
                RefLevel{Itemp} = string(FNrefs.Level(:));
                Nref = numel(RefFiles{Itemp});
                RefCoo{Itemp} = nan(Nref,2);
                for Iref=1:1:Nref
                    Head = AstroHeader(char(RefFiles{Itemp}(Iref)), 1);
                    RefCoo{Itemp}(Iref,:) = [Head.getVal('CRVAL1'), Head.getVal('CRVAL2')];
                end
            end
        end
    end

    % Choose the references of each New
    Cols = cell(Nnew, 5);
    for Inew=1:1:Nnew
        Cols(Inew,:) = {zeros(0,1), strings(0,1), strings(0,1), false(0,1), zeros(0,1)};
        Itemp = ITemplate(Inew);
        Info.NRefsInField(Inew) = numel(RefFiles{Itemp});
        if Info.NRefsInField(Inew)==0
            if Info.Msg(Inew)==""
                Info.Msg(Inew) = "No reference images found";
            end
        elseif isempty(New(Inew).WCS) || isempty(New(Inew).WCS.CRVAL)
            Info.Msg(Inew) = "New image has no WCS";
        else
            NewRADec = New(Inew).WCS.CRVAL;
            Dist = rad2deg(celestial.coo.sphere_dist(RefCoo{Itemp}(:,1), RefCoo{Itemp}(:,2), ...
                                                     NewRADec(1), NewRADec(2), 'deg'));
            Info.MinCenterDist(Inew) = min(Dist);
            switch lower(Args.Mode)
                case 'nearest'
                    [~, Ind] = min(Dist);
                    Ind = Ind(Dist(Ind) <= Args.MaximumCenterOffset);
                case 'all'
                    [~, Ord] = sort(Dist);
                    Ind = Ord(Dist(Ord) <= Args.MaximumCenterOffset);
                otherwise
                    error('findRefsForNew:UnknownMode', 'Unknown Mode %s', Args.Mode);
            end
            if isempty(Ind)
                Info.Msg(Inew) = "No reference within MaximumCenterOffset";
            end
            Ind = Ind(:);
            Cols(Inew,:) = {repmat(Inew, numel(Ind), 1), RefFiles{Itemp}(Ind), RefLevel{Itemp}(Ind), ...
                            RefLevel{Itemp}(Ind)=="ref", Dist(Ind)};
            Info.NRefs(Inew) = numel(Ind);
        end
    end

    RefMap = table(vertcat(Cols{:,1}), vertcat(Cols{:,2}), vertcat(Cols{:,3}), vertcat(Cols{:,4}), vertcat(Cols{:,5}), ...
                   'VariableNames', {'iNew','RefFile','RefLevel','RefIsBackgroundSubtracted','CenterDist'});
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
