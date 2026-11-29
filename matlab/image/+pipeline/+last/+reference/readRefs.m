function [Ref, RefMap, Info] = readRefs(RefMap, Args)
    % Read the reference images of a RefMap, each one once, and check their products.
    %   Each reference file in RefMap is read once into an AstroImage, with
    %   its products, so that one reference can serve several New images.
    %   A column iRef is added to RefMap: the index of the row's reference
    %   in the output AstroImage array.
    %   For each reference, Info reports if the image, PSF, Mask and the
    %   zero point keyword are present; a missing image, PSF or Mask gives
    %   a warning (as in pipelineII), the zero point is only reported.
    %   The function only reports: nothing is removed, and the choice of
    %   what to do with an incomplete reference is left to the caller
    %   (pipelineII skips a pair if the PSF or Mask is missing).
    %   Note that the output images are handle objects: a reference used by
    %   several New images must be copied before it is changed for one pair.
    %   Moved from pipeline.last.pipes.pipelineII (section 4).
    % Input  : - A RefMap table, as returned by
    %            pipeline.last.reference.findRefsForNew, with the column
    %            RefFile (full file names).
    %          * ...,key,val,...
    %            'AddProduct' - A cell array of the products to read with
    %                   the image, passed to AstroImage.readFileNamesObj.
    %                   Default is {'Mask','Cat','PSF'}.
    %            'KeyZP' - Zero point keyword to check (present and finite).
    %                   Default is 'PT_ZP'.
    %            'Warn' - A logical indicating if to give a warning for a
    %                   missing image, PSF or Mask. Default is true.
    % Output : - An AstroImage object array of the references, one element
    %            per unique RefFile.
    %          - The RefMap table with an added column iRef.
    %          - Info: a structure of arrays, one element per reference:
    %            .RefFile - Full name of the Ref Image file.
    %            .HasImage - true if the image is not empty.
    %            .HasPSF - true if the PSF is not empty.
    %            .HasMask - true if the Mask is not empty.
    %            .HasZP - true if the 'KeyZP' keyword is present and finite.
    %            .RefIsBackgroundSubtracted - true if the file level is "ref".
    %            .Msg - A string message.
    % Author : Dana Kovaleva (Nov 2026)
    % Example: RefMap = pipeline.last.reference.findRefsForNew(New, RefPath);
    %          [Ref, RefMap, Info] = pipeline.last.reference.readRefs(RefMap);

    arguments
        RefMap table
        Args.AddProduct cell   = {'Mask','Cat','PSF'};
        Args.KeyZP             = 'PT_ZP';
        Args.Warn logical      = true;
    end

    [URefFile, IU, IRef] = unique(RefMap.RefFile, 'stable');
    RefMap.iRef = IRef(:);
    Nref = numel(URefFile);

    Info.RefFile  = URefFile(:);
    Info.HasImage = false(Nref,1);
    Info.HasPSF   = false(Nref,1);
    Info.HasMask  = false(Nref,1);
    Info.HasZP    = false(Nref,1);
    Info.RefIsBackgroundSubtracted = RefMap.RefIsBackgroundSubtracted(IU);
    Info.RefIsBackgroundSubtracted = Info.RefIsBackgroundSubtracted(:);
    Info.Msg      = strings(Nref,1);

    if Nref==0
        Ref = AstroImage;
    else
        for Iref=Nref:-1:1
            % read as pipelineII does: an AstroFileName object with the path
            % of the file (issue #1315)
            [RefDir, ~, ~] = fileparts(char(URefFile(Iref)));
            FNref = AstroFileName.parseString2AstroFileName(URefFile(Iref));
            Ref(Iref,1) = AstroImage.readFileNamesObj(FNref, 'Path', RefDir, 'AddProduct', Args.AddProduct);

            Info.HasImage(Iref) = ~isempty(Ref(Iref).Image);
            Info.HasPSF(Iref)   = ~isempty(Ref(Iref).PSF);
            Info.HasMask(Iref)  = ~isempty(Ref(Iref).Mask);
            if Ref(Iref).HeaderData.isKeyExist(Args.KeyZP)
                ZP = Ref(Iref).HeaderData.getVal(Args.KeyZP);
                Info.HasZP(Iref) = isnumeric(ZP) && isscalar(ZP) && isfinite(ZP);
            end

            Missing = ["Image","PSF","Mask",string(Args.KeyZP)];
            Missing = Missing(~[Info.HasImage(Iref), Info.HasPSF(Iref), Info.HasMask(Iref), Info.HasZP(Iref)]);
            if ~isempty(Missing)
                Info.Msg(Iref) = "Missing: " + join(Missing, ", ");
                if Args.Warn && ~all([Info.HasImage(Iref), Info.HasPSF(Iref), Info.HasMask(Iref)])
                    warning('readRefs:MissingProduct', 'Reference %s: %s', URefFile(Iref), Info.Msg(Iref));
                end
            end
        end
    end
end
