function [Result, AstrometricCat, PhotCat] = stitchCrops(AI, Args)
    % Stitch together several crops originating from the same image
    %     Each crop contributes its unique part (ORIGUSEC). The pixels which are
    %     left empty, because the crop that would own them is not in the set, are
    %     filled from any other crop covering them (issue #1472). Every pixel has
    %     one owner, and a source belongs to the crop owning the pixel of its centroid.
    % Input  : - a stack of AstroImages (containing individual crops)
    %         * ...,key,val,...
    %         'UpdateWCS' - whether to build a WCS for the stitched image from the merged catalog
    %         'UpdateZP'  - whether to calculate a new photometric ZP for the stitched image
    %         'AstrometricCat' - an AstroCatalog to pass to astrometryRefine as CatName,
    %                    skipping the catsHTM query. If empty, the catalog is fetched.
    %                    Default is [].
    %         'PhotCat'   - an AstroCatalog to pass to photometricZP as CatName,
    %                    skipping the catsHTM query. If empty, the catalog is fetched.
    %                    Default is [].
    %         'PhotZPMethod' - method to determine the photometric ZP when UpdateZP is true:
    %                    'photometricZP' - call imProc.calib.photometricZP (default).
    %                    'header' - read KeyPH_ZP from input crop headers and take the mean.
    %         'KeyZP' - cell array of header keyword synonyms for the ZP.
    %                    With PhotZPMethod 'header' these are the keywords read from the
    %                    input crops. In both methods the resulting ZP is written back to
    %                    every keyword in the list, so that a consumer looking the ZP up
    %                    under any one of the synonyms finds it. Default is {'PH_ZP','PT_ZP'}.
    %         'BitDict'   - a BitDictionary to use for the mask bit operations, allowing the
    %                    caller to build it once and reuse it across many calls.
    %                    If empty, a default BitDictionary is built here. Default is [].
    %         'PSFMethod' - how to propagate the PSF of the crops to the stitched image:
    %                    'none'    - leave the PSF of the stitched image empty (default).
    %                    'central' - copy the PSF of the crop closest to the centre of the
    %                                stitched image (the whole AstroPSF object is copied).
    %                    'wmean'   - a weighted mean of the crop PSFs, each crop weighted
    %                                by the area it contributes to the stitched image.
    %                                Only the PSF stamp, its variance, Nstars and the
    %                                stamp grid are populated; the derived quantities
    %                                (FWHM, FluxContainmentRadius, SuppressRad, the
    %                                extended PSF) are left empty.
    %                    'wmeanclip' - as 'wmean', but without the crops whose PSF has too
    %                                much light at the edge of its stamp (issue #1514), as a
    %                                PSF built from false sources in the halo of a very
    %                                bright star. The crops are compared with each other,
    %                                so an epoch with a wide PSF in all the crops keeps
    %                                them all; the best crop is always kept. The pixels of
    %                                the crops left out stay in the stitched image.
    %                    Crops with an empty or non-finite PSF are ignored. If no crop
    %                    carries a usable PSF, the stitched PSF is left empty.
    %         'PSFMaxEdgeRatio' - for PSFMethod 'wmeanclip': a crop is left out if the fraction
    %                    of its PSF flux in the outer frame of the stamp is above this number
    %                    times the smallest one of the crops. Default is 2.
    %         'PSFMinEdgeFrac' - for PSFMethod 'wmeanclip': smaller edge fractions are taken as
    %                    this one, so that the noise in good PSFs is ignored. Default is 0.005.
    %         'PSFEdgeWidth' - width of the outer frame [pix]. Default is 3.
    %         'RecoverKeysFromProjName' - two-column cell array of the ID keys copied
    %                    from the first crop which, when NaN there (old headers lack
    %                    e.g. NODENUMB), are recovered from its project name keyword.
    %                    The second column is the index of the dot-separated part of the
    %                    project name (e.g., 'LAST.01.02.01'). Empty to disable.
    %                    Default is {'NODENUMB',2; 'MOUNTNUM',3; 'CAMNUM',4}.
    %         'KeyProjName' - header keyword holding the project name. Default is 'PROJNAME'.
    %         The quality of the astrometric fit (UpdateWCS) is judged per crop, over the area
    %         each crop contributes to the stitched image (issue #1432):
    %         'CropMaxMedianResid' - maximal median residual of the fitted stars in a crop [arcsec].
    %                    Default is 1.
    %         'CropMinNsrc' - minimal number of fitted stars in a crop. Default is 1.
    %         'MinNgood'  - minimal number of fitted stars in the whole image. Default is 20.
    %         'MaxErrorOnMean' - maximal error on the mean of the fit [arcsec]. Default is 0.05.
    %         'MinStarsForRegional' - with fewer fitted stars, only 'MinNgood' and
    %                    'MaxErrorOnMean' are checked. Default is 50.
    % Output : - a stitched AstroImage with a merged catalog and updated WCS
    %          - AstroCatalog used for astrometry ([] if UpdateWCS is false)
    %          - AstroCatalog used for photometry ([] if UpdateZP is false or PhotZPMethod is 'header')
    % Author : A.M. Krassilchtchikov (2026 Jan)
    % Example: [AIs, AstCat, PhCat] = imProc.stack.stitchCrops(AI,'UpdateWCS',true,'UpdateZP',true)
    %          [AIs] = imProc.stack.stitchCrops(AI,'UpdateZP',true,'PhotZPMethod','header')
    %          [AIs] = imProc.stack.stitchCrops(AI,'PSFMethod','wmean')
    %
    arguments
        AI
        Args.CCDSEC                  = 'CCDSEC';
        Args.ORIGUSEC                = 'ORIGUSEC';
        Args.ORIGSEC                 = 'ORIGSEC';
        Args.UpdateWCS               = false;
        Args.UpdateZP                = false;
        Args.AstrometricCat          = [];
        Args.PhotCat                 = [];
        Args.PhotZPMethod            = 'photometricZP';  % 'photometricZP'|'header'
        Args.KeyZP                   = {'PH_ZP','PT_ZP'};
        Args.BitDict                 = [];
        Args.PSFMethod               = 'none';  % 'none'|'central'|'wmean'|'wmeanclip'
        Args.PSFMaxEdgeRatio         = 2;       % 'wmeanclip' only (issue #1514)
        Args.PSFMinEdgeFrac          = 0.005;
        Args.PSFEdgeWidth            = 3;       % [pix]
        Args.RecoverKeysFromProjName = {'NODENUMB',2; 'MOUNTNUM',3; 'CAMNUM',4};
        Args.KeyProjName             = 'PROJNAME';

        Args.MatchMethod             = 'mex';  % 'mex'|'old'

        % quality of the astrometric fit, per crop (issue #1432)
        Args.CropMaxMedianResid      = 1;      % [arcsec]
        Args.CropMinNsrc             = 1;
        Args.MinNgood                = 20;
        Args.MaxErrorOnMean          = 0.05;   % [arcsec]
        Args.MinStarsForRegional     = 50;
    end

    if isempty(Args.BitDict)
        Args.BitDict = BitDictionary('BitMask.Image.Default');
    end

    AstrometricCat = [];
    PhotCat        = [];

    Ncrop = numel(AI);
    MCat  = repmat(AstroCatalog,1,Ncrop);
    Xmin  = zeros(Ncrop,1); Xmax  = zeros(Ncrop,1);
    Ymin  = zeros(Ncrop,1); Ymax  = zeros(Ncrop,1);
    CCDSEC= zeros(Ncrop,4);
    OrigU = zeros(Ncrop,4);
    % the area and the [Xmin Xmax Ymin Ymax] region each crop contributes to
    % the stitched image, in the pixel coordinates of the stitched image
    CropArea = zeros(Ncrop,1);
    CropReg  = zeros(Ncrop,4);
    % the crops which contribute catalog rows to the stitched image
    HasCat   = false(Ncrop,1);

    % read the sizes and locations, determine the overlaps
    for Icrop = 1:Ncrop
        CCDSEC(Icrop,:) = AI(Icrop).HeaderData.getVal(Args.CCDSEC,'ReadCCDSEC',true);
        OrigU(Icrop,:)  = AI(Icrop).HeaderData.getVal(Args.ORIGUSEC,'ReadCCDSEC',true);
        Orig            = AI(Icrop).HeaderData.getVal(Args.ORIGSEC,'ReadCCDSEC',true);
        [Xmin(Icrop), Xmax(Icrop), Ymin(Icrop), Ymax(Icrop)] = deal(Orig(1),Orig(2),Orig(3),Orig(4));
    end

    O = tools.math.geometry.overlapRectangles(Xmin, Xmax, Ymin, Ymax);

    % find the lower left corner of the stitch on the whole image
    X0 = min(Xmin);
    Y0 = min(Ymin);

    % find a major shift of pixel coordinates in the catalogs
    CatShiftX = Xmin-X0;
    CatShiftY = Ymin-Y0;

    % accumulate the stitched image/mask in plain arrays: a partial
    % assignment into an AstroImage/MaskImage Data property (which has a
    % custom setter) forces a full Ny-by-Nx copy on every crop, so we
    % accumulate locally and build the Result object once at the end
    Nx = max(Xmax)-X0+1;
    Ny = max(Ymax)-Y0+1;
    ImgAccum  = nan(Ny,Nx,'single');
    MaskAccum = zeros(Ny,Nx,'uint32');
    % the crop which owns each pixel of the stitched image, 0 if none. A NaN in
    % ImgAccum can not tell this: a crop may have NaN pixels of its own
    Owner     = zeros(Ny,Nx,'uint16');

    % fill the new image with chopped crops
    for Icrop = 1:Ncrop
        if O.hasLeft(Icrop)
            % crop column 1 holds original column Xmin, so the crop column
            % holding original column OrigU(1) is OrigU(1)-Xmin+1. Without the
            % +1 the crop contributed one extra column and was placed one pixel
            % too far right (issue #1236)
            XUmin = OrigU(Icrop,1)-Xmin(Icrop)+1;
            ImaShiftX = OrigU(Icrop,1)-X0;
        else
            XUmin = CCDSEC(Icrop,1);
            ImaShiftX = Xmin(Icrop)-X0 + XUmin-1;
        end
        if O.hasRight(Icrop)
            XUmax = CCDSEC(Icrop,2)-(Xmax(Icrop)-OrigU(Icrop,2));
        else
            XUmax = CCDSEC(Icrop,2);
        end
        if O.hasBottom(Icrop)
            % see the X case above (issue #1236)
            YUmin = OrigU(Icrop,3)-Ymin(Icrop)+1;
            ImaShiftY = OrigU(Icrop,3)-Y0;
        else
            YUmin = CCDSEC(Icrop,3);
            ImaShiftY = Ymin(Icrop)-Y0 + YUmin-1;
        end
        if O.hasTop(Icrop)
            YUmax = CCDSEC(Icrop,4)-(Ymax(Icrop)-OrigU(Icrop,4));
        else
            YUmax = CCDSEC(Icrop,4);
        end

        AIc = crop(AI(Icrop),[XUmin XUmax YUmin YUmax],'UpdateCat',false,'CreateNewObj',true);

        ImgAccum(ImaShiftY+1:ImaShiftY+YUmax-YUmin+1, ImaShiftX+1:ImaShiftX+XUmax-XUmin+1)  = AIc.ImageData.Data;
        MaskAccum(ImaShiftY+1:ImaShiftY+YUmax-YUmin+1, ImaShiftX+1:ImaShiftX+XUmax-XUmin+1) = AIc.MaskData.Data;
        Owner(ImaShiftY+1:ImaShiftY+YUmax-YUmin+1, ImaShiftX+1:ImaShiftX+XUmax-XUmin+1)     = Icrop;

        CropArea(Icrop)  = (XUmax-XUmin+1).*(YUmax-YUmin+1);
        CropReg(Icrop,:) = [ImaShiftX+1, ImaShiftX+XUmax-XUmin+1, ImaShiftY+1, ImaShiftY+YUmax-YUmin+1];
    end

    % A crop gives up its overlap band on a side touched by any other crop, even
    % by a diagonal one, so the band belongs to no crop if the direct neighbour is
    % not in the set. Fill such pixels from the crops covering them; the order
    % does not depend on the order of the input crops (issue #1472)
    [~, CropOrder] = sortrows([Ymin Xmin]);
    for Icrop = CropOrder.'
        IndY  = (Ymin(Icrop)-Y0+1):(Ymax(Icrop)-Y0+1);
        IndX  = (Xmin(Icrop)-X0+1):(Xmax(Icrop)-X0+1);
        Empty = Owner(IndY,IndX)==0;
        if any(Empty,'all')
            SubImg  = ImgAccum(IndY,IndX);
            SubMask = MaskAccum(IndY,IndX);
            SubOwn  = Owner(IndY,IndX);
            SubImg(Empty)  = AI(Icrop).ImageData.Data(Empty);
            SubMask(Empty) = AI(Icrop).MaskData.Data(Empty);
            SubOwn(Empty)  = Icrop;
            ImgAccum(IndY,IndX)  = SubImg;
            MaskAccum(IndY,IndX) = SubMask;
            Owner(IndY,IndX)     = SubOwn;
        end
    end

    % Select the catalog rows and shift their pixels. A source is owned if the
    % PIXEL containing its centroid is owned: pixels tile the image without gaps
    % and without duplicates, while a cut on the raw coordinate would lose a source
    % whose centroid falls between the last column one crop owns and the first
    % column of the next (issue #1236).
    % A crop without sources - a catalog with no rows, or with no columns at all
    % when its Cat product is missing - contributes its pixels but no catalog rows.
    % The pixel columns are therefore looked up in each crop, not in the first one
    % (issue #1279).
    for Icrop = 1:Ncrop
        HasCat(Icrop) = size(AI(Icrop).CatData.Catalog,1)>0;
        if HasCat(Icrop)
            Cat  = AI(Icrop).CatData.copy;
            IndX = Cat.colname2ind({'XPEAK','X1','X'});
            IndY = Cat.colname2ind({'YPEAK','Y1','Y'});
            if isnan(IndX(1)) || isnan(IndY(1))
                error('imProc:stack:stitchCrops:NoPixelColumns',...
                      'The catalog of crop %d has no XPEAK/YPEAK columns', Icrop);
            end
            % the pixel holding the centroid, in the stitched image. A NaN
            % coordinate fails the range test below
            PixX = floor(Cat.Catalog(:,IndX(1))+0.5) + CatShiftX(Icrop);
            PixY = floor(Cat.Catalog(:,IndY(1))+0.5) + CatShiftY(Icrop);
            FlagIn = PixX>=Xmin(Icrop)-X0+1 & PixX<=Xmax(Icrop)-X0+1 & ...
                     PixY>=Ymin(Icrop)-Y0+1 & PixY<=Ymax(Icrop)-Y0+1;
            FlagIn(FlagIn) = Owner(sub2ind([Ny Nx], PixY(FlagIn), PixX(FlagIn)))==Icrop;
            Cat.Catalog = Cat.Catalog(FlagIn,:);

            % the crop coordinates are still those of the uncropped crop, so the
            % shift into the stitched frame is just the crop's own origin offset
            % (issue #1106)
            MCat(Icrop) = imProc.cat.shiftXY(Cat, CatShiftX(Icrop), CatShiftY(Icrop));
        end
    end

    % assemble the stitched AstroImage from the accumulated arrays
    Result = AstroImage({ImgAccum},'Mask',{MaskAccum});

    % the crop NearEdge and Overlap flags are meaningless after stitching
    %AllPix = true(Ny,Nx);
    FFne = Result.MaskData.findBit('NearEdge');
    FFov = Result.MaskData.findBit('Overlap');
    Result.MaskData = Result.MaskData.maskSet({FFne,FFov}, {'NearEdge','Overlap'}, [0 0], 'DefBitDict',Args.BitDict);
    %Result.MaskData = Result.MaskData.maskSet(AllPix, 'NearEdge', 0);
    %Result.MaskData = Result.MaskData.maskSet(AllPix, 'Overlap',  0);

    % propagate the PSF of the crops
    if ~strcmpi(Args.PSFMethod,'none')
        Result.PSFData = stitchPSF(AI, CropArea, CropReg, [Nx Ny], Args.PSFMethod, Args);
    end

    % merge the catalogs of the crops which contribute sources (issue #1279)
    if any(HasCat)
        Result.CatData    = merge(MCat(HasCat));
        Result.CatData.JD = MCat(find(HasCat,1)).julday;
    else
        % no crop has a source: keep a zero-row catalog with the columns of
        % the first crop that has any
        Iref = find(arrayfun(@(X) ~isempty(X.CatData.ColNames), AI), 1);
        if isempty(Iref)
            Result.CatData = AstroCatalog;
        else
            Result.CatData = AI(Iref).CatData.copy;
            Result.CatData.Catalog = Result.CatData.Catalog([],:);
        end
    end

    % build WCS from the merged catalog
    if Args.UpdateWCS && ~any(HasCat)
        % there is nothing to fit: report it as a failed refinement, which
        % also skips the ZP below (issue #1279)
        Result.WCS.Success = false;
    elseif Args.UpdateWCS
        % a crop catalog may carry a source with a failed PSF fit (X=Y=NaN, hence
        % RA=Dec=NaN); a plain mean would then return a NaN centre and the
        % refinement below would produce a degenerate WCS (issue #1291)
        RA0  = mean(Result.CatData.getCol('RA'), 'omitnan');
        Dec0 = mean(Result.CatData.getCol('Dec'), 'omitnan');

        if isempty(Args.AstrometricCat)
            AstCatArg = {};
        else
            AstCatArg = {'CatName', Args.AstrometricCat};
        end
        [FitRes, Result.CatData, AstrometricCat] = imProc.astrometry.astrometryRefine(...
                                                        Result.CatData, 'RA',RA0, 'Dec',Dec0,...
                                                        'MatchMethod',Args.MatchMethod,...
                                                        AstCatArg{:});
        % When the refinement fails (e.g. too few reference sources) FitRes
        % carries an empty Tran/ResFit, and assigning those to the AstroWCS
        % errors. Keep the failure as a false Success instead of crashing.
        Result.WCS         = FitRes.WCS;
        if ~isempty(FitRes.Tran)
            Result.WCS.Tran2D = FitRes.Tran;
        end
        if ~isempty(FitRes.ResFit)
            Result.WCS.ResFit = FitRes.ResFit;
        end
        % FitRes.Success only means that enough sources were matched; the
        % quality of the fit itself must also hold, including for a degenerate
        % solution, e.g. CRVAL=NaN, CD=0 (issue #1291). It is not taken from
        % FitRes.WCS.Success: AstroWCS.populateSucess bins the bounding box of
        % the matched sources, so an L-shaped set of crops always has empty
        % bins in the missing corner and fails although the fit is good. The
        % same test is applied crop by crop instead, over the area each crop
        % contributes (issue #1432).
        if isempty(FitRes.Success) || ~FitRes.Success
            Result.WCS.Success = false;
        else
            Result.WCS.Success = cropFitSuccess(FitRes.WCS, CropReg, Args);
        end
        if Result.WCS.Success
            Result.propagateWCS('UpdateCat',false);
        end
    end

    % calculate a new photometric ZP
    % skip it if the astrometry failed - the ZP would be meaningless and
    % photometricZP would in any case refuse to work on an unsuccessful WCS
    if Args.UpdateZP && (~Args.UpdateWCS || Result.WCS.Success)
        switch lower(Args.PhotZPMethod)
            case 'photometriczp'
                if isempty(Args.PhotCat)
                    PhCatArg = {};
                else
                    PhCatArg = {'CatName', Args.PhotCat};
                end
                [Result, ZPfit, PhotCat] = imProc.calib.photometricZP(Result, PhCatArg{:});
                % photometricZP writes the ZP under its own keyword only.
                % Downstream consumers may look it up under a different
                % synonym, so take the fitted value and write all of them.
                MeanZP = [];
                if ~isempty(ZPfit) && isfield(ZPfit,'ZP') && ~isempty(ZPfit(1).ZP) && isfinite(ZPfit(1).ZP)
                    MeanZP = ZPfit(1).ZP;
                end
            case 'header'
                ZP_vals = NaN(Ncrop, 1);
                for Icrop = 1:Ncrop
                    ZP_vals(Icrop) = AI(Icrop).HeaderData.getVal(Args.KeyZP);
                end
                MeanZP = mean(ZP_vals, 'omitnan');
            otherwise
                error('Unknown PhotZPMethod: %s', Args.PhotZPMethod);
        end

        % write the ZP under every synonym in KeyZP
        if ~isempty(MeanZP) && isfinite(MeanZP)
            for Ikey=1:1:numel(Args.KeyZP)
                Result.HeaderData = replaceVal(Result.HeaderData, Args.KeyZP{Ikey}, MeanZP);
            end
        end
    end

    % add a mean JD (should be the same, but still):
    MeanJD = mean(julday(AI));
    Result.HeaderData = replaceVal(Result.HeaderData, 'MIDJD', MeanJD);

    % add a mean EXPTIME:
    MeanExp = mean([AI.getStructKey('EXPTIME').EXPTIME]);
    Result.HeaderData = replaceVal(Result.HeaderData, 'EXPTIME', MeanExp);

    % add some keywords from the first crop:
    Keys = {'NODENUMB','MOUNTNUM','CAMNUM','IMTYPE','NCOADD'};
    Vals = cellfun(@(k) AI(1).HeaderData.getVal(k), Keys, 'UniformOutput', false);

    % recover the ID keys missing in old headers (e.g., NODENUMB before
    % 2023 Jun) from the project name, e.g. 'LAST.01.02.01' (issue #1375)
    Nrec = size(Args.RecoverKeysFromProjName, 1);
    if Nrec > 0
        ProjParts = split(string(AI(1).HeaderData.getVal(Args.KeyProjName)), '.');
        for Irec = 1:Nrec
            Ikey    = find(strcmp(Keys, Args.RecoverKeysFromProjName{Irec,1}), 1);
            PartInd = Args.RecoverKeysFromProjName{Irec,2};
            if ~isempty(Ikey) && isnumeric(Vals{Ikey}) && isnan(Vals{Ikey})
                KeyVal = NaN;
                if PartInd <= numel(ProjParts)
                    KeyVal = str2double(ProjParts(PartInd));
                end
                if isnan(KeyVal)
                    warning('stitchCrops:recoverKey', ...
                            'Could not recover header key ''%s'' from %s', Keys{Ikey}, Args.KeyProjName);
                else
                    Vals{Ikey} = KeyVal;
                end
            end
        end
    end
    Result.HeaderData = replaceVal(Result.HeaderData, Keys, Vals);
end

function Success = cropFitSuccess(WCS, CropReg, Args)
    % Judge the astrometric fit of a stitched image crop by crop
    %     The thresholds are those of the regional test of
    %     AstroWCS.populateSucess as called by imProc.astrometry.fitWCS, but the
    %     regions are the areas the crops contribute to the stitched image
    %     instead of square bins of the bounding box (issue #1432).
    % Input  : - AstroWCS with the ResFit of the fit.
    %          - [Ncrop x 4] matrix of [Xmin Xmax Ymin Ymax] of the area each
    %            crop contributes, in pixels of the stitched image.
    %          - Args of stitchCrops (CropMaxMedianResid, CropMinNsrc, MinNgood,
    %            MaxErrorOnMean, MinStarsForRegional).
    % Output : - true if the fit is acceptable.
    ARCSEC_DEG = 3600;

    Success = false;
    RF      = WCS.ResFit;
    % a degenerate solution (issue #1291)
    if isempty(RF) || ~all(isfinite(WCS.CRVAL)) || ~all(isfinite(WCS.CD(:))) || det(WCS.CD) == 0
        return
    end
    Flag = RF.FlagSrc(:);
    if sum(Flag) < Args.MinNgood || isempty(RF.ErrorOnMean) || ~(RF.ErrorOnMean < Args.MaxErrorOnMean./ARCSEC_DEG)
        return
    end
    if sum(Flag) < Args.MinStarsForRegional
        % too few stars for a regional test
        Success = true;
        return
    end

    X     = RF.SrcX(Flag);
    Y     = RF.SrcY(Flag);
    Resid = RF.Resid(Flag).*ARCSEC_DEG;
    Ncrop = size(CropReg,1);
    CropOk = false(Ncrop,1);
    for Icrop = 1:Ncrop
        In = X >= CropReg(Icrop,1)-0.5 & X < CropReg(Icrop,2)+0.5 & ...
             Y >= CropReg(Icrop,3)-0.5 & Y < CropReg(Icrop,4)+0.5;
        CropOk(Icrop) = sum(In) >= Args.CropMinNsrc && median(Resid(In)) < Args.CropMaxMedianResid;
    end
    Success = all(CropOk);
end


function Result = stitchPSF(AI, CropArea, CropReg, StitchSize, Method, Args)
    % Build the PSF of a stitched image out of the PSFs of its crops
    % Input  : - the array of crop AstroImages.
    %          - a vector with the area each crop contributes to the stitch.
    %          - an [Ncrop, 4] matrix with the [Xmin Xmax Ymin Ymax] region each
    %            crop contributes, in the pixel coordinates of the stitched image.
    %          - the [Nx, Ny] size of the stitched image.
    %          - 'central' | 'wmean' | 'wmeanclip', see the PSFMethod argument of stitchCrops.
    %          - the arguments of stitchCrops (PSFMaxEdgeRatio, PSFMinEdgeFrac, PSFEdgeWidth).
    % Output : - an AstroPSF object (empty if no crop carries a usable PSF).
    % Author : A.M. Krassilchtchikov (Aug 2026)

    Result = AstroPSF;

    % use only the crops carrying a usable PSF
    Ncrop  = numel(AI);
    Good   = false(Ncrop,1);
    Nstars = NaN(Ncrop,1);
    for Icrop = 1:Ncrop
        Data = AI(Icrop).PSFData.DataPSF;
        % a non-positive stamp sum would turn the normalization into NaN/Inf
        Good(Icrop)   = ~isempty(Data) && all(isfinite(Data),'all') && all(sum(Data,[1 2])>0,'all');
        Nstars(Icrop) = AI(Icrop).PSFData.Nstars;
    end
    if ~any(Good)
        return
    end
    % leave out the crops with too much light at the edge of the PSF stamp (issue #1514)
    if strcmpi(Method,'wmeanclip')
        EdgeFrac = Inf(Ncrop,1);
        for Icrop = find(Good).'
            EdgeFrac(Icrop) = max(psfEdgeFrac(AI(Icrop).PSFData.DataPSF(:,:,1), Args.PSFEdgeWidth), Args.PSFMinEdgeFrac);
        end
        Good   = Good & EdgeFrac <= Args.PSFMaxEdgeRatio.*min(EdgeFrac);
        Method = 'wmean';
    end
    Ind = find(Good);

    % the crop closest to the centre of the stitched image: the distance to the
    % contributed region (0 when the centre falls inside it), with the distance
    % to the centre of the region as a tie breaker
    Xc      = (1+StitchSize(1))./2;
    Yc      = (1+StitchSize(2))./2;
    DistReg = hypot( max(0, max(CropReg(:,1)-Xc, Xc-CropReg(:,2))), ...
                     max(0, max(CropReg(:,3)-Yc, Yc-CropReg(:,4))) );
    DistCen = hypot( (CropReg(:,1)+CropReg(:,2))./2-Xc, (CropReg(:,3)+CropReg(:,4))./2-Yc );
    DistReg(~Good) = Inf;
    DistCen(~Good) = Inf;
    [~, Ord] = sortrows([DistReg, DistCen]);
    Icen     = Ord(1);
    Ref      = AI(Icen).PSFData;

    switch lower(Method)
        case 'central'
            % AstroPSF is a handle object, so copy it not to alias the input
            Result = Ref.copy;
        case 'wmean'
            % averaging is meaningful only for stamps sharing a common grid
            Ndim  = max(0, ndims(Ref.DataPSF)-2);
            Sizes = arrayfun(@(X) isequal(size(X.PSFData.DataPSF), size(Ref.DataPSF)), AI(Ind));
            Grids = arrayfun(@(X) isequal(X.PSFData.DimName(1:Ndim), Ref.DimName(1:Ndim)) && ...
                                  isequal(X.PSFData.DimVals(1:Ndim), Ref.DimVals(1:Ndim)), AI(Ind));
            if ~all(Sizes & Grids)
                warning('imProc:stack:stitchCrops:PSFGridMismatch',...
                        'The crop PSFs are not on a common grid, falling back to the PSF of the central crop');
                Result = Ref.copy;
            else
                Weights = CropArea(Ind);
                PsfCell = arrayfun(@(X) X.PSFData.DataPSF, AI(Ind), 'UniformOutput',false);
                Result.DataPSF = imUtil.psf.combinePSF(PsfCell(:).', 'Weights',Weights);

                % the variance refers to the 2D photometry stamp, i.e. to the
                % leading slice of the PSF data, so combine it against that one
                VarCell = arrayfun(@(X) X.PSFData.DataVar, AI(Ind), 'UniformOutput',false);
                SizeVar = size(Ref.DataVar);
                if ~isempty(Ref.DataVar) && all(cellfun(@(X) isequal(size(X), SizeVar), VarCell)) && ...
                        isequal(SizeVar, size(Ref.DataPSF,[1 2]))
                    Psf2D = cellfun(@(X) X(:,:,1), PsfCell, 'UniformOutput',false);
                    [~, Result.DataVar] = imUtil.psf.combinePSF(Psf2D(:).', 'Weights',Weights, 'Var',VarCell(:).');
                end

                if ~all(isnan(Nstars(Ind)))
                    Result.Nstars = sum(Nstars(Ind), 'omitnan');
                end
                Result.Scale        = Ref.Scale;
                Result.DimName      = Ref.DimName;
                Result.DimVals      = Ref.DimVals;
                Result.InterpMethod = Ref.InterpMethod;
            end
        otherwise
            error('Unknown PSFMethod: %s', Method);
    end
end


function Frac = psfEdgeFrac(Stamp, Width)
    % Fraction of the flux of a PSF stamp in its outer frame
    % Input  : - a 2D PSF stamp.
    %          - the width of the frame [pix].
    % Output : - the fraction of the flux.
    % Author : Dana Kovaleva (Dec 2026)

    Inner = Stamp(1+Width:end-Width, 1+Width:end-Width);
    Frac  = 1 - sum(Inner,'all')./sum(Stamp,'all');
end
