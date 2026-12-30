function [Result, Sources] = measureLabPSF(Image, Args)
    % measure PSF characteristics of an ULTRASAT detector image of a laboratory point source  
    %     to be used by ELOP for focusing tests
    % Input  : - Image matrix (counts, e-, or ADU: see 'IsADU') with 1 source [def. simulated with USim],
    %            or a cube of images (3rd dim) of the same source at different sub-pixel positions
    %          * ...,key,val,... 
    % Output : - Resulting structure. Widths "as imaged" include the integration over the pixel,
    %            "optical" ones are before it:
    %          .PSF  -- normalized PSF stamp
    %          .SNR  -- signal to noise ratio in an aperture of radius R50:
    %                   S / sqrt(S + pi*R50^2*V), S = PSFeff * source counts,
    %                   V = measured background variance per pixel (it includes the read noise)
    %          .R50, .R80 -- radii of 50% and 80% encircled energy [pix] around .X, .Y, as imaged,
    %                   100% being the light within CutRadius. The light is interpolated
    %                   between the pixels
    %          .R50opt, .R80opt -- optical R50 and R80 [pix], corrected for the pixel as for a Gaussian PSF
    %                   (NaN if the source is narrower than the pixel)
    %          .X, .Y -- source location on the matrix: the centroid of the light within CentRadius
    %                   or, if R50 is larger than CentRadius, within R50.
    %                   NB: R80 of a lopsided PSF depends on the choice of the center
    %          .FWHM -- FWHM [pix] as imaged: diameter of the circle with the area of the region above
    %                   the half maximum, smoothed over 0.3*R50 if R50 > 2.5 pix (the noise biases the maximum).
    %                   NB: up to 35% too high for the sharpest ULTRASAT PSFs, if measured from 1 image,
    %                   up to 12% from several sub-pixel positions. It does not describe
    %                   a narrow core on a broad halo (as in the visible at 6 deg): use R50, R80
    %          .FWHMopt, .FWHMmajor, .FWHMminor, .Angle -- optical FWHM [pix] of the best-fit elliptical
    %                   Gaussian integrated over the pixels: sqrt(major*minor), major and minor axes,
    %                   angle of the major axis [rad] from X to Y.
    %                   NB: an equivalent Gaussian, not the true optical FWHM: 1.4-3.6 times larger than
    %                   it at the best focus (more with a broad halo)
    %          .X2, .Y2, .XY -- second moments [pix^2] of this Gaussian
    %          If several sources are detected, the brightest one is measured, unless SrcXY is given.
    %          If there are several images or several rows in SrcXY, the PSF is reconstructed on a grid of
    %          0.5 pix from all of them, which removes most of the error due to the undersampling.
    %          At least 4 positions spread over the pixel (steps of 0.4-0.5 pix) are needed.
    %          Sources in the same image should be at least 2.5*R50 apart.
    %          Non-finite pixels (NaN, Inf) and the pixels of BadMask are ignored by the source search and
    %          excluded from the measurement: they add no light to R50, R80, FWHM, and are left out of the
    %          fit of the reconstructed PSF; a warning is given if any are within CutRadius of a measured source.
    %          Isolated hot pixels are searched for (see 'HotPixel') and reported, but not excluded: a warning
    %          is given if any are within CutRadius of a measured source. To exclude them, put them into BadMask.
    %          The search tells a hot pixel from a source only by the lack of light in the adjacent pixels:
    %          it may take a faint sharp source or a cosmic ray hit for a hot pixel, and it misses
    %          a hot pixel on the core of a source or in the light of a broad one.
    %          .HotPix -- [X Y counts] of the hot pixels found within CutRadius of the measured source(s)
    %          .R50err, .R80err, .FWHMerr -- 1-sigma uncertainties of R50, R80, FWHM due to the noise [pix].
    %                   One image: the scatter of the values measured after the noise (background and photon)
    %                   is drawn anew 'NumRedraw' times on the image. Repeated images ('Repeats'): the scatter
    %                   of the values of the single images, divided by sqrt of their number.
    %                   They do not include the error due to the undersampling (a few per cent for one
    %                   sub-pixel position). NaN for the PSF reconstructed from several positions.
    %                   NB: for a broad lopsided PSF (the visible band at 6 deg) the centroid has two
    %                   solutions, R80 differs by 3% between them, and the uncertainties do not show it.
    %                   For a faint source (S/N below 40) they are up to 1.7 times too large.
    %          Repeated images ('Repeats', true): the images of the cube are exposures of the same source
    %          at the SAME position. Their sum is measured as one image (.SNR is that of the sum);
    %          .Single holds the results of each image. A hot pixel found in more than half of the images
    %          (at least 3 are needed) is taken as confirmed: it is excluded from the measurement, with
    %          a warning, and listed in
    %          .HotConfirmed -- [X Y counts Nimages] (mean counts; the number of images it was found in),
    %          while .HotPix then lists the hot pixels of the single images (e.g. cosmic rays; not excluded).
    %          NB: the source does not move between the repeats, so a faint sharp source next to
    %          the measured one is confirmed in the same way as a hot pixel.
    %          The widths are those of the reconstructed PSF, .X, .Y, .SNR are vectors, and in addition:
    %          .PSFfine, .FineStep -- the reconstructed PSF (as imaged, sum 1) and its step [pix]
    %          .Single -- structure array with the results for each of the sources
    %          Several sources measured separately ('Combine', false, or 'SrcXY', 'all'; one image or 'Repeats'):
    %          the output is a structure array, one element per source, each as for one source, and in addition
    %          .Neighbour -- distance [pix] to the nearest other source (detected or listed); Inf if there is none.
    %          A source with a neighbour within CutRadius is measured as it is, with a warning: the light
    %          of the neighbour is counted, and R50, R80 are biased. Such sources (of the same size) are to be
    %          combined instead. With 'all' the sources are in the order of the detection (by Y), and
    %          one source is measured per group of detections
    %          found on the light of the same source (no dip below a half of the fainter one between them).
    %          Extended objects ('Extended', true; one image or 'Repeats'): the image holds extended objects
    %          (a reticle, polygons), and the sharpness of their straight edges is measured. The objects are
    %          searched for (connected regions above a half of their own level, of at least ExtMinArea pix),
    %          or their polygons are given in 'Polygons'. Each side of at least ExtMinEdge pix is fitted with
    %          a step blurred by a Gaussian. The output is a structure array, one element per object:
    %          .X, .Y, .Area, .Level -- center [pix], area [pix], level [counts/pix] (NaN for given polygons)
    %          .Vertices -- [X Y] of the polygon along the boundary of the object
    %          .Edges -- structure array, one element per measured side:
    %                   .Sigma, .SigmaErr -- width of the edge [pix]: the sigma of the Gaussian blur, as imaged
    %                   .W1090, .FWHM -- the 10-90% distance of the edge and the FWHM of its line spread
    %                            function: 2.563 and 2.355 x Sigma; .W1090bin -- the 10-90% distance of
    %                            the profile across the edge in bins of 0.25 pix (.Profile: [distance value])
    %                   .W1050, .W5090 -- the two parts of W1090bin, on the faint and on the bright side
    %                            of the edge; .Asymmetry -- (W5090 - W1050)/W1090bin: far from 0, the
    %                            PSF is lopsided across this side (see ExtMaxAsym)
    %                   .Contrast, .ContrastErr, .Base -- the step and the level outside it [counts/pix]
    %                   .Shift, .Rotation -- of the fitted edge against the side [pix, deg]
    %                   .Angle, .Tilt -- direction of the side, and its angle to the nearest pixel axis [deg]
    %                   .Aligned -- Tilt < ExtMinTilt: the profile across such a side is sampled in steps
    %                            of 1 pix, and a width below 1 pix is not reliable
    %                   .Length, .Npix, .Chi2, .XY -- length [pix], fitted pixels, chi2/dof, ends of the side
    %          .Sigma, .SigmaErr, .W1090, .FWHM -- weighted mean over the sides which are not aligned
    %                   (over all, if all are aligned); .Nedges -- the number of sides in the mean
    %          NB: an edge gives the width of the PSF across it only, as an equivalent Gaussian. A width above
    %          a third of ExtHalfWidth is too small (a warning is given): increase ExtHalfWidth.
    %          With 'SrcXY', 'all' the sources found away from the objects are measured as well:
    % Output : - (second) with 'Extended' and 'SrcXY', 'all': the sources, each measured separately
    % Author : A.M. Krassilchtchikov (2024 Dec) 
    % Example: Res = ultrasat.measureLabPSF('T',10000,'XY',[1000 2300],'Plot',true)
    %          Res = ultrasat.measureLabPSF('DataFile','SimImage_tileB.fits')
    %          Res = ultrasat.measureLabPSF('DataFile','SimImage_tileB_ADU.fits','IsADU',true) % the format and the gain from the file
    %          Res = ultrasat.measureLabPSF(ImageADU,'IsADU',true,'ADUFormat','camera')        % 14-bit words with the gain bit
    %          Res = ultrasat.measureLabPSF(ImageADU,'GainMask',GainMap,'ADUFormat','camera')  % ADU values and a gain map
    %          Res = ultrasat.measureLabPSF(Image,'SrcXY',[470 465])      % the source next to this position
    %          Res = ultrasat.measureLabPSF(cat(3,Im1,Im2,Im3,Im4))       % the PSF from 4 shifted images
    %          Res = ultrasat.measureLabPSF(Image,'SrcXY',[470 465; 479.2 465; 488.5 465; 497.9 465]) % from 4 sources
    %          Res = ultrasat.measureLabPSF(Cube10,'Repeats',true,'SrcXY',[470 465]) % 10 exposures at one position
    %          Res = ultrasat.measureLabPSF(Image,'SrcXY',[470 465; 499 465; 528 465],'Combine',false) % 3 sources, each separately
    %          Res = ultrasat.measureLabPSF(Image,'SrcXY','all')          % all the sources found in the image, each separately
    %          Obj = ultrasat.measureLabPSF(Image,'Extended',true)        % the edges of the extended objects found in the image
    %          Obj = ultrasat.measureLabPSF(Image,'Extended',true,'Polygons',{[X1 Y1; X2 Y2; X3 Y3]}) % of a given polygon
    %          [Obj, Src] = ultrasat.measureLabPSF(Image,'Extended',true,'SrcXY','all')  % the objects and the sources
    arguments
        Image          = 'sim';     
        Args.DataFile  = [];          % input data file(s) with image in counts (e-) or ADU
        Args.IsADU     = false;       % the input image is in ADU (with the gain bit, or GainMask / extension CHANNEL)
        Args.ADUFormat = '';          % 'camera' or 'decimal' (see ultrasat.ADU2e); if empty, it is taken from the
                                      % DataFile: its ADUFMT keyword, 'camera' for a file with the extension CHANNEL,
                                      % 'decimal' otherwise. Must be given for an ADU image given as a matrix
        Args.GainMask  = [];          % gain mask (1 = low gain): matrix or file name. If present, it is
                                      % presumed that the input image is in ADU
        Args.LowGain   = 0.074;       % low gain coefficient
        Args.HighGain  = 1.185;       % high gain coefficient
        Args.Bias      = [0 0];       % [high low] bias [ADU] subtracted from an ADU image (see ultrasat.ADU2e)
        Args.T         = 3000;        % BB spectrum temperature [K] of a simulated source
        Args.XY        = [2000 2000]; % pixel coordinates of a simulated source 
        Args.SrcXY     = [];          % approximate [X Y] of the source to be measured in the input image;
                                      % several rows: sources with the same PSF, or 1 row per image;
                                      % 'all': all the sources found in the image, each measured separately
        Args.Combine   = true;        % several rows of SrcXY: true - one PSF is reconstructed from all the sources;
                                      % false - each source is measured separately
        Args.CutRadius = 14;          % stamp half-size and the radius of 100% encircled energy [pix]
        Args.CentRadius = 4;          % radius of the light used for the source centroid [pix]; for a source
                                      % with a larger R50, the R50 is used instead
        Args.MinSN     = 20;          % minimal S/N of a detection
        Args.PSFeff    = 0.5;         % PSF efficiency at R50 (for SNR estimate)
        Args.PsfFunPar = {[0.1;0.7;3]}; % Gaussian sigmas [pix] of the detection templates; a source counts
                                      % as a star if a wider template fits better than the first one.
                                      % The ULTRASAT PSF is undersampled (sigma ~0.7 pix), so the
                                      % fwhm_fromMoments default [0.1 1.5 4] rejects it;
                                      % the widest template is for the defocused sources
        Args.BadMask   = [];          % mask of the bad pixels (non-zero = bad) to be excluded from the measurement:
                                      % a matrix of the image size (for all the images) or a cube; if empty, no mask
        Args.HotPixel  = true;        % search for isolated hot pixels and warn about them: a pixel is hot if it is
                                      % HotSigma above its 4 adjacent pixels, while each of them
                                      % has less than HotFrac of its counts (within the noise)
        Args.HotSigma  = 10;          % threshold of a hot pixel in the units of the noise (of the background and of the
                                      % light around the pixel); the Poisson noise of a low background gives
                                      % a 6-sigma pixel in every few cut-outs
        Args.HotFrac   = 0.1;         % maximal counts of the adjacent pixels relative to the hot pixel; next to the
                                      % peak of the sharpest ULTRASAT PSF the brightest adjacent pixel has above 0.25
        Args.Extended  = false;       % the image holds extended objects: the sharpness of their straight edges is measured
        Args.Polygons  = {};          % cell array of [X Y] vertices of the extended objects (approximate positions are
                                      % enough: each side is fitted with its own shift and rotation); if empty, the
                                      % objects are searched for
        Args.ExtMinArea = 30;         % minimal area of an extended object above a half of its level [pix]
        Args.ExtSigma  = 5;           % threshold of the search for the objects in the smoothed image [noise]
        Args.ExtMinEdge = 15;         % minimal length of a straight side to be measured [pix]
        Args.ExtHalfWidth = 8;        % the pixels within this distance of a side are fitted [pix]
        Args.ExtMargin = 4;           % the pixels within this distance of the ends of a side are left out [pix]
        Args.ExtMinTilt = 2;          % a side within this angle of a pixel axis is taken as aligned with the grid [deg]
        Args.ExtMaxAsym = 0.2;        % a side with |Asymmetry| above this is reported as lopsided
        Args.Repeats   = false;       % the images of the cube are repeated exposures at the same position
                                      % (false: the same source at different sub-pixel positions)
        Args.NumRedraw = 100;         % number of noise redraws for the uncertainties of one image; 0 - none
        Args.Plot      = false;
    end
    
    % read the image(s) from FITS files
    if ~isempty(Args.DataFile)
        AI = AstroImage(Args.DataFile);
        Image = cat(3, AI.Image);
        if Args.IsADU || ~isempty(Args.GainMask)
            [Args.ADUFormat, Args.GainMask] = readADUInfo(AI, Args);
        end
    end
    
    % simulate an image if no numeric matrix is input
    IsADU = Args.IsADU || ~isempty(Args.GainMask);
    if ~isnumeric(Image)
        if IsADU
            error('measureLabPSF: IsADU and GainMask require an input image, exiting..');
        end
        AI = ultrasat.usim('Cat',Args.XY,'Mag',16,'Exposure',[1 300],'SpecType','BB','Spec',Args.T,'OutType','AstroImage');
        Image = AI.Image;
    end

    % convert ADU into e-
    if IsADU
        GainMask = Args.GainMask;
        if ischar(GainMask) || isstring(GainMask)
            AM = AstroImage(char(GainMask));
            GainMask = AM.Image;
        end
        if ~isempty(GainMask) && size(GainMask,3)==1
            GainMask = repmat(GainMask, 1, 1, size(Image,3));   % one mask for all the images
        end
        [~, Image] = ultrasat.ADU2e(Image, 'Format',Args.ADUFormat, 'GainMask',GainMask, 'LowGain',Args.LowGain, 'HighGain',Args.HighGain, ...
                                   'Bias',Args.Bias);
    end

    % an integer image: the negative values would be lost at the background subtraction
    if isinteger(Image)
        Image = single(Image);
    end

    % list of the sources: image number and approximate position
    IsAll = ischar(Args.SrcXY) || isstring(Args.SrcXY);
    if IsAll
        if ~strcmpi(Args.SrcXY, 'all')
            error('measureLabPSF: SrcXY should be a matrix of positions or ''all'', exiting..');
        end
        Args.SrcXY = [];
    end
    Separate = IsAll || ~Args.Combine;
    Nimage = size(Image, 3);
    Nxy    = size(Args.SrcXY, 1);
    if Separate && Nimage > 1 && ~Args.Repeats
        error('measureLabPSF: the sources are measured separately in one image or in repeated images (Repeats), exiting..');
    end
    if Nimage==1 || Separate
        Nsrc   = max(Nxy, 1);
        ImInd  = ones(Nsrc, 1);
    elseif Nxy<=1 || Nxy==Nimage
        Nsrc   = Nimage;
        ImInd  = (1:Nsrc).';
    else
        error('measureLabPSF: SrcXY should have 1 row or as many rows as there are images, exiting..');
    end
    SrcXY = Args.SrcXY;
    if Nxy==1
        SrcXY = repmat(SrcXY, Nsrc, 1);
    end

    % background-subtracted images, crude background and its variance
    ImageBS = zeros(size(Image), 'like', Image);
    BackVar = zeros(Nimage, 1);
    for Iim = 1:Nimage
        Frame          = Image(:,:,Iim);
        ImageBS(:,:,Iim) = Frame - clippedMean(Frame);
        BackVar(Iim)   = tools.math.stat.rstd(Frame(:)).^2;
    end

    % search for the isolated hot pixels (they are only reported) and exclude the pixels of the bad pixel mask
    Hot = false(size(Image));
    if Args.HotPixel
        for Iim = 1:Nimage
            Hot(:,:,Iim) = findHotPixels(ImageBS(:,:,Iim), BackVar(Iim), Args.HotSigma, Args.HotFrac);
        end
    end
    if ~isempty(Args.BadMask)
        BadMask = Args.BadMask ~= 0;
        if size(BadMask,1)~=size(Image,1) || size(BadMask,2)~=size(Image,2) || ~any(size(BadMask,3)==[1 Nimage])
            error('measureLabPSF: BadMask should have the size of the image (1 plane or 1 per image), exiting..');
        end
        BadMask = repmat(BadMask, 1, 1, Nimage./size(BadMask,3));
        Hot     = Hot & ~BadMask;
        Image(BadMask)   = NaN;
        ImageBS(BadMask) = NaN;
    end
    % repeated images: a hot pixel found in most of them is confirmed and excluded
    IsRepeats = Args.Repeats && Nimage > 1;
    if IsRepeats && Nxy > 1 && ~Separate
        error('measureLabPSF: with Repeats give one row of SrcXY, or measure the sources separately (Combine = false), exiting..');
    end
    HotConf = zeros(0, 4);
    if IsRepeats && Args.HotPixel && Nimage >= 3
        NumFlag   = sum(Hot, 3);
        Confirmed = NumFlag > Nimage./2;
        [ConfY, ConfX] = find(Confirmed);
        MeanBS    = mean(ImageBS, 3, 'omitnan');
        HotConf   = [ConfX, ConfY, double(MeanBS(Confirmed)), NumFlag(Confirmed)];
        Confirmed = repmat(Confirmed, 1, 1, Nimage);
        Hot       = Hot & ~Confirmed;
        Image(Confirmed)   = NaN;
        ImageBS(Confirmed) = NaN;
    end
    % the list of the hot pixels which are not excluded
    HotValue = double(ImageBS(Hot));
    [HotY, HotX, HotIm] = ind2sub(size(Hot), find(Hot));
    % repeated images: their sum is measured as one image
    if IsRepeats
        Rep     = struct('ImageBS',ImageBS, 'BackVar',BackVar);
        Image   = Nimage.*mean(Image, 3, 'omitnan');
        ImageBS = Nimage.*mean(ImageBS, 3, 'omitnan');
        BackVar = tools.math.stat.rstd(double(ImageBS(isfinite(ImageBS)))).^2;
        HotIm(:) = 1;
        Nimage  = 1;
        if ~Separate
            Nsrc    = 1;
            ImInd   = 1;
            if ~isempty(SrcXY)
                SrcXY = SrcXY(1,:);
            end
        end
    end

    % extended objects: the sharpness of their straight edges
    Sources = [];
    if Args.Extended
        if Nimage > 1
            error('measureLabPSF: extended objects are measured in one image or in repeated images (Repeats), exiting..');
        end
        Objects = measureExtended(ImageBS, BackVar, Args);
        if ~IsAll
            Result = Objects;
            return
        end
    end

    % the detections of each image (found once, when first needed)
    Det = cell(Nimage, 1);
    if IsAll
        % one source per group of detections: the brightest detection of the group
        Det{1} = detectSources(Image, Args);
        Label  = groupDetections(Image, Det{1}, Args.CutRadius);
        [~, Order] = sort(Det{1}(:,3), 'descend');
        [~, First] = unique(Label(Order), 'stable');
        SrcXY  = Det{1}(sort(Order(First)), :);
        if Args.Extended
            % the detections on the extended objects are not sources
            SrcXY = SrcXY(~nearPolygons(SrcXY(:,1), SrcXY(:,2), {Objects.Vertices}, 3), :);
            if isempty(SrcXY)
                Result  = Objects;
                Sources = struct([]);
                return
            end
        end
        Nsrc   = size(SrcXY, 1);
        ImInd  = ones(Nsrc, 1);
    end
    SrcDet = zeros(Nsrc, 1);         % the detection each source is measured from (0 if none)

    % measure the sources one by one
    for Isrc = Nsrc:-1:1
        if isempty(SrcXY)
            XY = [];
        else
            XY = SrcXY(Isrc,:);
        end
        % the distance to the nearest other listed source of the same image
        Other = setdiff(find(ImInd==ImInd(Isrc)), Isrc);
        Space = Inf;
        if ~isempty(Other)
            Space = min(hypot(SrcXY(Other,1) - XY(1), SrcXY(Other,2) - XY(2)));
        end
        if isempty(Det{ImInd(Isrc)})
            Det{ImInd(Isrc)} = detectSources(Image(:,:,ImInd(Isrc)), Args);
        end
        [X, Y] = findSource(Det{ImInd(Isrc)}, XY, Space, Args);
        SrcDet(Isrc) = max([0; find(Det{ImInd(Isrc)}(:,1)==X & Det{ImInd(Isrc)}(:,2)==Y, 1)]);
        [Single(Isrc), CoreXY(Isrc,:)] = measureSingle(ImageBS(:,:,ImInd(Isrc)), BackVar(ImInd(Isrc)), X, Y, Args);
    end

    % several sources, each measured separately
    if Separate
        if ~IsAll
            Label  = groupDetections(Image, Det{1}, Args.CutRadius);
        end
        if ~IsRepeats
            Rep = [];
        end
        % the group of detections each source belongs to (0 if none)
        SrcLabel = zeros(numel(Single), 1);
        SrcLabel(SrcDet > 0) = Label(SrcDet(SrcDet > 0));
        if Args.Extended
            DetOK   = ~nearPolygons(Det{1}(:,1), Det{1}(:,2), {Objects.Vertices}, 3);
            Sources = measureSeparate(Single, Image, ImageBS, BackVar, Rep, Det{1}(DetOK,:), Label(DetOK), SrcLabel, HotConf, [HotX, HotY, HotValue], Args);
            Result  = Objects;
        else
            Result = measureSeparate(Single, Image, ImageBS, BackVar, Rep, Det{1}, Label, SrcLabel, HotConf, [HotX, HotY, HotValue], Args);
        end
        return
    end

    % combine them
    if Nsrc==1
        Result = rmfield(Single, 'EdgeFrac');
        EdgeFrac = Single.EdgeFrac;
    else
        [Result, EdgeFrac] = measureCombined(ImageBS, BackVar, ImInd, vertcat(Single.X), vertcat(Single.Y), CoreXY, Args);
        Result.Single      = rmfield(Single, 'EdgeFrac');
    end

    % the uncertainties due to the noise
    if IsRepeats
        [Err, Result.Single] = noiseErrors(ImageBS, BackVar, Result.X, Result.Y, Rep, Args);
    elseif Nsrc==1
        Err = noiseErrors(ImageBS, BackVar, Result.X, Result.Y, [], Args);
    else
        Err = NaN(1, 3);
    end
    Result.R50err  = Err(1);
    Result.R80err  = Err(2);
    Result.FWHMerr = Err(3);

    % the confirmed hot pixels near the measured source (excluded)
    ConfNear = hypot(HotConf(:,1) - Result.X(1), HotConf(:,2) - Result.Y(1)) <= Args.CutRadius;
    Result.HotConfirmed = HotConf(ConfNear,:);
    if any(ConfNear)
        warning('ultrasat:measureLabPSF:hotPixelConfirmed', ...
            '%d hot pixel(s) within %g pix of the source (the brightest of %.0f counts) are found in most of the repeated images and are excluded from the measurement, see .HotConfirmed', ...
            sum(ConfNear), Args.CutRadius, max(HotConf(ConfNear,3)));
    end
    % the hot pixels near the measured sources
    HotNear = false(numel(HotX), 1);
    HotDist = Inf(numel(HotX), 1);
    for Isrc = 1:Nsrc
        Dist    = hypot(HotX - Single(Isrc).X, HotY - Single(Isrc).Y);
        Dist(HotIm ~= ImInd(Isrc)) = Inf;
        HotDist = min(HotDist, Dist);
        HotNear = HotNear | Dist <= Args.CutRadius;
    end
    Result.HotPix = [HotX(HotNear), HotY(HotNear), HotValue(HotNear)];
    if any(HotNear)
        warning('ultrasat:measureLabPSF:hotPixelNearSource', ...
            '%d hot pixel(s) within %g pix of the source (nearest at %.1f pix, the brightest of %.0f counts) are not excluded: R50 and R80 may be biased, see .HotPix and BadMask', ...
            sum(HotNear), Args.CutRadius, min(HotDist), max(HotValue(HotNear)));
    end
    % warn about the excluded (non-finite, masked) pixels near the measured sources
    NumBad  = 0;
    MinDist = Inf;
    IsConf = false(size(Image,1), size(Image,2));
    IsConf(sub2ind(size(IsConf), HotConf(:,2), HotConf(:,1))) = true;   % reported above
    for Isrc = 1:Nsrc
        [BadY, BadX] = find(~isfinite(Image(:,:,ImInd(Isrc))) & ~IsConf);
        Dist    = hypot(BadX - Single(Isrc).X, BadY - Single(Isrc).Y);
        NumBad  = NumBad + sum(Dist <= Args.CutRadius);
        MinDist = min([MinDist; Dist]);
    end
    if NumBad > 0
        warning('ultrasat:measureLabPSF:nonFiniteNearSource', ...
            '%d non-finite or masked pixel(s) within %g pix of the source (nearest at %.1f pix) are excluded from the measurement: R50 and R80 may be biased', ...
            NumBad, Args.CutRadius, MinDist);
    end
    % warn if there is still light at the edge of the stamp
    if EdgeFrac > 0.03
        warning('ultrasat:measureLabPSF:lightAtEdge', ...
            '%.1f%% of the light is found at %.1f-%g pix from the source: increase CutRadius or check for neighbours', ...
            100.*EdgeFrac, 0.85.*Args.CutRadius, Args.CutRadius);
    end
    % plot the PSF image on a log scale
    if Args.Plot
        figure(10)
        imagesc(log10(abs(Result.PSF))); colorbar; title('lg(PSF)'); set(gca,'YDir','normal');
    end
end

function [X, Y] = sourceCentroid(Image, X, Y, Radius)
    % Iterative centroid of the light within a given radius of the source position
    % Input  : - background-subtracted image
    %          - initial X
    %          - initial Y
    %          - radius [pix]
    % Output : - X of the centroid (the initial value if it is not found)
    %          - Y of the centroid
    % Author : A.M. Krassilchtchikov (Nov 2026)
    MaxIter = 50;
    Tol     = 1e-4;
    [SizeY, SizeX] = size(Image);
    X0 = X;
    Y0 = Y;
    Iter = 0;
    Step = Inf;
    while Iter < MaxIter && Step > Tol
        Iter  = Iter + 1;
        VecX  = max(1, floor(X-Radius)):min(SizeX, ceil(X+Radius));
        VecY  = (max(1, floor(Y-Radius)):min(SizeY, ceil(Y+Radius))).';
        Light = double(Image(VecY, VecX)) .* ((VecX-X).^2 + (VecY-Y).^2 < Radius.^2);
        Light(isnan(Light)) = 0;
        Flux  = sum(Light, 'all');
        NewX  = sum(Light.*VecX, 'all')./Flux;
        NewY  = sum(Light.*VecY, 'all')./Flux;
        Step  = hypot(NewX-X, NewY-Y);
        X     = NewX;
        Y     = NewY;
        % no light, or the centroid has left the source
        if ~(Flux > 0) || hypot(X-X0, Y-Y0) > Radius
            X    = X0;
            Y    = Y0;
            Step = 0;
        end
    end
end

function Det = detectSources(Image, Args)
    % The sources detected in an image
    % Input  : - image
    %          - the arguments of measureLabPSF
    % Output : - [X Y Peak] of the detections, in the order of the detection (by Y)
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % non-finite pixels would spread through the filtering and hide every source
    Image(~isfinite(Image)) = median(Image(isfinite(Image)));
    [~,~,Info] = imUtil.psf.fwhm_fromMoments(Image, 'PsfFunPar', Args.PsfFunPar, 'MinSN', Args.MinSN);
    % keep the detections with positions inside the image
    [SizeY, SizeX] = size(Image);
    IndX   = round(Info.X1);
    IndY   = round(Info.Y1);
    IndIn  = find(IndX>=1 & IndX<=SizeX & IndY>=1 & IndY<=SizeY);
    if isempty(IndIn)
        error('measureLabPSF: no source found in the image, exiting..');
    end
    Peak = Image(sub2ind(size(Image), IndY(IndIn), IndX(IndIn)));
    Det  = double([Info.X1(IndIn), Info.Y1(IndIn), Peak]);
end

function [X, Y] = findSource(Det, SrcXY, Space, Args)
    % Choose a source among the detections of an image
    % Input  : - [X Y Peak] of the detections (see detectSources)
    %          - approximate [X Y] (if empty, the brightest source is taken)
    %          - distance to the nearest other listed source [pix] (Inf if there is none)
    %          - the arguments of measureLabPSF
    % Output : - X of the source
    %          - Y of the source
    % Author : A.M. Krassilchtchikov (Nov 2026)
    if isempty(SrcXY)
        % the brightest detection
        [~, Ib] = max(Det(:,3));
    else
        % the detection nearest to the given position
        [Dist, Ib] = min(hypot(Det(:,1) - SrcXY(1), Det(:,2) - SrcXY(2)));
        if Dist > Args.CutRadius
            error('measureLabPSF: no source found within %g pix of SrcXY, exiting..', Args.CutRadius);
        end
    end
    X = Det(Ib,1);
    Y = Det(Ib,2);
    % not detected, the nearest detection is a neighbour: start from the given position
    if ~isempty(SrcXY) && hypot(X-SrcXY(1), Y-SrcXY(2)) > 0.5.*Space
        X = SrcXY(1);
        Y = SrcXY(2);
    end
end

function Objects = measureExtended(ImageBS, BackVar, Args)
    % Sharpness of the straight edges of the extended objects of an image
    % Input  : - background-subtracted image
    %          - background variance
    %          - the arguments of measureLabPSF
    % Output : - structure array, one element per object (see measureLabPSF)
    % Author : A.M. Krassilchtchikov (Dec 2026)
    if isempty(Args.Polygons)
        Objects = findExtended(ImageBS, BackVar, Args);
    else
        Polygons = Args.Polygons;
        if ~iscell(Polygons)
            Polygons = {Polygons};
        end
        Objects = struct('Level',NaN, 'Area',NaN, 'X',NaN, 'Y',NaN, 'Vertices',reshape(Polygons, [], 1));
    end
    Nobj     = numel(Objects);
    Edges    = measureEdges(ImageBS, BackVar, {Objects.Vertices}, Args);
    Naligned = 0;
    Nnone    = 0;
    Nbroad   = 0;
    Nasym    = 0;
    for Iobj = 1:Nobj
        E = Edges{Iobj};
        Objects(Iobj).Edges = E;
        Good = false(1, numel(E));
        for Ie = 1:numel(E)
            Good(Ie) = isfinite(E(Ie).SigmaErr) && E(Ie).SigmaErr > 0;
        end
        Aligned = false(1, numel(E));
        if ~isempty(E)
            Aligned = [E.Aligned];
        end
        Use = Good & ~Aligned;
        if ~any(Use)
            Use = Good;
        end
        Naligned = Naligned + sum(Aligned);
        if ~isempty(E)
            Nbroad = Nbroad + sum([E.Sigma] > Args.ExtHalfWidth./3);
            Nasym  = Nasym + sum(abs([E.Asymmetry]) > Args.ExtMaxAsym & [E.SigmaErr] < 0.05.*[E.Sigma]);
        end
        Nnone    = Nnone + ~any(Use);
        if any(Use)
            W = 1./[E(Use).SigmaErr].^2;
            Objects(Iobj).Sigma    = sum(W.*[E(Use).Sigma])./sum(W);
            Objects(Iobj).SigmaErr = 1./sqrt(sum(W));
        else
            Objects(Iobj).Sigma    = NaN;
            Objects(Iobj).SigmaErr = NaN;
        end
        Objects(Iobj).W1090  = 2.5631.*Objects(Iobj).Sigma;
        Objects(Iobj).FWHM   = 2.3548.*Objects(Iobj).Sigma;
        Objects(Iobj).Nedges = sum(Use);
    end
    if Nobj==0
        Objects = struct('Level',{}, 'Area',{}, 'X',{}, 'Y',{}, 'Vertices',{}, 'Edges',{}, 'Sigma',{}, 'SigmaErr',{}, ...
                         'W1090',{}, 'FWHM',{}, 'Nedges',{});
        warning('ultrasat:measureLabPSF:noExtended', 'no extended object is found in the image');
    end
    if Nnone > 0
        warning('ultrasat:measureLabPSF:noStraightSide', ...
            '%d of the %d extended objects have no straight side of %g pix which can be measured', Nnone, Nobj, Args.ExtMinEdge);
    end
    if Nbroad > 0
        warning('ultrasat:measureLabPSF:broadEdge', ...
            '%d of the measured sides are broader than a third of ExtHalfWidth (%g pix): their widths are too small, increase ExtHalfWidth', ...
            Nbroad, Args.ExtHalfWidth);
    end
    if Nasym > 0
        warning('ultrasat:measureLabPSF:lopsidedEdge', ...
            '%d of the measured sides have a lopsided profile (|Asymmetry| > %g): the PSF is not symmetric across them, and Sigma is the width of an equivalent Gaussian', ...
            Nasym, Args.ExtMaxAsym);
    end
    if Naligned > 0
        warning('ultrasat:measureLabPSF:alignedSide', ...
            '%d of the measured sides are within %g deg of a pixel axis: the profile across such a side is sampled in steps of 1 pix, and a width below 1 pix is not reliable', ...
            Naligned, Args.ExtMinTilt);
    end
end

function Smooth = smoothImage(Image)
    % Image smoothed with a Gaussian of sigma 1 pix (7 x 7, zero outside the image)
    % Input  : - image
    % Output : - smoothed image
    % Author : A.M. Krassilchtchikov (Dec 2026)
    Kern   = exp(-0.5.*(-3:3).^2);
    Kern   = Kern./sum(Kern);
    Smooth = conv2(Kern, Kern, double(Image), 'same');
end

function Regions = labelRegions(Mask)
    % Connected regions (8 neighbours) of a mask
    % Input  : - logical mask
    % Output : - cell array with the [Y X] of the pixels of each region, in the order of the first pixel
    %            of each region (row by row)
    % Author : A.M. Krassilchtchikov (Dec 2026)
    [Ny, Nx] = size(Mask);
    Todo     = Mask;
    [SeedX, SeedY] = find(Mask.');
    Stack    = zeros(numel(SeedY), 2);
    List     = zeros(numel(SeedY), 2);
    Regions  = cell(0, 1);
    for Iseed = 1:numel(SeedY)
        if Todo(SeedY(Iseed), SeedX(Iseed))
            Todo(SeedY(Iseed), SeedX(Iseed)) = false;
            Stack(1,:) = [SeedY(Iseed), SeedX(Iseed)];
            Nstack = 1;
            Nlist  = 0;
            while Nstack > 0
                Y = Stack(Nstack,1);
                X = Stack(Nstack,2);
                Nstack = Nstack - 1;
                Nlist  = Nlist + 1;
                List(Nlist,:) = [Y, X];
                for YY = max(Y-1,1):min(Y+1,Ny)
                    for XX = max(X-1,1):min(X+1,Nx)
                        if Todo(YY,XX)
                            Todo(YY,XX) = false;
                            Nstack = Nstack + 1;
                            Stack(Nstack,:) = [YY, XX];
                        end
                    end
                end
            end
            Regions{end+1,1} = List(1:Nlist,:); %#ok<AGROW>
        end
    end
end

function Chain = traceContour(Pix)
    % Outer boundary of a connected region, as a closed chain of pixel centers (Moore tracing)
    % Input  : - [Y X] of the pixels of the region
    % Output : - [X Y] of the boundary pixels, in the order of the tracing
    % Author : A.M. Krassilchtchikov (Dec 2026)
    OffY  = min(Pix(:,1)) - 2;
    OffX  = min(Pix(:,2)) - 2;
    M     = false(max(Pix(:,1)) - OffY + 1, max(Pix(:,2)) - OffX + 1);
    M(sub2ind(size(M), Pix(:,1) - OffY, Pix(:,2) - OffX)) = true;
    First = sortrows(Pix, [1 2]);
    Start = First(1,:) - [OffY, OffX];
    Nb    = [0 -1; 1 -1; 1 0; 1 1; 0 1; -1 1; -1 0; -1 -1];     % [dY dX], around the pixel
    Chain = zeros(4.*numel(M), 2);
    Chain(1,:) = Start;
    Nchain = 1;
    Cur    = Start;
    Back   = 7;
    Go     = true;
    Iter   = 0;
    while Go && Iter < 4.*numel(M)
        Iter  = Iter + 1;
        Found = false;
        Inb   = 0;
        while ~Found && Inb < 8
            J    = mod(Back + 1 + Inb, 8);
            Next = Cur + Nb(J+1,:);
            Found = M(Next(1), Next(2));
            Inb  = Inb + 1;
        end
        if Found
            Back = mod(J + 4, 8);
            Cur  = Next;
        end
        Go = Found && ~(isequal(Cur, Start) && Nchain > 1);
        if Go
            Nchain = Nchain + 1;
            Chain(Nchain,:) = Cur;
        end
    end
    Chain = [Chain(1:Nchain,2) + OffX, Chain(1:Nchain,1) + OffY];
end

function Ind = simplifyChain(Pts, Tol)
    % Vertices of the polygon which follows a closed chain of points within a tolerance (Douglas-Peucker)
    % Input  : - [X Y] of the points of the chain
    %          - tolerance [pix]
    % Output : - indices of the vertices
    % Author : A.M. Krassilchtchikov (Dec 2026)
    N = size(Pts, 1);
    if N < 4
        Ind = (1:N).';
    else
        [~, B] = max(hypot(Pts(:,1) - Pts(1,1), Pts(:,2) - Pts(1,2)));
        Ind = [1, splitChain(1, B), B, splitChain(B, 1)].';
    end

    function Mid = splitChain(I, J)
        % the vertices between the points I and J of the chain (going forward, around the end)
        if J > I
            Idx = I+1:J-1;
        else
            Idx = [I+1:N, 1:J-1];
        end
        Mid = [];
        if ~isempty(Idx)
            P = Pts(I,:);
            Q = Pts(J,:);
            L = hypot(Q(1)-P(1), Q(2)-P(2));
            if L > 0
                D = abs((Pts(Idx,1)-P(1)).*(Q(2)-P(2)) - (Pts(Idx,2)-P(2)).*(Q(1)-P(1)))./L;
            else
                D = hypot(Pts(Idx,1)-P(1), Pts(Idx,2)-P(2));
            end
            [Dmax, K] = max(D);
            if Dmax > Tol
                Mid = [splitChain(I, Idx(K)), Idx(K), splitChain(Idx(K), J)];
            end
        end
    end
end

function Objects = findExtended(ImageBS, BackVar, Args)
    % Extended objects of an image: connected regions of the smoothed image above a half of their own level
    % (its 90th percentile), of at least ExtMinArea pixels
    % Input  : - background-subtracted image
    %          - background variance
    %          - the arguments of measureLabPSF
    % Output : - structure array with .Level, .Area, .X, .Y (center of the region), .Vertices ([X Y] of the polygon
    %            along its boundary)
    % Author : A.M. Krassilchtchikov (Dec 2026)
    Tol    = 1;        % of the polygon along the boundary [pix]
    Image  = double(ImageBS);
    Image(~isfinite(Image)) = 0;
    Smooth = smoothImage(Image);
    Kern   = exp(-0.5.*(-3:3).^2);
    Kern   = Kern./sum(Kern);
    Thresh = Args.ExtSigma.*sqrt(double(BackVar)).*sum(Kern.^2);
    Objects = struct('Level',{}, 'Area',{}, 'X',{}, 'Y',{}, 'Vertices',{});
    Regions = labelRegions(Smooth > Thresh);
    for Ireg = 1:numel(Regions)
        Pix = Regions{Ireg};
        if size(Pix,1) >= Args.ExtMinArea
            Ind    = sub2ind(size(Smooth), Pix(:,1), Pix(:,2));
            Value  = sort(Smooth(Ind));
            Pos    = (numel(Value) - 1).*0.9 + 1;
            Lo     = floor(Pos);
            Level  = Value(Lo) + (Pos - Lo).*(Value(min(Lo+1, numel(Value))) - Value(Lo));
            Y0     = min(Pix(:,1)) - 1;
            X0     = min(Pix(:,2)) - 1;
            Sub    = false(max(Pix(:,1)) - Y0, max(Pix(:,2)) - X0);
            Sub(sub2ind(size(Sub), Pix(:,1) - Y0, Pix(:,2) - X0)) = Smooth(Ind) > 0.5.*Level;
            Parts  = labelRegions(Sub);
            for Ipart = 1:numel(Parts)
                Part = Parts{Ipart} + [Y0, X0];
                if size(Part,1) >= Args.ExtMinArea
                    Chain = traceContour(Part);
                    Objects(end+1,1) = struct('Level',Level, 'Area',size(Part,1), 'X',mean(Part(:,2)), 'Y',mean(Part(:,1)), ...
                                              'Vertices',Chain(simplifyChain(Chain, Tol),:)); %#ok<AGROW>
                end
            end
        end
    end
end

function [Model, Jac] = edgeModel(Par, T, D)
    % A step blurred by a Gaussian: B + A * Phi((D - D0 - K*T) / Sigma), and its derivatives
    % Input  : - [B A D0 K Sigma]
    %          - position of the pixels along the edge
    %          - position of the pixels across the edge
    % Output : - the model
    %          - its Jacobian
    % Author : A.M. Krassilchtchikov (Dec 2026)
    Z     = (D - Par(3) - Par(4).*T)./Par(5);
    Cdf   = 0.5.*(1 + erf(Z./sqrt(2)));
    Pdf   = exp(-0.5.*Z.^2)./sqrt(2.*pi);
    Model = Par(1) + Par(2).*Cdf;
    Jac   = [ones(numel(D),1), Cdf, -Par(2).*Pdf./Par(5), -Par(2).*Pdf.*T./Par(5), -Par(2).*Pdf.*Z./Par(5)];
end

function [Par, Err, Chi2] = fitEdge(T, D, V, BackVar)
    % Fit of a blurred step to the pixels next to a straight edge (Levenberg-Marquardt). All the pixels
    % have the same weight: with the weights of the noise the faint side of the edge counts more, and the
    % width of an edge blurred by a lopsided PSF depends on the side the tail of the PSF is on. The errors
    % are those of the noise of the fitted model, propagated through the fit.
    % Input  : - position of the pixels along the edge
    %          - position of the pixels across the edge (positive inside the object)
    %          - their values
    %          - background variance
    % Output : - [B A D0 K Sigma]
    %          - their 1-sigma errors
    %          - chi2 per degree of freedom
    % Author : A.M. Krassilchtchikov (Dec 2026)
    Inner = V(D > 2);
    Outer = V(D < -2);
    if isempty(Outer), B0 = min(V); else, B0 = median(Outer); end
    if isempty(Inner), A0 = max(V) - B0; else, A0 = median(Inner) - B0; end
    Par = [B0, A0, 0, 0, 1];
    [Model, Jac] = edgeModel(Par, T, D);
    SS   = sum((Model - V).^2);
    Lam  = 1e-3;
    Iter = 0;
    Go   = true;
    while Go && Iter < 100
        Iter = Iter + 1;
        H    = Jac.'*Jac;
        G    = Jac.'*(Model - V);
        Mat  = H + Lam.*diag(diag(H));
        if rcond(Mat) < 1e-15 || ~all(isfinite(Mat(:)))
            Go = false;
        else
            New    = Par - (Mat\G).';
            New(5) = max(abs(New(5)), 0.05);
            [Model2, Jac2] = edgeModel(New, T, D);
            SSn    = sum((Model2 - V).^2);
            if SSn < SS
                Go    = ~(SS - SSn < 1e-9.*SS);
                Par   = New;
                Model = Model2;
                Jac   = Jac2;
                SS    = SSn;
                Lam   = Lam./10;
            else
                Lam = Lam.*10;
                Go  = Lam <= 1e8;
            end
        end
    end
    Var  = BackVar + max(Model, 0);     % the noise of the fitted model
    Chi2 = sum((Model - V).^2./Var)./max(numel(V) - 5, 1);
    H    = Jac.'*Jac;
    if rcond(H) < 1e-15 || ~all(isfinite(H(:)))
        Err = NaN(1, 5);
    else
        Hi  = inv(H);
        Cov = Hi*((Jac.*Var).'*Jac)*Hi; %#ok<MINV>
        Err = sqrt(diag(Cov).'.*max(Chi2, 1));
    end
end

function Pos = crossLevel(Norm, Xs, Level)
    % Position where a rising profile first reaches a level (linear between the bins)
    % Input  : - the profile
    %          - positions of its bins
    %          - the level
    % Output : - the position
    % Author : A.M. Krassilchtchikov (Dec 2026)
    K = find(Norm >= Level, 1);
    if K==1
        Pos = Xs(1);
    else
        Pos = Xs(K-1) + (Level - Norm(K-1))./(Norm(K) - Norm(K-1)).*(Xs(K) - Xs(K-1));
    end
end

function Edges = measureEdges(ImageBS, BackVar, Polygons, Args)
    % Sharpness of the straight sides of polygons: each side of at least ExtMinEdge pix is fitted with a blurred
    % step, using the pixels within ExtHalfWidth of it which are nearer to it than to any other side, and not
    % within ExtMargin of its ends
    % Input  : - background-subtracted image
    %          - background variance
    %          - cell array of [X Y] vertices
    %          - the arguments of measureLabPSF
    % Output : - cell array (one per polygon) of structure arrays, one element per measured side (see measureLabPSF)
    % Author : A.M. Krassilchtchikov (Dec 2026)
    [Ny, Nx] = size(ImageBS);
    BackVar  = double(BackVar);
    Side = zeros(0, 5);          % [polygon X1 Y1 X2 Y2] of all the sides of all the polygons
    for Ip = 1:numel(Polygons)
        Poly = double(Polygons{Ip});
        Side = [Side; repmat(Ip, size(Poly,1), 1), Poly, circshift(Poly, -1, 1)]; %#ok<AGROW>
    end
    Empty = struct('Sigma',{}, 'SigmaErr',{}, 'W1090',{}, 'FWHM',{}, 'W1090bin',{}, 'W1050',{}, 'W5090',{}, 'Asymmetry',{}, 'Contrast',{}, 'ContrastErr',{}, 'Base',{}, ...
                   'Shift',{}, 'Rotation',{}, 'Angle',{}, 'Tilt',{}, 'Length',{}, 'Npix',{}, 'Chi2',{}, 'XY',{}, 'Profile',{}, 'Aligned',{});
    Edges = repmat({Empty}, numel(Polygons), 1);
    Half  = Args.ExtHalfWidth;
    for Is = 1:size(Side,1)
        P1 = Side(Is,2:3);
        P2 = Side(Is,4:5);
        Length = hypot(P2(1)-P1(1), P2(2)-P1(2));
        if Length >= Args.ExtMinEdge
            U    = (P2 - P1)./Length;
            VecX = max(floor(min(P1(1),P2(1)) - Half), 1):min(ceil(max(P1(1),P2(1)) + Half), Nx);
            VecY = (max(floor(min(P1(2),P2(2)) - Half), 1):min(ceil(max(P1(2),P2(2)) + Half), Ny)).';
            XX   = repmat(VecX, numel(VecY), 1);
            YY   = repmat(VecY, 1, numel(VecX));
            Cut  = double(ImageBS(VecY, VecX));
            T    = (XX - P1(1)).*U(1) + (YY - P1(2)).*U(2);
            D    = -(XX - P1(1)).*U(2) + (YY - P1(2)).*U(1);
            Keep = T > Args.ExtMargin & T < Length - Args.ExtMargin & abs(D) < Half & isfinite(Cut);
            % a pixel is used if this side is the nearest one
            for Io = [1:Is-1, Is+1:size(Side,1)]
                Q1 = Side(Io,2:3);
                Lo = hypot(Side(Io,4)-Q1(1), Side(Io,5)-Q1(2));
                if Lo > 0 && any(Keep(:))
                    Uo   = (Side(Io,4:5) - Q1)./Lo;
                    To   = min(max((XX - Q1(1)).*Uo(1) + (YY - Q1(2)).*Uo(2), 0), Lo);
                    Keep = Keep & abs(D) < hypot(XX - Q1(1) - To.*Uo(1), YY - Q1(2) - To.*Uo(2));
                end
            end
            if sum(Keep(:)) >= 20
                % in the order of the rows of the image
                KeepT = Keep.';
                TT = T.'; DD = D.'; CC = Cut.';
                T  = TT(KeepT) - 0.5.*Length;
                D  = DD(KeepT);
                V  = CC(KeepT);
                % the inner side of the edge is the brighter one
                if any(D > 0) && any(D < 0) && median(V(D > 0)) < median(V(D < 0))
                    D = -D;
                end
                [Par, Err, Chi2] = fitEdge(T, D, V, BackVar);
                % the profile across the edge in bins of 0.25 pix, its 10-90% distance and the two parts of it
                Bin   = round((D - Par(3) - Par(4).*T)./0.25);
                Bin   = Bin - min(Bin) + 1;
                Count = accumarray(Bin, 1);
                Prof  = accumarray(Bin, V)./Count;
                Xs    = ((0:numel(Count)-1).' + min(round((D - Par(3) - Par(4).*T)./0.25))).*0.25;
                Xs    = Xs(Count > 0);
                Prof  = Prof(Count > 0);
                Norm  = cummax((Prof - Par(1))./Par(2));
                Wbin  = NaN;
                Wlo   = NaN;
                Whi   = NaN;
                Asym  = NaN;
                if max(Norm) > 0.9 && min(Norm) < 0.1
                    C10  = crossLevel(Norm, Xs, 0.1);
                    C50  = crossLevel(Norm, Xs, 0.5);
                    C90  = crossLevel(Norm, Xs, 0.9);
                    Wbin = C90 - C10;
                    Wlo  = C50 - C10;
                    Whi  = C90 - C50;
                    if Wbin > 0
                        Asym = (Whi - Wlo)./Wbin;
                    end
                end
                Angle = atan2d(U(2), U(1));
                Tilt  = abs(mod(Angle + 45, 90) - 45);
                Edges{Side(Is,1)}(end+1,1) = struct('Sigma',Par(5), 'SigmaErr',Err(5), 'W1090',2.5631.*Par(5), 'FWHM',2.3548.*Par(5), ...
                    'W1090bin',Wbin, 'W1050',Wlo, 'W5090',Whi, 'Asymmetry',Asym, 'Contrast',Par(2), 'ContrastErr',Err(2), 'Base',Par(1), 'Shift',Par(3), 'Rotation',atand(Par(4)), ...
                    'Angle',Angle, 'Tilt',Tilt, 'Length',Length, 'Npix',numel(V), 'Chi2',Chi2, 'XY',[P1; P2], 'Profile',[Xs, Prof], ...
                    'Aligned',Tilt < Args.ExtMinTilt);
            end
        end
    end
end

function Near = nearPolygons(X, Y, Polygons, Dist)
    % Points inside one of the polygons or within a distance of its boundary
    % Input  : - X of the points
    %          - Y of the points
    %          - cell array of [X Y] vertices
    %          - distance [pix]
    % Output : - logical vector
    % Author : A.M. Krassilchtchikov (Dec 2026)
    X    = X(:);
    Y    = Y(:);
    Near = false(numel(X), 1);
    for Ip = 1:numel(Polygons)
        Poly = double(Polygons{Ip});
        Near = Near | inpolygon(X, Y, Poly(:,1), Poly(:,2));
        Next = circshift(Poly, -1, 1);
        for Is = 1:size(Poly,1)
            L = hypot(Next(Is,1)-Poly(Is,1), Next(Is,2)-Poly(Is,2));
            U = [0 0];
            if L > 0
                U = (Next(Is,:) - Poly(Is,:))./L;
            end
            T    = min(max((X - Poly(Is,1)).*U(1) + (Y - Poly(Is,2)).*U(2), 0), L);
            Near = Near | hypot(X - Poly(Is,1) - T.*U(1), Y - Poly(Is,2) - T.*U(2)) <= Dist;
        end
    end
end

function [Err, RepRes] = noiseErrors(ImageBS, BackVar, X, Y, Rep, Args)
    % The uncertainties of R50, R80, FWHM of one source due to the noise
    % Input  : - background-subtracted image (the sum of the repeated images, if there are any)
    %          - its background variance
    %          - X of the source
    %          - Y of the source
    %          - the repeated images: structure with .ImageBS (cube) and .BackVar; [] if there are none
    %          - the arguments of measureLabPSF
    % Output : - [R50err R80err FWHMerr] (NaN where not found)
    %          - structure array with the results for each of the repeated images ([] if there are none)
    % Author : A.M. Krassilchtchikov (Dec 2026)
    Err = NaN(1, 3);
    if isempty(Rep)
        RepRes = [];
        if Args.NumRedraw > 0
            Err = redrawErrors(ImageBS, BackVar, X, Y, Args);
        end
    else
        % each of the repeated images, starting from the position in their sum
        for Irep = numel(Rep.BackVar):-1:1
            RepRes(Irep) = rmfield(measureSingle(Rep.ImageBS(:,:,Irep), Rep.BackVar(Irep), X, Y, Args), 'EdgeFrac');
        end
        Values = [vertcat(RepRes.R50), vertcat(RepRes.R80), vertcat(RepRes.FWHM)];
        Ngood  = sum(isfinite(Values), 1);
        Err    = std(Values, 0, 1, 'omitnan')./sqrt(Ngood);
        Err(Ngood < 3) = NaN;
        if any(Ngood < 3) && Args.NumRedraw > 0
            Err = redrawErrors(ImageBS, BackVar, X, Y, Args);
        end
    end
end

function Label = groupDetections(Image, Det, Radius)
    % Group the detections which are on the light of the same source: a detection joins the group of the nearest
    % brighter detection, if the smoothed image between them does not fall below a half of its own value
    % Input  : - image
    %          - [X Y Peak] of the detections
    %          - largest distance between two detections to be compared [pix]
    % Output : - group number of each detection
    % Author : A.M. Krassilchtchikov (Dec 2026)
    Good   = isfinite(Image);
    Back   = median(Image(Good));
    Image(~Good) = Back;
    Kern   = exp(-0.5.*(-3:3).^2);
    Kern   = Kern./sum(Kern);
    Smooth = conv2(Kern, Kern, double(Image) - double(Back), 'same');
    Ndet   = size(Det, 1);
    Label  = (1:Ndet).';
    Peak   = interp2(Smooth, Det(:,1), Det(:,2), 'linear', 0);
    % from the brightest one down: a detection joins the group of the nearest brighter detection it is connected to
    [~, Order] = sort(Peak, 'descend');
    for Iord = 2:Ndet
        Idet   = Order(Iord);
        Bright = Order(1:Iord-1);
        Dist   = hypot(Det(Bright,1) - Det(Idet,1), Det(Bright,2) - Det(Idet,2));
        [Dist, Near] = sort(Dist);
        Bright = Bright(Near);
        Found  = false;
        Jord   = 0;
        while ~Found && Jord < numel(Bright) && Dist(Jord+1) <= Radius && Peak(Idet) > 0
            Jord = Jord + 1;
            Jdet = Bright(Jord);
            Step = linspace(0, 1, ceil(2.*Dist(Jord)) + 2);
            Line = interp2(Smooth, Det(Idet,1) + Step.*(Det(Jdet,1) - Det(Idet,1)), ...
                                   Det(Idet,2) + Step.*(Det(Jdet,2) - Det(Idet,2)), 'linear', 0);
            Found = min(Line) >= 0.5.*Peak(Idet);
        end
        if Found
            Label(Idet) = Label(Jdet);
        end
    end
end

function Result = measureSeparate(Single, Image, ImageBS, BackVar, Rep, Det, Label, SrcLabel, HotConf, Hot, Args)
    % Complete the results of several sources of one image, each measured separately
    % Input  : - structure array with the results of measureSingle
    %          - image (the sum of the repeated images, if there are any)
    %          - the same, background-subtracted
    %          - its background variance
    %          - the repeated images: structure with .ImageBS (cube) and .BackVar; [] if there are none
    %          - [X Y Peak] of the detections of the image
    %          - group number of each detection (see groupDetections)
    %          - group number of each source (0 if it was not detected)
    %          - [X Y counts Nimages] of the confirmed hot pixels (excluded)
    %          - [X Y counts] of the hot pixels which are not excluded
    %          - the arguments of measureLabPSF
    % Output : - structure array with the results (see measureLabPSF), one element per source
    % Author : A.M. Krassilchtchikov (Dec 2026)
    Nsrc    = numel(Single);
    AllX    = [Single.X].';
    AllY    = [Single.Y].';
    [BadY, BadX] = find(~isfinite(Image));
    IsConf  = ismember([BadX, BadY], HotConf(:,1:2), 'rows');     % reported separately
    BadX    = BadX(~IsConf);
    BadY    = BadY(~IsConf);
    Count   = zeros(1, 5);       % sources with: a neighbour, confirmed hot pixels, hot pixels, excluded pixels, light at the edge
    MinNeighbour = Inf;
    for Isrc = Nsrc:-1:1
        Res = rmfield(Single(Isrc), 'EdgeFrac');
        if ~isempty(Rep)
            [Err, Res.Single] = noiseErrors(ImageBS, BackVar, Res.X, Res.Y, Rep, Args);
        else
            Err = noiseErrors(ImageBS, BackVar, Res.X, Res.Y, [], Args);
        end
        Res.R50err  = Err(1);
        Res.R80err  = Err(2);
        Res.FWHMerr = Err(3);
        Res.HotConfirmed = HotConf(hypot(HotConf(:,1) - Res.X, HotConf(:,2) - Res.Y) <= Args.CutRadius, :);
        Res.HotPix       = Hot(hypot(Hot(:,1) - Res.X, Hot(:,2) - Res.Y) <= Args.CutRadius, :);
        % the nearest other source: a measured one, or a detection which is not on the light of this source
        DistSrc = hypot(AllX - Res.X, AllY - Res.Y);
        DistSrc(Isrc) = Inf;
        DistDet = hypot(Det(:,1) - Res.X, Det(:,2) - Res.Y);
        if SrcLabel(Isrc) > 0
            DistDet(Label == SrcLabel(Isrc)) = Inf;
        else
            DistDet(DistDet <= max(2, Res.R50)) = Inf;
        end
        Res.Neighbour = min([DistSrc; DistDet; Inf]);
        NumBad  = sum(hypot(BadX - Res.X, BadY - Res.Y) <= Args.CutRadius);
        Count   = Count + [Res.Neighbour <= Args.CutRadius, ~isempty(Res.HotConfirmed), ~isempty(Res.HotPix), ...
                           NumBad > 0, Single(Isrc).EdgeFrac > 0.03];
        MinNeighbour = min(MinNeighbour, Res.Neighbour);
        Result(Isrc,1) = Res;
    end
    if Count(1) > 0
        warning('ultrasat:measureLabPSF:neighbourInRadius', ...
            '%d of the %d sources have another source within %g pix (the nearest at %.1f pix), its light is counted: R50 and R80 are biased, see .Neighbour', ...
            Count(1), Nsrc, Args.CutRadius, MinNeighbour);
    end
    if Count(2) > 0
        warning('ultrasat:measureLabPSF:hotPixelConfirmed', ...
            '%d of the %d sources have hot pixel(s) within %g pix which are found in most of the repeated images and are excluded from the measurement, see .HotConfirmed', ...
            Count(2), Nsrc, Args.CutRadius);
    end
    if Count(3) > 0
        warning('ultrasat:measureLabPSF:hotPixelNearSource', ...
            '%d of the %d sources have hot pixel(s) within %g pix which are not excluded: R50 and R80 may be biased, see .HotPix and BadMask', ...
            Count(3), Nsrc, Args.CutRadius);
    end
    if Count(4) > 0
        warning('ultrasat:measureLabPSF:nonFiniteNearSource', ...
            '%d of the %d sources have non-finite or masked pixel(s) within %g pix, excluded from the measurement: R50 and R80 may be biased', ...
            Count(4), Nsrc, Args.CutRadius);
    end
    if Count(5) > 0
        warning('ultrasat:measureLabPSF:lightAtEdge', ...
            '%d of the %d sources have above 3%% of the light at %.1f-%g pix: increase CutRadius or check for neighbours', ...
            Count(5), Nsrc, 0.85.*Args.CutRadius, Args.CutRadius);
    end
end

function [Result, CoreXY] = measureSingle(Image, BackVar, X, Y, Args)
    % Measure a source in one image
    % Input  : - background-subtracted image
    %          - background variance
    %          - X of the detection
    %          - Y of the detection
    %          - the arguments of measureLabPSF
    % Output : - structure with the results (see measureLabPSF) and the fraction of light at the stamp edge
    %          - [X Y] of the centroid within CentRadius
    % Author : A.M. Krassilchtchikov (Nov 2026)
    [Width, X, Y, CoreXY] = measureWidths(Image, X, Y, Args);
    % cut out the source PSF
    Cube = imUtil.cut.image2cutouts(Image, X, Y, Args.CutRadius);
    % normalize the PSF
    % 'omitnan': image2cutouts now NaN-pads cutout pixels outside the
    % image (issue #1199); without omitnan a single edge pixel would
    % NaN out the whole normalization.
    PSF = Cube./sum(Cube,'all','omitnan');
    % Gaussian fit
    Fit = fitGaussPixel(double(Cube), 1, [X-round(X), Y-round(Y)], Width.R50);
    % summarize the results
    Noise    = sqrt(pi.*Args.CutRadius.^2.*(1-0.85.^2).*BackVar + max(Width.EdgeFlux,0));
    Result   = summarizeWidths(PSF, X, Y, Width, Fit, BackVar, Width.Flux, Args);
    Result.EdgeFrac = Width.EdgeFlux./Width.Flux .* (Width.EdgeFlux > 5.*Noise);
end

function [Width, X, Y, CoreXY] = measureWidths(Image, X, Y, Args)
    % Centroid, curve of growth and widths of a source in one image
    % Input  : - background-subtracted image
    %          - X of the source
    %          - Y of the source
    %          - the arguments of measureLabPSF
    % Output : - structure with Flux, R50, R80, FWHM, EdgeFlux (beyond 85% of CutRadius)
    %          - X of the centroid
    %          - Y of the centroid
    %          - [X Y] of the centroid within CentRadius
    % Author : A.M. Krassilchtchikov (Dec 2026)
    [X, Y] = sourceCentroid(Image, X, Y, Args.CentRadius);
    CoreXY = [X, Y];
    [Radius, CumSum, R50] = measureGrowth(Image, X, Y, Args.CutRadius);
    % a broad source: CentRadius holds too little of its light, repeat with R50
    if R50 > Args.CentRadius
        [X, Y] = sourceCentroid(Image, X, Y, R50);
        [Radius, CumSum, R50] = measureGrowth(Image, X, Y, Args.CutRadius);
    end
    FineStep    = 0.1;
    Width.Flux  = CumSum(end);
    Width.R50   = R50;
    Width.R80   = encircledRadius(Radius, CumSum./Width.Flux, 0.8);
    Width.FWHM  = fineFWHM(fineStamp(Image, X, Y, Args.CutRadius, 1./FineStep), FineStep, Args.CutRadius, R50);
    Width.EdgeFlux = Width.Flux - interp1(Radius, CumSum, 0.85.*Args.CutRadius);
end

function Err = redrawErrors(Image, BackVar, X, Y, Args)
    % Uncertainties of R50, R80, FWHM of a source due to the noise: the scatter of the values
    %   measured after the noise is drawn anew on the image (to the first order, the added noise
    %   moves the values as the noise of the image has moved them)
    % Input  : - background-subtracted image [counts]
    %          - background variance
    %          - X of the source
    %          - Y of the source
    %          - the arguments of measureLabPSF
    % Output : - [R50err R80err FWHMerr] [pix]
    % Author : A.M. Krassilchtchikov (Dec 2026)
    Half   = Args.CutRadius + 6;
    [SizeY, SizeX] = size(Image);
    VecX   = max(1, round(X)-Half):min(SizeX, round(X)+Half);
    VecY   = max(1, round(Y)-Half):min(SizeY, round(Y)+Half);
    Crop   = double(Image(VecY, VecX));
    Sigma  = sqrt(BackVar + max(Crop, 0));
    % its own stream of random numbers: the result is repeatable, the global stream is not touched
    Stream = RandStream('mt19937ar', 'Seed', 1);
    Values = NaN(Args.NumRedraw, 3);
    for Idraw = 1:Args.NumRedraw
        Width = measureWidths(Crop + Sigma.*randn(Stream, size(Crop)), X-VecX(1)+1, Y-VecY(1)+1, Args);
        Values(Idraw,:) = [Width.R50, Width.R80, Width.FWHM];
    end
    Err = std(Values, 0, 1, 'omitnan');
end

function [Result, EdgeFrac] = measureCombined(Image, BackVar, ImInd, X, Y, CoreXY, Args)
    % Reconstruct the PSF from several sources and measure it
    % Input  : - background-subtracted image or a cube of images
    %          - background variance of each image
    %          - image number of each source
    %          - X of the sources
    %          - Y of the sources
    %          - [X Y] of the centroids within CentRadius
    %          - the arguments of measureLabPSF
    % Output : - structure with the results (see measureLabPSF)
    %          - fraction of light at the stamp edge
    % Author : A.M. Krassilchtchikov (Nov 2026)
    FineStep = 0.1;
    % sources with a close neighbour in the same image: the light of the neighbour shifts the wide centroid
    Dist  = hypot(CoreXY(:,1) - CoreXY(:,1).', CoreXY(:,2) - CoreXY(:,2).');
    Dist(ImInd ~= ImInd.' | eye(numel(ImInd))==1) = Inf;
    Near  = min(Dist, [], 2) < 2.*Args.CutRadius;
    X(Near) = CoreXY(Near,1);
    Y(Near) = CoreXY(Near,2);
    [Coef, Knot, X, Y, Flux] = reconstructPSF(Image, BackVar, ImInd, X, Y, Args.CutRadius);
    % the PSF on a fine grid, and its center
    NumHalf = round((Args.CutRadius+1)./FineStep);
    Vec     = (-NumHalf:NumHalf).'.*FineStep;
    Bas     = splineBasis(Vec, Knot);
    Fine    = full(Bas*Coef*Bas.');
    Cen     = NumHalf + 1;
    [Xc, Yc] = sourceCentroid(Fine, Cen, Cen, Args.CentRadius./FineStep);
    Width   = fineWidths(shiftedPSF(Coef, Knot, Vec, (Xc-Cen).*FineStep, (Yc-Cen).*FineStep), FineStep, Args.CutRadius);
    if Width.R50 > Args.CentRadius
        [Xc, Yc] = sourceCentroid(Fine, Xc, Yc, Width.R50./FineStep);
    end
    ShiftX  = (Xc-Cen).*FineStep;
    ShiftY  = (Yc-Cen).*FineStep;
    Fine    = shiftedPSF(Coef, Knot, Vec, ShiftX, ShiftY);
    Width   = fineWidths(Fine, FineStep, Args.CutRadius);
    if Width.R50 > 0.4.*min(Dist(:))
        warning('ultrasat:measureLabPSF:closeSources', ...
            'the sources are %.1f pix apart, too close for a PSF of R50 = %.1f pix: the result is not reliable', min(Dist(:)), Width.R50);
    end
    % the PSF stamp, one point per pixel, and the Gaussian fit to the PSF with 2 points per pixel
    PSF     = shiftedPSF(Coef, Knot, (-Args.CutRadius:Args.CutRadius).', ShiftX, ShiftY);
    HalfPix = shiftedPSF(Coef, Knot, (-Args.CutRadius:0.5:Args.CutRadius).', ShiftX, ShiftY);
    Fit     = fitGaussPixel(HalfPix, 0.5, [0 0], Width.R50);
    % summarize the results
    Result   = summarizeWidths(PSF./sum(PSF,'all'), X+ShiftX, Y+ShiftY, Width, Fit, BackVar(ImInd), Flux.*Width.Flux, Args);
    Fine(hypot(Vec, Vec.') > Args.CutRadius) = 0;   % not constrained by the data
    Result.PSFfine  = Fine./sum(Fine,'all');
    Result.FineStep = FineStep;
    % the light at the stamp edge, if it is above the noise
    Counts   = Flux.*Width.Flux;
    EdgeFrac = Width.EdgeFlux./Width.Flux;
    Noise    = sqrt(pi.*Args.CutRadius.^2.*(1-0.85.^2)./sum(Counts.^2./BackVar(ImInd)) + max(EdgeFrac,0)./sum(Counts));
    EdgeFrac = EdgeFrac .* (EdgeFrac > 5.*Noise);
end

function Result = summarizeWidths(PSF, X, Y, Width, Fit, BackVar, Flux, Args)
    % Compile the output structure
    % Input  : - PSF stamp
    %          - X
    %          - Y
    %          - structure from fineWidths
    %          - structure from fitGaussPixel
    %          - background variance
    %          - source counts within CutRadius
    %          - the arguments of measureLabPSF
    % Output : - structure (see measureLabPSF)
    % Author : A.M. Krassilchtchikov (Nov 2026)
    Sig = Args.PSFeff .* Flux;   % source counts within R50
    Result.PSF  = PSF;
    Result.SNR  = Sig ./ sqrt(Sig + pi.*Width.R50.^2 .* BackVar);
    Result.R50  = Width.R50;
    Result.R80  = Width.R80;
    Result.R50opt = opticalRadius(Width.R50, 0.5);
    Result.R80opt = opticalRadius(Width.R80, 0.8);
    Result.X    = X;
    Result.Y    = Y;
    Result.FWHM = Width.FWHM;
    Result.FWHMopt   = Fit.FWHM;
    Result.FWHMmajor = Fit.FWHMmajor;
    Result.FWHMminor = Fit.FWHMminor;
    Result.Angle     = Fit.Angle;
    Result.X2   = Fit.X2;
    Result.Y2   = Fit.Y2;
    Result.XY   = Fit.XY;
    Result.R50err  = NaN;
    Result.R80err  = NaN;
    Result.FWHMerr = NaN;
end

function Ropt = opticalRadius(R, Level)
    % Remove the integration over the pixel from an encircled energy radius of a Gaussian PSF:
    %   R^2 = -2*log(1-Level)*Sigma^2, and the pixel adds 1/12 pix^2 to Sigma^2
    % Input  : - radius [pix]
    %          - level of the encircled energy
    % Output : - optical radius [pix] (NaN for a source narrower than the pixel)
    % Author : A.M. Krassilchtchikov (Nov 2026)
    R2   = R.^2 + 2.*log(1-Level)./12;
    Ropt = NaN;
    if R2 > 0
        Ropt = sqrt(R2);
    end
end

function [Radius, CumSum, R50] = measureGrowth(Image, X, Y, MaxRadius)
    % Curve of growth and R50 of a source in an image
    % Input  : - background-subtracted image
    %          - X of the source
    %          - Y of the source
    %          - maximal radius [pix]
    % Output : - radii [pix]
    %          - light within the radii
    %          - R50 [pix]
    % Author : A.M. Krassilchtchikov (Nov 2026)
    % the stamp is wider than MaxRadius, as the circle is not centered on a pixel
    [Stamp, RoundX, RoundY] = imUtil.cut.image2cutouts(Image, X, Y, MaxRadius+1);
    [Radius, CumSum] = growthCurve(Stamp, X-RoundX, Y-RoundY, MaxRadius);
    R50 = encircledRadius(Radius, CumSum./CumSum(end), 0.5);
end

function [Radius, CumSum] = growthCurve(Stamp, DX, DY, MaxRadius)
    % Light within circles around a source: the stamp is interpolated (spline) on a fine grid
    % Input  : - background-subtracted stamp (odd size)
    %          - X offset of the source from the stamp center [pix]
    %          - Y offset
    %          - maximal radius [pix]
    % Output : - radii [pix]
    %          - light within the radii
    % Author : A.M. Krassilchtchikov (Nov 2026)
    OverSamp = 10;     % points per pixel
    StepR    = 0.05;   % radius step [pix]
    Stamp = double(Stamp);
    Stamp(isnan(Stamp)) = 0;
    Half  = (size(Stamp,1)-1)./2;
    Vec   = (-Half-0.5+0.5./OverSamp : 1./OverSamp : Half+0.5);
    Interpolant = griddedInterpolant({-Half:Half, -Half:Half}, Stamp, 'spline', 'nearest');
    Fine  = Interpolant({Vec, Vec})./OverSamp.^2;
    MatR  = hypot(Vec-DX, Vec.'-DY);
    Nrad  = round(MaxRadius./StepR);
    Radius = (1:Nrad).'.*MaxRadius./Nrad;
    Bin    = max(ceil(MatR(:)./MaxRadius.*Nrad), 1);
    Flag   = Bin <= Nrad;
    CumSum = cumsum(accumarray(Bin(Flag), Fine(Flag), [Nrad 1]));
end

function Fine = fineStamp(Image, X, Y, Half, OverSamp)
    % Cut out a stamp centered on the source with a fine step (spline interpolation)
    % Input  : - background-subtracted image
    %          - X of the source
    %          - Y of the source
    %          - half-size [pix]
    %          - points per pixel
    % Output : - stamp of 2*Half*OverSamp+1 points, the source being in the central one
    % Author : A.M. Krassilchtchikov (Nov 2026)
    [Stamp, RoundX, RoundY] = imUtil.cut.image2cutouts(Image, X, Y, Half+1);
    Stamp = double(Stamp);
    Stamp(isnan(Stamp)) = 0;
    Pix   = -(Half+1):(Half+1);
    Vec   = (-Half*OverSamp:Half*OverSamp)./OverSamp;
    Interpolant = griddedInterpolant({Pix, Pix}, Stamp, 'spline', 'nearest');
    Fine  = Interpolant({Vec + Y-RoundY, Vec + X-RoundX});
end

function Result = fineWidths(Fine, Step, MaxRadius)
    % Curve of growth, R50, R80, and FWHM of a PSF on a fine grid
    % Input  : - PSF (odd size), centered on the source
    %          - step [pix]
    %          - radius of 100% light [pix]
    % Output : - structure with Flux, EdgeFlux (beyond 85% of the radius), R50, R80, FWHM
    % Author : A.M. Krassilchtchikov (Nov 2026)
    Half   = (size(Fine,1)-1)./2;
    Vec    = (-Half:Half).*Step;
    % curve of growth: the radius of each point is taken over its area
    SubS   = 2;
    Off    = ((1:SubS)-0.5)./SubS - 0.5;
    Nrad   = round(MaxRadius./0.05);
    Radius = (1:Nrad).'.*MaxRadius./Nrad;
    CumSum = zeros(Nrad, 1);
    for Ix = 1:SubS
        for Iy = 1:SubS
            MatS = hypot(Vec + Off(Ix).*Step, Vec.' + Off(Iy).*Step);
            Bin  = max(ceil(MatS(:)./MaxRadius.*Nrad), 1);
            Flag = Bin <= Nrad;
            CumSum = CumSum + accumarray(Bin(Flag), Fine(Flag), [Nrad 1]);
        end
    end
    CumSum = cumsum(CumSum).*Step.^2./SubS.^2;
    Result.Flux = CumSum(end);
    Result.EdgeFlux = Result.Flux - interp1(Radius, CumSum, 0.85.*MaxRadius);
    Result.R50  = encircledRadius(Radius, CumSum./Result.Flux, 0.5);
    Result.R80  = encircledRadius(Radius, CumSum./Result.Flux, 0.8);
    Result.FWHM = fineFWHM(Fine, Step, MaxRadius, Result.R50);
end

function FWHM = fineFWHM(Fine, Step, MaxRadius, R50)
    % FWHM of a PSF on a fine grid from the area above the half maximum; a broad PSF is smoothed over 0.3*R50
    % Input  : - PSF (odd size), centered on the source
    %          - step [pix]
    %          - radius of 100% light [pix]
    %          - R50 [pix]
    % Output : - FWHM [pix]
    % Author : A.M. Krassilchtchikov (Nov 2026)
    MinR50 = 2.5;   % [pix] sharper sources are not smoothed
    FWHM   = NaN;
    if isfinite(R50)
        Half = (size(Fine,1)-1)./2;
        Vec  = (-Half:Half).*Step;
        MatR = hypot(Vec, Vec.');
        if R50 > MinR50
            Rsm  = 0.3.*R50./Step;
            Nsm  = ceil(Rsm);
            Kern = double(hypot(-Nsm:Nsm, (-Nsm:Nsm).') <= Rsm);
            Fine = conv2(Fine, Kern./sum(Kern,'all'), 'same');
        end
        Fine(MatR >= MaxRadius-1) = -Inf;
        FWHM = 2.*sqrt(sum(Fine > 0.5.*max(Fine(:)), 'all').*Step.^2./pi);
    end
end

function Result = fitGaussPixel(Stamp, Step, PosXY, R50)
    % Fit an elliptical Gaussian, integrated over the pixel, with imUtil.psf.fitFunPSF
    % Input  : - stamp (odd size) of a PSF as imaged
    %          - step [pix]
    %          - [X Y] of the source from the stamp center [pix]
    %          - R50 of the source [pix]
    % Output : - structure with FWHM, FWHMmajor, FWHMminor, Angle, X2, Y2, XY (NaN if the fit fails)
    % Author : A.M. Krassilchtchikov (Nov 2026)
    MinSigma = 0.15;   % [pix]
    Result = struct('FWHM',NaN, 'FWHMmajor',NaN, 'FWHMminor',NaN, 'Angle',NaN, 'X2',NaN, 'Y2',NaN, 'XY',NaN);
    Half   = (size(Stamp,1)-1)./2;
    NumFit = min(Half, ceil(max(8, 1.5.*R50)./Step));
    Ind    = Half + 1 + (-NumFit:NumFit);
    Stamp  = Stamp(Ind, Ind);
    Stamp(isnan(Stamp)) = 0;
    Vec    = (-NumFit:NumFit).*Step;
    Norm0  = sum(Stamp,'all').*Step.^2;
    if isfinite(R50) && Norm0 > 0
        Sig0 = max(R50./1.18, 0.4);
        Par0 = [Sig0 0 Sig0 PosXY];
        LB   = [0   MinSigma -20 MinSigma PosXY-2];
        UB   = [Inf 20        20 20       PosXY+2];
        Opt  = optimoptions('lsqnonlin', 'Display','off');
        try
            Fit = imUtil.psf.fitFunPSF(Stamp./Norm0, 'Funs',{@(Par,~,~) gaussPixel(Par, Vec)}, 'Par0',{Par0}, ...
                                       'Norm0',1, 'LB',LB, 'UB',UB, 'LsqOptions',Opt);
            Par = Fit.Par(2:end);
            Result.X2 = Par(1).^2;
            Result.XY = Par(1).*Par(2);
            Result.Y2 = Par(2).^2 + Par(3).^2;
            AB        = imUtil.psf.mom2shape(Result.X2, Result.Y2, Result.XY);
            Factor    = 2.*sqrt(2.*log(2));
            Result.FWHMmajor = Factor.*AB.A;
            Result.FWHMminor = Factor.*AB.B;
            Result.FWHM      = Factor.*sqrt(AB.A.*AB.B);
            Result.Angle     = AB.Theta;
        catch ME
            warning('ultrasat:measureLabPSF:gaussFit', 'the Gaussian fit has failed: %s', ME.message);
        end
    end
end

function Model = gaussPixel(Par, Vec)
    % 2D Gaussian of unit integral, averaged over the pixel (Gauss-Legendre, 6x6 points)
    % Input  : - [L11 L21 L22 X Y], where L is the Cholesky factor of the covariance [pix]
    %          - vector of the coordinates (the same for X and Y) [pix]
    % Output : - matrix of the model
    % Author : A.M. Krassilchtchikov (Nov 2026)
    Node   = [0.2386191860831969 0.6612093864662645 0.9324695142031521]./2;
    Weight = [0.4679139345726910 0.3607615730481386 0.1713244923791704]./2;
    Node   = [-Node Node];
    Weight = [Weight Weight];
    X = reshape(Vec - Par(4), 1, []);
    Y = reshape(Vec - Par(5), [], 1);
    Model = zeros(numel(Y), numel(X));
    for Ix = 1:numel(Node)
        U = (X + Node(Ix))./Par(1);
        for Iy = 1:numel(Node)
            V = (Y + Node(Iy) - Par(2).*U)./Par(3);
            Model = Model + Weight(Ix).*Weight(Iy).*exp(-0.5.*(U.^2 + V.^2));
        end
    end
    Model = Model./(2.*pi.*Par(1).*Par(3));
end

function [Coef, Knot, X, Y, Flux] = reconstructPSF(Image, BackVar, ImInd, X, Y, MaxRadius)
    % Reconstruct a PSF (as imaged) from several sources at different sub-pixel positions:
    %   the PSF is a smooth surface of cubic B-splines fitted to all the pixels of all the sources;
    %   the sources of the same image are fitted together
    % Input  : - background-subtracted image or a cube of images
    %          - background variance of each image
    %          - image number of each source
    %          - X of the sources
    %          - Y of the sources
    %          - radius of the PSF [pix]
    % Output : - matrix of the spline coefficients (rows - Y)
    %          - knots [pix]
    %          - X of the sources
    %          - Y of the sources
    %          - flux factors of the sources
    % Author : A.M. Krassilchtchikov (Nov 2026)
    GridStep = 0.5;    % [pix]
    Smooth   = 1e-2;   % strength of the smoothing, relative to the weight of the PSF core
    Niter    = 4;
    PosHalf  = 6;      % half-size of the box in which the positions are refined [pix]
    Nsrc     = numel(X);
    Image    = double(Image);
    Bad      = ~isfinite(Image);   % excluded from the fit
    Image(Bad) = 0;
    [SizeY, SizeX, Nimage] = size(Image);
    Edge     = MaxRadius + 1;
    Knot     = -(Edge+2.*GridStep):GridStep:(Edge+2.*GridStep);
    Nk       = numel(Knot);
    Diff2    = spdiags(ones(Nk,1)*[1 -2 1], 0:2, Nk-2, Nk);
    Penalty  = kron(Diff2.'*Diff2, speye(Nk)) + kron(speye(Nk), Diff2.'*Diff2);
    % only the coefficients which matter within MaxRadius
    Use      = find(hypot(Knot, Knot.') <= Edge + 2.*GridStep);
    Penalty  = Penalty(Use, Use);
    BasKnot  = splineBasis(Knot.', Knot);
    InCircle = hypot(Knot, Knot.') <= MaxRadius;
    % starting fluxes: the light within 4 pix
    Flux = zeros(Nsrc,1);
    for Isrc = 1:Nsrc
        MatR2 = ((1:SizeX)-X(Isrc)).^2 + ((1:SizeY).'-Y(Isrc)).^2;
        Frame = Image(:,:,ImInd(Isrc));
        Flux(Isrc) = max(sum(Frame(MatR2 < 16)), eps);
    end
    Coef = [];
    for Iter = 1:Niter
        % the PSF from all the sources
        Normal = sparse(Nk.^2, Nk.^2);
        Right  = zeros(Nk.^2, 1);
        Design = cell(Nsrc, 1);
        Pixels = cell(Nimage, 1);
        for Iim = 1:Nimage
            Frame    = Image(:,:,Iim);
            IndSrc   = find(ImInd(:).'==Iim);
            Pixels{Iim} = find(nearSource(X(IndSrc), Y(IndSrc), MaxRadius+0.5, [SizeY SizeX]) & ~Bad(:,:,Iim));
            Total    = sparse(numel(Pixels{Iim}), Nk.^2);
            for Isrc = IndSrc
                Design{Isrc} = splineDesign(Pixels{Iim}, [SizeY SizeX], X(Isrc), Y(Isrc), Knot, Edge);
                Total        = Total + Flux(Isrc).*Design{Isrc};
            end
            if ~isempty(Coef)
                Model = Total*Coef(:);
            else
                Model = Frame(Pixels{Iim});
            end
            Var    = BackVar(Iim) + max(Model, 0);
            Var    = Var + 1e-6.*max(Var);
            Weight = spdiags(1./Var, 0, numel(Var), numel(Var));
            Normal = Normal + Total.'*Weight*Total;
            Right  = Right + Total.'*(Weight*Frame(Pixels{Iim}));
        end
        % scaled by the weight of the coefficients within 1 pix of the center: it grows with the
        % source flux as the data do, so the smoothing does not flatten the core of bright sources
        Core  = find(hypot(Knot, Knot.') <= 1);
        Scale = full(mean(diag(Normal(Core,Core))));
        Coef  = zeros(Nk, Nk);
        Coef(Use) = (Normal(Use,Use) + Scale.*(Smooth.*Penalty + 1e-9.*speye(numel(Use)))) \ Right(Use);
        Value = full(BasKnot*Coef*BasKnot.');
        Norm  = sum(Value(InCircle)).*GridStep.^2;
        Coef  = Coef./Norm;
        % fluxes, then positions
        for Iim = 1:Nimage
            Frame  = Image(:,:,Iim);
            IndSrc = find(ImInd(:).'==Iim);
            Model  = zeros(numel(Pixels{Iim}), numel(IndSrc));
            for Is = 1:numel(IndSrc)
                Model(:,Is) = Design{IndSrc(Is)}*Coef(:);
            end
            Var   = BackVar(Iim) + max(Model*(Flux(IndSrc).*Norm), 0);
            Var   = Var + 1e-6.*max(Var);
            Flux(IndSrc) = (Model./sqrt(Var)) \ (Frame(Pixels{Iim})./sqrt(Var));
            if Iter < Niter
                Resid = Frame;
                Resid(Pixels{Iim}) = Frame(Pixels{Iim}) - Model*Flux(IndSrc);
                for Is = 1:numel(IndSrc)
                    Isrc = IndSrc(Is);
                    Own  = Resid;
                    Own(Pixels{Iim}) = Own(Pixels{Iim}) + Model(:,Is).*Flux(Isrc);
                    VecX = max(1, round(X(Isrc))-PosHalf):min(SizeX, round(X(Isrc))+PosHalf);
                    VecY = max(1, round(Y(Isrc))-PosHalf):min(SizeY, round(Y(Isrc))+PosHalf);
                    Own  = Own(VecY, VecX);
                    Var  = BackVar(Iim) + max(Frame(VecY,VecX), 0);
                    Var  = Var + 1e-6.*max(Var,[],'all');
                    Var(Bad(VecY,VecX,Iim)) = Inf;
                    Fun  = @(Pos) positionChi2(Pos, Own, Var, VecX, VecY, Coef, Knot);
                    Pos  = fminsearch(Fun, [X(Isrc) Y(Isrc)], optimset('TolX',2e-3, 'TolFun',1e-2, 'Display','off', 'MaxIter',60));
                    if hypot(Pos(1)-X(Isrc), Pos(2)-Y(Isrc)) < 1
                        X(Isrc) = Pos(1);
                        Y(Isrc) = Pos(2);
                    end
                end
            end
        end
    end
end

function Hot = findHotPixels(Image, BackVar, Nsigma, Frac)
    % Find isolated hot pixels: a pixel well above the background, the 4 adjacent pixels of which
    %   have too little light for a source (the PSF spreads the light of a source over the neighbours)
    % Input  : - background-subtracted image
    %          - background variance
    %          - threshold in the units of the background noise
    %          - maximal counts of the adjacent pixels relative to the pixel
    % Output : - logical matrix of the hot pixels
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % the adjacent pixels outside the image and the non-finite ones do not count
    Pad = -Inf(size(Image)+2, 'like', Image);
    Pad(2:end-1, 2:end-1) = Image;
    Pad(~isfinite(Pad))   = -Inf;
    MaxAdj = max(max(Pad(1:end-2, 2:end-1), Pad(3:end, 2:end-1)), max(Pad(2:end-1, 1:end-2), Pad(2:end-1, 3:end)));
    % the noise includes the photon noise of the light around the pixel (the image is in counts)
    Around = max(MaxAdj, 0);
    Noise  = sqrt(BackVar + Around);
    Hot    = isfinite(Image) & Image - Around > Nsigma.*Noise & MaxAdj < Frac.*Image + Noise;
end

function Flag = nearSource(X, Y, Radius, SizeYX)
    % Pixels within a radius of any of the sources
    % Input  : - X of the sources
    %          - Y of the sources
    %          - radius [pix]
    %          - [SizeY SizeX] of the image
    % Output : - logical matrix
    % Author : A.M. Krassilchtchikov (Nov 2026)
    Flag = false(SizeYX);
    for Isrc = 1:numel(X)
        Flag = Flag | ((1:SizeYX(2))-X(Isrc)).^2 + ((1:SizeYX(1)).'-Y(Isrc)).^2 <= Radius.^2;
    end
end

function Design = splineDesign(Pixels, SizeYX, X, Y, Knot, Edge)
    % Design matrix of a source: values of the spline basis in the pixels
    % Input  : - indices of the pixels
    %          - [SizeY SizeX] of the image
    %          - X of the source
    %          - Y of the source
    %          - knots [pix]
    %          - half-size of the PSF [pix]
    % Output : - sparse matrix (pixels, coefficients)
    % Author : A.M. Krassilchtchikov (Nov 2026)
    Nk   = numel(Knot);
    VecX = max(1, ceil(X-Edge)):min(SizeYX(2), floor(X+Edge));
    VecY = max(1, ceil(Y-Edge)):min(SizeYX(1), floor(Y+Edge));
    [RowB, Col, Val] = find(kron(splineBasis(VecX.'-X, Knot), splineBasis(VecY.'-Y, Knot)));
    [MatX, MatY]     = meshgrid(VecX, VecY);
    [IsIn, RowP]     = ismember(sub2ind(SizeYX, MatY(:), MatX(:)), Pixels);
    Keep   = IsIn(RowB);
    Design = sparse(RowP(RowB(Keep)), Col(Keep), Val(Keep), numel(Pixels), Nk.^2);
end

function Basis = splineBasis(Vec, Knot)
    % Cubic B-spline basis on equidistant knots
    % Input  : - column vector of coordinates
    %          - row vector of knots
    % Output : - sparse matrix (coordinates, knots)
    % Author : A.M. Krassilchtchikov (Nov 2026)
    T     = abs(Vec - Knot)./(Knot(2)-Knot(1));
    Basis = sparse((T<1).*(2./3 - T.^2 + T.^3./2) + (T>=1 & T<2).*(2-T).^3./6);
end

function Fine = shiftedPSF(Coef, Knot, Vec, ShiftX, ShiftY)
    % Values of a spline PSF on a grid with a shifted origin
    % Input  : - spline coefficients
    %          - knots [pix]
    %          - column vector of coordinates [pix]
    %          - X of the origin [pix]
    %          - Y of the origin [pix]
    % Output : - matrix
    % Author : A.M. Krassilchtchikov (Nov 2026)
    Fine = full(splineBasis(Vec+ShiftY, Knot)*Coef*splineBasis(Vec+ShiftX, Knot).');
end

function Chi2 = positionChi2(Pos, Stamp, Var, VecX, VecY, Coef, Knot)
    % Chi2 of a spline PSF at a given position, with the best flux
    % Input  : - [X Y]
    %          - stamp
    %          - variance
    %          - X of the stamp columns
    %          - Y of the stamp rows
    %          - spline coefficients
    %          - knots [pix]
    % Output : - chi2
    % Author : A.M. Krassilchtchikov (Nov 2026)
    Model = full(splineBasis(VecY.'-Pos(2), Knot)*Coef*splineBasis(VecX.'-Pos(1), Knot).');
    Flux  = sum(Stamp.*Model./Var,'all')./sum(Model.^2./Var,'all');
    Chi2  = sum((Stamp - Flux.*Model).^2./Var,'all');
end

function R = encircledRadius(Radius, Frac, Level)
    % The first radius at which the curve of growth reaches a given level, linearly interpolated
    % Input  : - radii
    %          - encircled fraction of light
    %          - level
    % Output : - radius (NaN if the level is not reached)
    % Author : A.M. Krassilchtchikov (Nov 2026)
    Ind = find(Frac >= Level, 1);
    if isempty(Ind)
        R = NaN;
    elseif Ind == 1
        R = Radius(1);
    else
        R = Radius(Ind-1) + (Level - Frac(Ind-1))./(Frac(Ind) - Frac(Ind-1)).*(Radius(Ind) - Radius(Ind-1));
    end
end

function Back = clippedMean(Frame)
    % The background level of an image: the mean after 3-sigma clipping about it.
    %   Not the median: in an image in whole ADU with a noise of a few ADU (the low
    %   gain), the median is a whole number of ADU and differs from the background
    %   by up to half an ADU (issue #1507).
    % Input  : - an image.
    % Output : - the background level.
    % Author : A.M. Krassilchtchikov (Nov 2026)
    % Example: Back = clippedMean(Image);
    Values = double(Frame(isfinite(Frame)));
    Sigma  = tools.math.stat.rstd(Values);
    Back   = median(Values);
    for Iter = 1:5
        Back = mean(Values(abs(Values - Back) < 3*Sigma));
    end
end

function [Format, GainMask] = readADUInfo(AI, Args)
    % The ADU format and the gain mask of the data file(s), where they are not given in the arguments
    % Input  : - the AstroImage read from the data file(s)
    %          - the arguments of measureLabPSF
    % Output : - 'camera' or 'decimal'
    %          - the gain mask(s), 1 = low gain; [] if there are none
    % Author : A.M. Krassilchtchikov (Dec 2026)
    Files    = cellstr(Args.DataFile);
    Nfile    = numel(Files);
    Format   = Args.ADUFormat;
    GainMask = Args.GainMask;
    Formats  = cell(Nfile, 1);
    Channel  = cell(1, 1, Nfile);
    for Ifile = 1:Nfile
        Formats{Ifile} = AI(Ifile).HeaderData.getVal('ADUFMT');
        Channel{Ifile} = readChannel(Files{Ifile});
        if ~ischar(Formats{Ifile}) && ~isstring(Formats{Ifile})   % no keyword
            if isempty(Channel{Ifile})
                Formats{Ifile} = 'decimal';
            else
                Formats{Ifile} = 'camera';
            end
        end
        Formats{Ifile} = strtrim(char(Formats{Ifile}));
    end
    if isempty(Format)
        if ~all(strcmp(Formats, Formats{1}))
            error('measureLabPSF: the data files have different ADU formats, exiting..');
        end
        Format = Formats{1};
    end
    HasCh = ~cellfun(@isempty, Channel);
    if isempty(GainMask) && any(HasCh)
        if ~all(HasCh)
            error('measureLabPSF: only some of the data files have the extension CHANNEL, exiting..');
        end
        GainMask = cell2mat(Channel);
    end
end

function Channel = readChannel(File)
    % The gain map in the extension CHANNEL of an ADU file (also compressed, .fits.fz)
    % Input  : - file name
    % Output : - the map, 1 = low gain; [] if the file has no such extension
    % Author : A.M. Krassilchtchikov (Dec 2026)
    Channel = [];
    Fptr    = matlab.io.fits.openFile(File);
    Close   = onCleanup(@() matlab.io.fits.closeFile(Fptr));
    Nhdu    = matlab.io.fits.getNumHDUs(Fptr);
    Ihdu    = 2;     % the first one holds the values, or nothing in a compressed file
    while isempty(Channel) && Ihdu <= Nhdu
        matlab.io.fits.movAbsHDU(Fptr, Ihdu);
        try
            Name = matlab.io.fits.readKey(Fptr, 'EXTNAME');
        catch
            Name = '';   % no such keyword
        end
        if strcmp(strtrim(Name), 'CHANNEL')
            Channel = matlab.io.fits.readImg(Fptr);
        end
        Ihdu = Ihdu + 1;
    end
end
