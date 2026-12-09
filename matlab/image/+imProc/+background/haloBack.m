function [Obj, Info] = haloBack(Obj, Args)
    % Lower a block background to the sky level around the halos of bright stars.
    %   A block background (e.g., imProc.background.backVar with 'Block',[512 512])
    %   follows the extended halos of bright stars: the blocks on a halo are
    %   measured too high, and after subtraction the region around the star
    %   is negative (issue #1513). This function finds the halos and measures
    %   the background blocks again without the halo pixels; the difference
    %   from the same blocks measured with all pixels, interpolated between the
    %   block centres, is added to the Back image. Away from the halos the
    %   Back image is not changed. The Var image is not changed.
    %   Halos: medians of 'HaloBlock'-px blocks; a halo is a connected group
    %   of blocks above the sky by more than 'Thresh' that contains a block
    %   above the sky by more than 'Core' (sky = median of the block medians),
    %   grown by 'Dilate' blocks. With 'Seed'='star' (default) only the halo
    %   blocks within a radius of a saturated star are kept, so that extended
    %   diffuse light (e.g., the Galactic disk) is not taken for a halo.
    % Input  : - An AstroImage object (multi elements supported) with the
    %            Back image populated.
    %          * ...,key,val,...
    %            'BackBlock' - [X Y] block size [pix] of the block background
    %                   (the 'Block' of imProc.background.backVar). If empty,
    %                   return the input unchanged. Default is [512 512].
    %            'Method' - Background estimator of a block. Default is
    %                   @imUtil.background.modeVar_LogHist.
    %            'HaloBlock' - Block size [pix] of the halo map. Default is 64.
    %            'Thresh' - Extent of a halo [counts above the sky].
    %                   Default is 3.
    %            'Core' - A halo must contain a block brighter than this
    %                   [counts above the sky]. Default is 10.
    %            'Dilate' - Growth of the halo mask [HaloBlock blocks].
    %                   Default is 1.
    %            'MinFrac' - A background block is measured if this fraction
    %                   of its pixels is finite (and outside the halos);
    %                   the other halo blocks are filled from their
    %                   neighbours. Default is 0.3.
    %            'Seed' - 'star' - halos only within a radius of a saturated
    %                   star; 'any' - any bright region. Default is 'star'.
    %            'SatBit' - Mask bit of saturated pixels. Default is
    %                   {'Saturated'}.
    %            'StarNsat' - A star with at least this many saturated
    %                   (connected) pixels may have a halo. Default is 10.
    %            'StarRscale' - Halo radius [pix] = StarRscale*sqrt(number of
    %                   saturated pixels). Default is 37 (a radius of 600 pix
    %                   for 262 saturated pixels).
    %            'StarRmax' - Largest halo radius [pix]. Default is 1200.
    %            'MaxHaloFrac' - If the halos cover more than this fraction of
    %                   the image, there is not enough sky to measure the
    %                   background without them, and the Back image is not
    %                   changed. Default is 0.3.
    % Output : - The AstroImage object with the corrected Back image.
    %          - A structure array with, per image: Nhalo (halo blocks),
    %            Skip (true if the halos cover more than MaxHaloFrac),
    %            Nrej (bright blocks rejected for no saturated star near),
    %            Nstar (saturated stars), Sky, CorrMin, CorrMax.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: AI = imProc.background.backVar(AI, 'Block',[512 512]);
    %          [AI, Info] = imProc.background.haloBack(AI);

    arguments
        Obj AstroImage
        Args.BackBlock         = [512 512];
        Args.Method            = @imUtil.background.modeVar_LogHist;
        Args.HaloBlock         = 64;
        Args.Thresh            = 3;
        Args.Core              = 10;
        Args.Dilate            = 1;
        Args.MinFrac           = 0.3;
        Args.Seed              = 'star';   % 'star' | 'any'
        Args.SatBit            = {'Saturated'};
        Args.StarNsat          = 10;
        Args.StarRscale        = 37;
        Args.StarRmax          = 1200;
        Args.MaxHaloFrac       = 0.3;
    end

    Nobj = numel(Obj);
    Info = repmat(struct('Nhalo',0, 'Skip',false, 'Nrej',0, 'Nstar',NaN, 'Sky',NaN, 'CorrMin',0, 'CorrMax',0), size(Obj));
    if isempty(Args.BackBlock)
        return   % a scalar background
    end
    if isscalar(Args.BackBlock)
        Args.BackBlock = [Args.BackBlock, Args.BackBlock];
    end
    UseStar = strcmpi(Args.Seed, 'star');
    B = Args.HaloBlock;
    for Iobj = 1:Nobj
        if isempty(Obj(Iobj).BackData.Data)
            error('haloBack:NoBack', 'The Back image of image %d is not populated', Iobj);
        end
        Im = Obj(Iobj).ImageData.Data;
        [Ny, Nx] = size(Im);

        % halo map: medians of HaloBlock blocks
        Nby = floor(Ny/B);
        Nbx = floor(Nx/B);
        Fine = nan(Nby, Nbx);
        for Iy = 1:Nby
            for Ix = 1:Nbx
                V = Im((Iy-1)*B+1:Iy*B, (Ix-1)*B+1:Ix*B);
                V = V(isfinite(V));
                if numel(V) > Args.MinFrac*B*B
                    Fine(Iy,Ix) = median(V);
                end
            end
        end
        Sky   = median(Fine(:), 'omitnan');
        Above = Fine - Sky > Args.Thresh;
        Core  = Fine - Sky > Args.Core;
        CC    = bwconncomp(Above, 8);
        HaloB = false(Nby, Nbx);
        for Ic = 1:CC.NumObjects
            if any(Core(CC.PixelIdxList{Ic}))
                HaloB(CC.PixelIdxList{Ic}) = true;
            end
        end
        Info(Iobj).Sky = Sky;

        if UseStar
            % keep only the halo blocks near saturated stars
            Sat  = findBit(Obj(Iobj).MaskData, Args.SatBit, 'Method','any');
            SC   = regionprops(bwconncomp(Sat, 8), 'Area', 'Centroid');
            SC   = SC([SC.Area] >= Args.StarNsat);
            Near = false(Nby, Nbx);
            [Xb, Yb] = meshgrid(((1:Nbx) - 0.5)*B, ((1:Nby) - 0.5)*B);
            for Is = 1:numel(SC)
                Rh   = min(Args.StarRmax, Args.StarRscale*sqrt(SC(Is).Area));
                Near = Near | hypot(Xb - SC(Is).Centroid(1), Yb - SC(Is).Centroid(2)) < Rh;
            end
            Info(Iobj).Nstar = numel(SC);
            Info(Iobj).Nrej  = nnz(HaloB & ~Near);
            HaloB = HaloB & Near;
        end
        if ~any(HaloB(:))
            continue   % no halo: the Back image is not changed
        end
        HaloB = imdilate(HaloB, true(2*Args.Dilate + 1));
        Info(Iobj).Nhalo = nnz(HaloB);
        if nnz(HaloB) > Args.MaxHaloFrac*nnz(isfinite(Fine))
            Info(Iobj).Skip = true;
            continue   % halos over most of the image: no sky to measure
        end
        HaloP = false(Ny, Nx);
        HaloP(1:Nby*B, 1:Nbx*B) = kron(HaloB, true(B));

        % background blocks with and without the halo pixels
        Ncy = max(1, round(Ny/Args.BackBlock(2)));
        Ncx = max(1, round(Nx/Args.BackBlock(1)));
        Ey  = round(linspace(0, Ny, Ncy + 1));
        Ex  = round(linspace(0, Nx, Ncx + 1));
        Mall = nan(Ncy, Ncx);
        Mout = nan(Ncy, Ncx);
        for Iy = 1:Ncy
            for Ix = 1:Ncx
                V  = Im(Ey(Iy)+1:Ey(Iy+1), Ex(Ix)+1:Ex(Ix+1));
                H  = HaloP(Ey(Iy)+1:Ey(Iy+1), Ex(Ix)+1:Ex(Ix+1));
                Ok = isfinite(V);
                if nnz(Ok) > Args.MinFrac*numel(V)
                    Mall(Iy,Ix) = Args.Method(V(Ok));
                    if nnz(Ok & ~H) > Args.MinFrac*numel(V)
                        Mout(Iy,Ix) = Args.Method(V(Ok & ~H));
                    end
                end
            end
        end
        % blocks mostly on a halo: from their neighbours
        Need = isfinite(Mall) & ~isfinite(Mout);
        for Iter = 1:max(Ncy, Ncx)
            if ~any(Need(:))
                break
            end
            Fill = Mout;
            for I = find(Need).'
                [Iy, Ix] = ind2sub([Ncy Ncx], I);
                Nb = Mout(max(1,Iy-1):min(Ncy,Iy+1), max(1,Ix-1):min(Ncx,Ix+1));
                if any(isfinite(Nb(:)))
                    Fill(I) = mean(Nb(isfinite(Nb)));
                end
            end
            Mout = Fill;
            Need = isfinite(Mall) & ~isfinite(Mout);
        end
        D = Mout - Mall;
        D(~isfinite(D)) = 0;
        if all(D(:) == 0)
            continue
        end
        Info(Iobj).CorrMin = min(D(:));
        Info(Iobj).CorrMax = max(D(:));

        % interpolate the correction between the block centres; outside the
        % outer centres keep the value at the edge (a 'nearest' extrapolation
        % of griddedInterpolant takes the nearest node and makes steps)
        Yc = (Ey(1:end-1) + Ey(2:end))/2 + 0.5;
        Xc = (Ex(1:end-1) + Ex(2:end))/2 + 0.5;
        if Ncy == 1
            Yc = [Yc - 1, Yc + 1];
            D  = [D; D];
        end
        if Ncx == 1
            Xc = [Xc - 1, Xc + 1];
            D  = [D, D];
        end
        GI   = griddedInterpolant({Yc, Xc}, D, 'linear');
        Corr = GI({min(max((1:Ny).', Yc(1)), Yc(end)), min(max(1:Nx, Xc(1)), Xc(end))});
        Obj(Iobj).BackData.Data = Obj(Iobj).BackData.Data + cast(Corr, 'like', Obj(Iobj).BackData.Data);
    end
end
