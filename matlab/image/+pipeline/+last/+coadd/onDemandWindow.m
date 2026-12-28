function W = onDemandWindow(RA, Dec, BuildSize, OutSize, Args)
    % The pixel grid of an on-demand coadd: the projection of the nearest reference grid cell, centered on a position
    %   The reference images of the LAST grid (pipeline.last.reference.buildRefImages)
    %   have a TAN projection at the center of their cell, rotated by the
    %   cell PA, with 1.25 arcsec pixels. The on-demand coadd is built on
    %   the same projection and pixel grid as the cell nearest to the
    %   position, so that it is pixel-aligned with that reference. Its
    %   build window (BuildSize) and its output window (OutSize, cut from
    %   the build window) are centered on the pixel of the position.
    % Input  : - J2000.0 RA of the position [deg].
    %          - J2000.0 Dec of the position [deg].
    %          - Size of the square build window [pix].
    %          - Size of the square output window [pix], at most BuildSize.
    %          * ...,key,val,...
    %            'RefTable' - The grid of the reference images (see
    %                   pipeline.last.reference.buildRefGrid): columns RA,
    %                   Dec, PA, and optionally REFID and use. If empty,
    %                   then loaded from 'RefTableName'. Default is [].
    %            'RefTableName' - File of the grid table.
    %                   Default is 'LAST_RefIm_Grid_v3.mat'.
    %            'CellSize' - Size of a grid reference image [pix]. Default is 1716.
    %            'PixScale' - Pixel scale [arcsec]. Default is 1.25.
    % Output : - A structure with the fields:
    %            GridRefId - REFID of the grid cell (its row in the
    %                   table if the table has no REFID).
    %            WCS - AstroWCS of the build window.
    %            RefTable - One-row table of the build window for
    %                   buildRefImages ('RefTable'): RA, Dec (center),
    %                   RA1..RA4, Dec1..Dec4 (corners), PA.
    %            BuildSize, OutSize - The window sizes [pix].
    %            OutSec - [Xmin Xmax Ymin Ymax] of the output window in
    %                   the build window [pix].
    %            PosXY - [X Y] of the position in the build window [pix].
    %            Offset - [dX dY] integer offset of the build window in
    %                   the pixels of the grid cell image.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: W = pipeline.last.coadd.onDemandWindow(260.5709627, 58.8638455, 1716, 512);

    arguments
        RA(1,1) double
        Dec(1,1) double
        BuildSize(1,1) double {mustBeInteger, mustBePositive}
        OutSize(1,1) double {mustBeInteger, mustBePositive}
        Args.RefTable              = [];
        Args.RefTableName          = 'LAST_RefIm_Grid_v3.mat';
        Args.CellSize(1,1) double  = 1716;
        Args.PixScale(1,1) double  = 1.25;
    end
    RAD = 180./pi;
    if OutSize>BuildSize
        error('pipeline:last:coadd:onDemandWindow:size', 'The output window (%d pix) is larger than the build window (%d pix)', OutSize, BuildSize);
    end

    % the grid table (the file of buildRefGrid may hold the grid in a structure)
    Grid = Args.RefTable;
    if isempty(Grid)
        Grid = io.files.load2(Args.RefTableName);
        if isstruct(Grid) && isfield(Grid, 'LAST_RefIm_Grid')
            Grid = Grid.LAST_RefIm_Grid;
        end
    end
    Names = string(Grid.Properties.VariableNames);

    % the nearest cell among those used for references
    Use = true(height(Grid),1);
    if ismember("use", Names)
        Use = logical(Grid.use);
    end
    Dist = celestial.coo.sphere_dist_fast(RA./RAD, Dec./RAD, Grid.RA./RAD, Grid.Dec./RAD);
    Dist(~Use) = Inf;
    [~, Icell] = min(Dist);
    W.GridRefId = Icell;
    if ismember("REFID", Names)
        W.GridRefId = double(Grid.REFID(Icell));
    end
    PA = 0;
    if ismember("PA", Names)
        PA = Grid.PA(Icell);
    end

    % the cell projection, as in buildRefImages, and the pixel of the position in it
    CellWCS = AstroWCS.buildSimpleWCS(Grid.RA(Icell), Grid.Dec(Icell), 'Naxis1',Args.CellSize, 'Naxis2',Args.CellSize, ...
                                      'PA',PA./RAD, 'PixScale',Args.PixScale);
    [Xc, Yc] = CellWCS.sky2xy(RA, Dec, 'InUnits','deg');

    % the build window: the same projection, shifted by whole pixels so that its
    % central pixel is the pixel of the position
    Center   = floor(BuildSize./2) + 1;
    W.Offset = [round(Xc), round(Yc)] - Center;
    W.WCS    = AstroWCS.buildSimpleWCS(Grid.RA(Icell), Grid.Dec(Icell), 'Naxis1',BuildSize, 'Naxis2',BuildSize, ...
                                       'PA',PA./RAD, 'PixScale',Args.PixScale);
    W.WCS.CRPIX = CellWCS.CRPIX - W.Offset;
    W.PosXY  = [Xc, Yc] - W.Offset;

    % the output window, centered on the same pixel
    Low      = Center - floor(OutSize./2);
    W.OutSec = [Low, Low+OutSize-1, Low, Low+OutSize-1];
    W.BuildSize = BuildSize;
    W.OutSize   = OutSize;

    % the build window for buildRefImages: center and corners at the image
    % edges, in the order of buildRefGrid (+X,+Y), (+X,-Y), (-X,-Y), (-X,+Y)
    [CenRA, CenDec]   = W.WCS.xy2sky((BuildSize+1)./2, (BuildSize+1)./2, 'OutUnits','deg');
    [CornRA, CornDec] = W.WCS.xy2sky([BuildSize; BuildSize; 0; 0] + 0.5, [BuildSize; 0; 0; BuildSize] + 0.5, 'OutUnits','deg');
    W.RefTable = table(CenRA, CenDec, CornRA(1), CornDec(1), CornRA(2), CornDec(2), CornRA(3), CornDec(3), CornRA(4), CornDec(4), PA, ...
                       'VariableNames',{'RA','Dec','RA1','Dec1','RA2','Dec2','RA3','Dec3','RA4','Dec4','PA'});
end
