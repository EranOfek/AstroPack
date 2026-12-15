function [UpixLow, Raster0] = pixCoversPolygon(Polygon, Args)
    % Find the healpix pixels in which the centres of the images overlapping a sky polygon may lie.
    %     Returns all the pixels (as UNIQ ids) at the DB resolution that touch a
    %     cone around the polygon centre, used to query images that may overlap
    %     the polygon footprint. The cone radius is the distance to the farthest
    %     polygon vertex, plus half the diagonal of the searched images, plus a
    %     margin, so that an image overlapping only a corner of the polygon is
    %     found at any declination (issue #1557).
    %     Also rasterizes the polygon at the raster resolution.
    % Input  : - A polygon as an [N x 2] matrix of [RA, Dec] vertices [deg].
    %          * ...,key,val,...
    %            'RA0' - Central RA of the polygon [deg]. If empty (or Dec0 is
    %                   empty), it is calculated from the polygon vertices.
    %                   Default is [].
    %            'Dec0' - Central Dec of the polygon [deg]. If empty (or RA0 is
    %                   empty), it is calculated from the polygon vertices.
    %                   Default is [].
    %            'RasterResolution' - Polygon rasterization resolution [arcsec].
    %                   Default is 3.
    %            'CropSize' - Size of the (square) images to be found [pix].
    %                   Default is 1716.
    %            'PixScale' - Pixel scale of these images [arcsec/pix].
    %                   Default is 1.25.
    %            'Margin' - Margin added to the cone radius [deg].
    %                   Default is 0.05.
    %            'NsideLow' - Nside of the output pixels (that of the DB image
    %                   table). Default is 2^8.
    % Output : - Column vector of the UNIQ ids of the pixels at NsideLow.
    %          - Rasterized healpix coverage of the polygon (pixel indices).
    % Author : A.M. Krassilchtchikov (2026 Jun)
    % Example: [UpixLow, Raster0] = celestial.healpix.pixCoversPolygon(P0, 'RA0',RA, 'Dec0',Dec);
    %
    arguments
        Polygon
        Args.RA0              = [];
        Args.Dec0             = [];
        Args.RasterResolution = 3;     % arcsec
        Args.CropSize         = 1716;  % pix
        Args.PixScale         = 1.25;  % arcsec/pix
        Args.Margin           = 0.05;  % deg
        Args.NsideLow         = 2^8;
    end

    RAD = 180/pi;

    % central coordinates: use the supplied values or the mean of the vertices
    if isempty(Args.RA0) || isempty(Args.Dec0)
        RA0  = mean(Polygon(:,1));
        Dec0 = mean(Polygon(:,2));
    else
        RA0  = Args.RA0;
        Dec0 = Args.Dec0;
    end

    % rasterize the polygon and find the healpix coverage
    [Raster0, ~] = celestial.healpix.mex.rasterize_polygon(Polygon, Args.RasterResolution,'arcsec');

    % the farthest centre of an image which still overlaps the polygon
    Rpoly  = max(celestial.coo.sphere_dist_fast(RA0/RAD, Dec0/RAD, Polygon(:,1)/RAD, Polygon(:,2)/RAD))*RAD;  % [deg]
    Rcrop  = Args.CropSize*Args.PixScale/3600/sqrt(2);                                                        % [deg]
    Radius = Rpoly + Rcrop + Args.Margin;

    % all the pixels that touch the cone, as UNIQ ids
    UpixLow = celestial.healpix.mex.coneSearch(Args.NsideLow, RA0, Dec0, Radius, 'inclusive');
    UpixLow = celestial.healpix.pix2uniqueId(Args.NsideLow, UpixLow(:));
end
