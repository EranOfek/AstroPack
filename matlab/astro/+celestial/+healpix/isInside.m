function IsInside = isInside(NSide, Index, Lon, Lat, Args)
    % Check if given points (Lon, Lat) are inside specified HEALPix pixels
    %   A point is inside a pixel if celestial.healpix.ang2pix assigns it
    %   to that pixel (exact, including points on pixel edges, which are
    %   assigned by the HEALPix rule).
    % Input  : - NSide (HEALPix resolution parameter), scalar, up to 2^29.
    %          - HEALPix pixel index (0-based). Either a scalar (all points
    %            are tested against the same pixel), or an array with the
    %            same number of elements as Lon (one pixel per point).
    %            May be double, int64 or uint64; pass an integer class for
    %            NSide > 2^24, where doubles cannot hold all indices exactly.
    %          - Array of Longitude (default radians).
    %          - Array of Latitudes (default radians).
    %          * ...,key,val,...
    %            'Type' - 'nested'|'ring'. Default is 'nested'.
    %            'CooUnits' - Input coordinates units. Default is 'rad'.
    % Output : - An array of logical flags (size of Lon) indicating if the
    %            coordinates are inside the corresponding HEALPix pixel.
    % Author : Eran Ofek (Sep 2024), A.M. Krassilchtchikov (Nov 2026)
    % Example: celestial.healpix.isInside(16,197,1,1,'Type','nested')
    %          celestial.healpix.isInside(16,[197 31],[1 1],[1 1])

    arguments
        NSide(1,1)
        Index
        Lon
        Lat
        Args.Type     = 'nested';
        Args.CooUnits = 'rad';
    end

    if ~isscalar(Index) && numel(Index)~=numel(Lon)
        error('Index must be a scalar or have the same number of elements as Lon');
    end
    if numel(Lon)~=numel(Lat)
        error('Lon and Lat must have the same number of elements');
    end

    % pixel indices of the points (int64)
    Pix = celestial.healpix.ang2pix(NSide, Lon(:), Lat(:), 'Type',Args.Type, 'CooUnits',Args.CooUnits);

    % convert the requested indices to int64; invalid ones (non-integer,
    % non-finite, negative, too large) become -1 and match no point
    Index = Index(:);
    if isinteger(Index)
        Valid = Index >= 0 & Index <= intmax('int64');
        Index64 = int64(Index);
    else
        Valid = isfinite(Index) & Index >= 0 & Index == round(Index);
        Index64 = int64(Index);
    end
    Index64(~Valid) = -1;

    IsInside = reshape(Pix == Index64, size(Lon));
end
