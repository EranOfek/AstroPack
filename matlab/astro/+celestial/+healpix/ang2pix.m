function [Pix] = ang2pix(Nside, Lon, Lat, Args)
    % Convert lon/lat to the index of the nearest healpix pixel.
    % Input  : - Nside. An integer between 1 and 2^29; a power of 2 for
    %            'nested'.
    %          - Array of longitude.
    %          - Array of latitude.
    %          * ...,key,val,... 
    %            'Type' - 'nested'|'ring'. Default is 'nested'.
    %            'CooUnits - Units of input coordinates. Default is 'rad'.
    %            'UniqueID' - A logical flag indicating if to return a
    %                   unique ID (using celestial.healpix.pix2uniqueId).
    %                   Default is false.
    % Output : - Array of healpix pixel indices (int64)
    % Compliation: mex CXXFLAGS="\$CXXFLAGS -fopenmp" LDFLAGS="\$LDFLAGS -fopenmp" ang2pix_nested.cpp
    %              mex CXXFLAGS="\$CXXFLAGS -fopenmp" LDFLAGS="\$LDFLAGS -fopenmp" ang2pix_ring.cpp
    % Author : Eran Ofek (2024 Sep), A.M. Krassilchtchikov (Nov 2026)
    % Example: Pix=celestial.healpix.ang2pix(16,1,1)

    arguments
        Nside
        Lon
        Lat
        Args.Type      = 'nested';
        Args.CooUnits  = 'rad';

        Args.UniqueID logical  = false;
    end

    % the mex functions read the coordinates as double;
    % convert before the unit conversion to keep precision
    if ~isa(Lon,'double')
        Lon = double(Lon);
    end
    if ~isa(Lat,'double')
        Lat = double(Lat);
    end

    if ~strcmp(Args.CooUnits, 'rad')
        Factor = convert.angular(Args.CooUnits,'rad');
        Lon    = Factor.*Lon;
        Lat    = Factor.*Lat;
    end
    
    % wrap longitude to [0 2pi]
    Lon = mod(Lon,2.*pi);

    switch Args.Type
        case 'nested'
            [Pix] = celestial.healpix.mex.ang2pix_nested(Nside, Lon, Lat);
        case 'ring'
            [Pix] = celestial.healpix.mex.ang2pix_ring(Nside, Lon, Lat);
        otherwise
            error('Unknown Type option');
    end

    if Args.UniqueID
        Pix = celestial.healpix.pix2uniqueId(Nside, Pix);
    end

end
