function [PixLon, PixLat] = pix2ang(Nside, Pix, Args)
    % Return the lon/lat of the centers of the healpix pixels given their index.
    % Input  : - Nside (scalar), up to 2^29.
    %          - An array of pixel indices. int64 and uint64 are passed
    %            to the mex as is (exact for any Nside); double is exact
    %            for Nside up to 2^24; other numeric types are converted
    %            to double. Invalid indices (negative, >= 12*Nside^2,
    %            non-integer) return NaN.
    %          * ...,key,val,...
    %            'Type' - 'nested'|'ring'. Default is 'nested'.
    %            'CooUnits' - Output coordinates units. Default is 'rad'.
    %            'UniqueID' - True if pixel is unique ID. Default is false.
    % Output : - Column vector of longitudes.
    %          - Column vector of latitudes.
    % Compilation: mex CXXFLAGS="\$CXXFLAGS -fopenmp" LDFLAGS="\$LDFLAGS -fopenmp" pix2ang_nested.cpp
    %              mex CXXFLAGS="\$CXXFLAGS -fopenmp" LDFLAGS="\$LDFLAGS -fopenmp" pix2ang_ring.cpp
    % Author : Eran Ofek (2024 Sep), A.M. Krassilchtchikov (Nov 2026)
    % Example: [Lon, Lat] = celestial.healpix.pix2ang(16, 197)
    %          [Lon, Lat] = celestial.healpix.pix2ang(2^29, bitshift(uint64(12),58)-1)

    arguments
        Nside
        Pix
        Args.Type     = 'nested';
        Args.CooUnits = 'rad';    
        Args.UniqueID = false;
    end

    if Args.UniqueID
        [~,Pix] = celestial.healpix.uniqueId2pix(Nside, Pix);
    end

    % The mex reads double, int64 and uint64 directly; other types are exact in double
    if ~(isa(Pix,'double') || isa(Pix,'int64') || isa(Pix,'uint64'))
        Pix = double(Pix);
    end

    switch Args.Type
        case 'nested'
            [PixLon, PixLat] = celestial.healpix.mex.pix2ang_nested(Nside, Pix); % Get longitude and latitude
        case 'ring'
            [PixLon, PixLat] = celestial.healpix.mex.pix2ang_ring(Nside, Pix); % Get longitude and latitude
        otherwise
            error('Unknown Type option');
    end

    if ~strcmp(Args.CooUnits, 'rad')
        Factor = convert.angular('rad',Args.CooUnits);
        PixLon    = Factor.*PixLon;
        PixLat    = Factor.*PixLat;
    end
end
