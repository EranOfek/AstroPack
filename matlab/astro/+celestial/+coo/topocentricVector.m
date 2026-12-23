function [G, Gdot] = topocentricVector(JD_UT1, GeoPos, Args)
    % Calculate the topocentric vector of an observer.
    % Input  : - JD in UT1 time system.
    %          - Geodetic position. If [], then assume geocentric position
    %            and return zeros. Otherwise should be [Long, Lat, Height]
    %            in [rad, rad, m]. Default is [].
    %          * ...,key,val,...
    %            'RefEllipsoid' - Reference ellipsoid. Default is 'WGS84'.
    %            'Convert2ecliptic' - A logical indicating if to convert
    %                   the results to eclitic coordinates (J2000 ecliptic
    %                   for 'J2000', true ecliptic of date for 'date').
    %                   Otherwise, the output is in equatorial coordinates.
    %            'Equinox' - Equinox of output: 'date' | 'J2000'.
    %                   Default is 'date'.
    %            'OutUnits' - Output units. Default is 'm'.
    %            'TimeOutUnits' - Time output units for velocity.
    %                   Default is 's'.
    %            'Xp' - The angle of the celestial ephemeris pole of the
    %                   Earth with respect to the terrestial pole [rad].
    %                   Along longitude 0. Default is [].
    %            'Yp' - Like Xp but for long of 270 (East). Default is [].
    % Output : - The position vector of the topocentric observer relative
    %            to the Earth center.
    %          - The radius vector time derivative.
    % Author : Eran Ofek (Sep 2021)
    % Example: G = celestial.coo.topocentricVector(celestial.time.julday([21 3 2000]), [35 32 0]./RAD)
    
    arguments
        JD_UT1
        GeoPos                              = [];  % [] - geocentric ; [rad, rad, m] - topocentric
        Args.RefEllipsoid                   = 'WGS84';
        Args.Convert2ecliptic logical       = false; 
        Args.Equinox                        = 'date';  % 'date' | 'J2000'
        Args.OutUnits                       = 'm';
        Args.TimeOutUnits                   = 's';
        Args.Xp                             = [];
        Args.Yp                             = [];
    end
   
    if isempty(GeoPos)
        G    = zeros(3,1);
        Gdot = zeros(3,1);
    else
    
        switch lower(Args.Equinox)
            case 'date'
                IsJ2000 = false;
            case 'j2000'
                IsJ2000 = true;
            otherwise
                error('Unknown Equinox option');
        end

        W    = 7.2921151467e-5;  % [rad/s]
        N    = numel(JD_UT1);
        G    = zeros(3,N);
        Gdot = zeros(3,N);

        [~,GeocCart] = celestial.earth.geod2geoc(GeoPos, Args.RefEllipsoid);
        if ~isempty(Args.Xp) && ~isempty(Args.Yp)
            RotXY = tools.math.geometry.rotm(-Args.Yp,1)*tools.math.geometry.rotm(-Args.Xp,2);
        else
            RotXY = diag(ones(1,3));
        end
        PosEarth = RotXY*GeocCart.';

        for I=1:1:N
            LAST = celestial.time.lst(JD_UT1(I), 0, 'a');     % calculate app. sidereal time at Greenwich
            LAST = LAST.*2.*pi;             % convert to radians

            % rotation from the true equator and equinox of date to the
            % output frame: first precession+nutation, then the ecliptic.
            % (UT1 instead of TT changes the matrix by <1e-4 arcsec)
            RotOut = diag(ones(1,3));
            if IsJ2000
                RotOut = celestial.coo.rotm_coo('pd', JD_UT1(I));
            end
            if Args.Convert2ecliptic
                if IsJ2000
                    RotOut = celestial.coo.rotm_coo('e')*RotOut;
                else
                    % true obliquity of date
                    Nut    = celestial.convert.nutation(JD_UT1(I));
                    Obl    = celestial.coo.obliquity(JD_UT1(I)) + Nut(2);
                    RotOut = tools.math.geometry.rotm(-Obl,1);
                end
            end

            RotMat = tools.math.geometry.rotm(LAST,3);   % and not -LAST !!!
            G(:,I) = RotOut*RotMat*PosEarth;

            if nargout>1
                RotRot    = [-sin(LAST), -cos(LAST), 0; cos(LAST), -sin(LAST), 0; 0, 0, 0];
                Gdot(:,I) = W.*RotOut*RotRot*PosEarth;  % [m/s]
            end
        end

        if nargout>1
            Gdot = convert.length('m',Args.OutUnits, Gdot);
            Gdot = convert.timeUnits(Args.TimeOutUnits, 's', Gdot);  % divide by time
        end

        G = convert.length('m',Args.OutUnits, G);
        
    end
end

