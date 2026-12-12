function [OutLong,OutLat,TotRot]=convert_coo(Long,Lat,InCooType,OutCooType,JD,ObsCoo)
% Convert between different coordinates
% Package: celestial.coo
% Description: General coordinate convertor. Convert/precess
%              coordinate from/to Equatorial/galactic/Ecliptic
%              coordinates.
% Input  : - Matrix of longitudes [rad].
%          - Matrix of latitudes [rad].
%          - Type of input coordinates.
%            'J####.#' - equatorial, mean equinox of date
%            (default 'j2000.0'). [Julian years].
%            't####.#' - equatorial, true equinox of date
%            'tdate' - Equinox of provided JD.
%            'g','gal','galactic' - galactic.
%            'S' - Super galactic.
%            'c' - CMB dipole (see rotm_coo.m for details)
%            'e','ec','ecl','ecliptic' - Ecliptic with J2000.0 equinox.
%            'h','hor','azalt' - horizontal coordinates: NOT SUPPORTED,
%            stops with an error (the results were wrong). Use
%            celestial.coo.radec2azalt (with 'OutEquinoxJD') or
%            celestial.coo.azalt2hadec instead.
%          - Type of outpt coordinates.
%            Like input. Default is 'g'.
%          - JD (for 'tdate'). Default is now.
%          - Not used (was the observatory position for horizontal
%            coordinates).
% Output : - Matrix of output longitude [rad].
%          - Matrix of output latitude [rad].
%          - Total rotation matrix.
% Tested : Matlab 2019b                    Feb 2020
%    URL : http://weizmann.ac.il/home/eofek/matlab/
% Example: [Lon,Lat,RM]=celestial.coo.convert_coo(rand(10,4),rand(10,4),'J2000.0','e')
%          [Lon,Lat]=celestial.coo.convert_coo(1.1,-0.2,'J2000.0','J2015.4')
% Reliable: 1
%--------------------------------------------------------------------------

RAD = 180./pi;
HorizMsg = ['convert_coo: horizontal coordinates (''h'',''hor'',''azalt'') are not supported. ',...
            'Use celestial.coo.radec2azalt(JD,RA,Dec,''GeoCoo'',[Lon Lat],''OutEquinoxJD'',JD) ',...
            'for RA/Dec to Az/Alt, or celestial.coo.azalt2hadec for Az/Alt to HA/Dec.'];

if (nargin<6)
    ObsCoo = [];
    if nargin<5
        JD = celestial.time.julday;
        if nargin<4
            OutCooType = 'g';
            if nargin<3
                InCooType  = 'J2000.0';
            end
        end
    end
end


if isempty(Long)
    OutLong = [];
    OutLat  = [];
    TotRot  = [];
else

    switch lower(InCooType)
        case 'tdate'
            InCooType = sprintf('t%8.3f',convert.time(JD,'JD','J'));
    end
    switch lower(OutCooType)
        case 'tdate'
            OutCooType = sprintf('t%8.3f',convert.time(JD,'JD','J'));
    end
    
    
    LenInType  = length(InCooType);
    LenOutType = length(OutCooType);
    
    if ischar(InCooType)
       if (LenInType>1)
          InEquinox  = str2double(InCooType(2:LenInType));
          InEquinoxJD = 2451545.5 + 365.25.*(InEquinox - 2000);
          InCooType  = InCooType(1);
       end
    else
        error('InCooType must be a string');
    end
    
    if ischar(OutCooType)
       if (LenOutType>1)
          OutEquinox = str2double(OutCooType(2:LenOutType));
          OutEquinoxJD = 2451545.5 + 365.25.*(OutEquinox - 2000);
          OutCooType  = OutCooType(1);
       end
    else
        error('OutCooType must be a string');
    end
    
    
    
    
    
    RotM1 = diag([1 1 1]);
    
    % calculate the first rotation matrix
    switch lower(InCooType)
        case {'t','j'}
            if (InEquinox~=2000.0)
                % precess coordinates to J2000.0
                switch lower(InCooType)
                    case {'j'}
                        % mean equinox ...
                        RotM1 = celestial.coo.rotm_coo('p',InEquinoxJD);
                    case {'t'}
                        % true equinox ...
                        RotM1 = celestial.coo.rotm_coo('pd',InEquinoxJD);
                    otherwise
                        error('Illegal InCooType');
                end
            end
        case {'g'}
            % convert to Equatorial J2000.0
            RotM1 = celestial.coo.rotm_coo('G',2451545.5);
        case {'s'}
            % convert to Equatorial J2000.0
            RotM1 = celestial.coo.rotm_coo('G',2451545.5)*celestial.coo.rotm_coo('SGg');
        case {'c'}
            % convert to Equatorial
            error('not implemented')
        case {'e'}
            % convert to Equatorial J2000.0
            RotM1 = celestial.coo.rotm_coo('E',2451545.5);
        case {'h','a'}
            % horizontal input was converted without precession to J2000.0
            error(HorizMsg);
        otherwise
            error('Unknown input coordinaytes type');
    end
    
    RotM2 = diag([1 1 1]);
    % calculate the second rotation matrix
    switch lower(OutCooType)
        case {'j','t'}
            if (OutEquinox~=2000.0)
                % precess coordinates from J2000.0
                switch lower(OutCooType)
                    case {'j'}   
                        % mean equinox ...
                        RotM2 = celestial.coo.rotm_coo('P',OutEquinoxJD);
                    case {'t'}   
                        % true equinox ...
                        RotM2 = celestial.coo.rotm_coo('Pd',OutEquinoxJD);
                    otherwise
                        error('Illegal OutCooType');
                end           
            end
        case {'g'}
            % convert to galactic
            RotM2 = celestial.coo.rotm_coo('g',2451545.5);
         case {'s'}
            % convert to Super galactic
            RotM2 = celestial.coo.rotm_coo('gSG')*celestial.coo.rotm_coo('g',2451545.5);
         case {'c'}
            % convert to CMB dipole
            error('not implemented')
         case {'e'}
            % convert to ecliptic
            RotM2 = celestial.coo.rotm_coo('e',2451545.5);
         case {'h','a'}
            % horizontal output was computed before the input rotation and
            % without precession to the date
            error(HorizMsg);
         otherwise
            error('Unknown output coordinaytes type');
    end
    
    % convert coordinates to direction cosines
    SizeLong = size(Long);
    SizeLat  = size(Lat);
    [CX,CY,CZ] = celestial.coo.coo2cosined(Long(:),Lat(:));
    InCosDir = [CX(:), CY(:), CZ(:)];
    
    
    % rotate coordinates
    TotRot = RotM2*RotM1;
    OutCosDir = TotRot*[InCosDir.'];
    
    % convert coordinates from direction cosines
    [OutLong,OutLat] = celestial.coo.cosined2coo(OutCosDir(1,:),OutCosDir(2,:),OutCosDir(3,:));
    
    F0 = OutLong(:,1)<0;
    OutLong(F0) = 2.*pi + OutLong(F0);
    
    OutLong = reshape(OutLong,SizeLong);
    OutLat  = reshape(OutLat,SizeLat);
    
end

