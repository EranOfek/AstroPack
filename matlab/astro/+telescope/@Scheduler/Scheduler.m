% celestial.Targets class
%       Containers for astronomical targets.
%       Including visibility and scheduling
%       


% Examples:
%
%   S = telescope.Scheduler;
%   S.generateRegularGrid;
%   S.insertColList('Priority',1)
%   
%   % some getters
%   S.RA
%   S.Dec
%   S.TotalExpTimei
%   S.LST
%   S.Alt
%   S.EclLon
%   S.GalLat
%   S.GalExt
%   ...
%   S.moonDist
%   S.sun
%   S.sphere_dist(1,1)
%   ...
%
%   S.isVisible
%   S.leftVisibilityTime
%
%   % example for target selection and observations
%   JD = 2451545.5;  % In real time JD should be []
%   S.initNightCounter;  % init NightCounter (set to 0 at begining of night)
%   W = S.weight(JD)
%   IsV = S.isVisible(JD);
%   Priority = W.*IsV
%   % Instead:
%   % select target for observation
%   [TargetInd, Priority, Tbl, Struct] = S.selectTarget(JD);
%
%   % update counters and LastJD
%   S.increaseCounter(TargetInd)
%
%   % simulations
%   S.simulate
%
%   % collect all visible fields during some night:
%   JD = 2451545; FracDay=(0.01:0.01:1); Nfd= numel(FracDay);
%   Flag=false(1784,1);for Ifd=1:Nfd, Fnow=S.isVisible(JD+FracDay(Ifd)); Flag=Flag | Fnow; end
%
%   Setting fields:
%{ 
   S=telescope.Scheduler;
   S.generateRegularGrid;
   [~,MinHA1,MaxHA1,F]=S.setMinMaxHA1(40,2.5./24);
   NightlyCadence = (abs(MinHA1).*2.*24 - 1)./3;
   NightlyCadence(isnan(NightlyCadence)) = 1;
   S.List.Catalog.MinAlt       = 40.*ones(S.Ntarget,1);
   S.List.Catalog.NightCadence = NightlyCadence;
   S.List.Catalog.NightCadenceRiseTime = 0.001.*ones(S.Ntarget,1);
   S.List.Catalog.MaxNightN    = 3.*ones(S.Ntarget,1);
   S.List.Catalog.MinHA1       = MinHA1;
   S.List.Catalog.MaxHA1       = MaxHA1;
   Flux=readtable('lastID_flux.csv');
   FluxA = zeros(S.Ntarget,1);
   FluxA(Flux.ID) = Flux.Bfluxtot;
   Fgal = abs(S.GalLat)>30;
   Fdec = S.Dec<-40;
   Fsel1 = FluxA>0.2;
   Fsel2 = FluxA>1;
   S.List.Catalog.BasePriority(Fgal)  = S.List.Catalog.BasePriority(Fgal)+0.05;
   S.List.Catalog.BasePriority(Fsel1) = S.List.Catalog.BasePriority(Fsel1)+0.05;
   S.List.Catalog.BasePriority(Fsel2) = S.List.Catalog.BasePriority(Fsel2)+0.05;
   S.List.Catalog.BasePriority(Fdec)  = 0;
%}






classdef Scheduler < Component
    
    properties 
        ListName 
        JD
        List AstroCatalog
        Ntarget        = 0;
        Ncol           = 0;
        % units deg/days
        Defaults       = struct('MinAlt',15, 'MaxAlt',90+eps, 'MaxHA',120,...
                                'MountNum',NaN,...
                                'Nexp',20, 'ExpTime',20,...
                                'BasePriority', 0.1,...
                                'Priority', 0.1,...
                                'NightCounter',0, 'MaxNightN', 8, 'LastMaxNightReset', 0,...
                                'GlobalCounter',0, 'MaxCounter',Inf,...
                                'LastJD',0,...
                                'CadenceMethod', 1,...
                                'StartJD',0, 'StopJD',Inf,...
                                'Cadence',0.7, 'WeightHigh',1.1, 'WeightLow',1.0, 'CadenceRiseTime',0.2, 'WeightDecayTime',10,...
                                'NightCadence',1./24, 'NightWeightHigh',1.5, 'NightWeightLow',1.4, 'NightCadenceRiseTime',0.005, 'NightWeightDecayTime',-100,...
                                'MinMoonDist',-1,...
                                'MinVisibility',2./24,...
                                'ExtraPriorityHA',0.1, 'MinHA1',-2./24, 'MaxHA1', -1./24);
                            % MaxNightCounter - is not used - remove 
                            % MountNum - if NaN, can assign to any mount.
                            %          - if number then assign only to the
                            %          requested mount number.
                            % [MinHA1, MaxHA1] - HA range in which ast obs of night
                            % will get ExtraPriorityHA

        MaxSunAlt         = -11.5;
        MinSunDist        = 30;
        CadenceMethodMap  = {"periodic", "continous", "cycleAllNonZero"}
        %CadenceArgs      = 
        AltConstraints  = [0 15; 90 15; 180 15; 270 15; 360 15];
        MountAltConstraints  = [];
        
        MoonConstraints = [0 0; 0.1 1; 0.2 1; 0.3 1; 0.4 2; 0.5 3; 0.6 5;0.7 10;0.8 15; 0.9 30; 1.0 30];
        
        
        % boost priority to ecliptic/galactic latitude

        UseRealTime logical = true;
        
    end
    
    properties
        
        GeoPos                     = [35.041201 30.053014 415];  %
       
        FileName                   = [];
        
    end
    
    properties (Hidden)
        RA
        Dec
        
        NightVisibility
        NightSunSet    = [];
        NightSunRise   = [];
        TimeRes        = 5./1440;
    end
    
    properties (Dependent, Hidden)
        TotalExpTime
        FieldName
        LST
        HA
        EclLon
        EclLat
        GalLon
        GalLat
        Az
        Alt
        AirMass
        ParAng
        GalExt
        SunAz
        SunAlt
        MoonAz
        MoonAlt
        MoonPhase
    end
        
        
    
    
    properties (Hidden)
        ColRA  = 'RA';
        ColDec = 'Dec';
        ColFieldName = 'FieldName';
        
        ColKeep = {'Priority','NightCounter','GlobalCounter','LastJD'}; 
    end
    
    methods % constructor
        function Obj = Scheduler(FileName)
            % Constructor for Targets
            % Input  : - If not given and the FileName property is empty
            %            then will return an empty Targets
            %            object. Otherwise, this, or the FileName property,
            %            is the file name to load.
            %            The file may contain a matlab Targets object.
            % Output : - A Targets object.
            % Author : Eran Ofek (Jan 2022)
            % Example: T=celestial.Targets
            %           
            %          T=celestial.Targets;
            %          T.generateTargetList('last');
            %          T.write('try1.mat')
            %          T=celestial.Targets('try1.mat');
            %          !rm try1.mat
            
            arguments
                FileName = [];
            end
            
            if ~isempty(FileName)
                Obj.FileName = FileName;
            end
            
            if isempty(FileName)
                % return empty object
                
            else
                Tmp = io.files.load2(Obj.FileName);
                if isa(Tmp, 'telescope.Scheduler')
                    Obj = Tmp;
                elseif isa(Tmp, 'table')
                    Obj.List = AstroCatalog;
                    Obj.List.Catalog = Tmp;
                elseif isa(Tmp, 'AstroCatalog')
                    Obj.List = Tmp;
                else
                    error('Unknown file option');
                end
            end
            
            % give a Syslog name (is there an MsgLogger argument for doing
            %  that directly in the property definition?
            % the Syslog object exists only with the Instrument Control Toolbox
            if ~isempty(Obj.Logger.Syslog)
                Obj.Logger.Syslog.ProgName = "target-scheduler";
            end

            Obj.Logger.msgLog(LogLevel.Info, "Scheduler initialized");
        end
    end
    
    methods % setters/getters
        function set.List(Obj,Tbl)
            % Setter for List
           
%             if istable(Tbl)
%                 Tmp = AstroCatalog;
%                 Tmp.Catalog = Tbl;
%                 Tbl = Tmp;
%             end
            
            Obj.List = Tbl;
            
            if Obj.List.isColumn(Obj.ColRA)
                Obj.RA   = Obj.List.getCol(Obj.ColRA);
            end
            if Obj.List.isColumn(Obj.ColDec)
                Obj.Dec  = Obj.List.getCol(Obj.ColDec);
            end
            % TotalExpTime is a dependent property
            %if Obj.List.isColumn('ExpTime') && Obj.List.isColumn('Nexp')
            %    Val = Obj.List.getCol('ExpTime').*Obj.List.getCol('Nexp');
            %    
            %    if numel(unique(Val))==1
            %        Obj.TotalExpTime = Val(1);
            %    else
            %        Obj.TotalExpTime = Val;
            %    end
            %end
            % set Ntarget
            [Nt,Nc]     = Obj.List.sizeCatalog;
            Obj.Ntarget = Nt;
            Obj.Ncol    = Nc;

            % delete info from affected properties:
            Obj.RA  = [];
            Obj.Dec = [];
        end
        
        function Val=get.FieldName(Obj)
            % Getter for FieldName
            
            Val = Obj.List.Catalog.(Obj.ColFieldName);
        end
        
        function Val=get.JD(Obj)
            % Getter for JD property
            
            if Obj.UseRealTime
                Val = celestial.time.julday;
            else
                Val = Obj.JD;
            end
        end
        
        function Val=get.RA(Obj)
            % getter for RA Dependent property
            
            if isempty(Obj.List.Catalog)
                Val = [];
            else
                Val = Obj.List.Catalog.(Obj.ColRA); 
            end
               
        end
        
        function Val=get.Dec(Obj)
            % getter for Dec Dependent property
            
            if isempty(Obj.List.Catalog)
                Val = [];
            else
                Val = Obj.List.Catalog.(Obj.ColDec); 
            end
            
        end
        
        function Val=get.LST(Obj)
            % Getter for LST - Return LST [deg]
            
            RAD = 180./pi;
            Val     = celestial.time.lst(Obj.JD, Obj.GeoPos(1)./RAD, 'm').*360;  % [deg]
        end
        
        function Val=get.HA(Obj)
            % Getter for HA [deg] (-180 to 180 deg range)
        
            Val       = Obj.LST - Obj.RA;
           
            Val       = mod(Val,360);
            I180      = find(Val>180);
            Val(I180) = Val(I180) - 360;
           
        end
            
            
        function Val=get.EclLon(Obj)
            % getter for EclLon Dependent property
           
            OutCoo = celestial.coo.coco([Obj.RA, Obj.Dec],'j2000.0','e','d','d');
            Val    = OutCoo(:,1);
        end
        
        function Val=get.EclLat(Obj)
            % getter for EclLat Dependent property
           
            OutCoo = celestial.coo.coco([Obj.RA, Obj.Dec],'j2000.0','e','d','d');
            Val    = OutCoo(:,2);
        end
        
        function Val=get.GalLon(Obj)
            % getter for GalLon Dependent property
           
            OutCoo = celestial.coo.coco([Obj.RA, Obj.Dec],'j2000.0','g','d','d');
            Val    = OutCoo(:,1);
        end
        
        function Val=get.GalLat(Obj)
            % getter for GalLat Dependent property
           
            OutCoo = celestial.coo.coco([Obj.RA, Obj.Dec],'j2000.0','g','d','d');
            Val    = OutCoo(:,2);
        end
       
        function Val=get.Az(Obj)
            % getter for Az Dependent property
           
            [Az, ~, ~, ~] = celestial.coo.radec2azalt(Obj.JD, Obj.RA,Obj.Dec,'GeoCoo',Obj.GeoPos(1:2), 'InUnits','deg','OutUnits','deg','LSTType','m');
            Val = Az;
        end
        
        function Val=get.Alt(Obj)
            % getter for Alt Dependent property
           
            [~, Alt, ~, ~] = celestial.coo.radec2azalt(Obj.JD, Obj.RA,Obj.Dec,'GeoCoo',Obj.GeoPos(1:2), 'InUnits','deg','OutUnits','deg','LSTType','m');
            Val = Alt;
        end
        
        function Val=get.AirMass(Obj)
            % getter for AirMass Dependent property
           
            [~, ~, AM, ~] = celestial.coo.radec2azalt(Obj.JD, Obj.RA,Obj.Dec,'GeoCoo',Obj.GeoPos(1:2), 'InUnits','deg','OutUnits','deg','LSTType','m');
            Val = AM;
        end
        
        function Val=get.ParAng(Obj)
            % getter for ParAng Dependent property
           
            [~, ~, ~, ParAng] = celestial.coo.radec2azalt(Obj.JD, Obj.RA,Obj.Dec,'GeoCoo',Obj.GeoPos(1:2), 'InUnits','deg','OutUnits','deg','LSTType','m');
            Val = ParAng;
        end
        
        function Val=get.GalExt(Obj)
            % Getter for dependent property GalExt (return E(B-V) [mag]
            
            RAD = 180./pi;
            Val = astro.extinction.sky_ebv(Obj.RA./RAD, Obj.Dec./RAD,'eq');
        end
        
        
        function Val=get.TotalExpTime(Obj)
            % Getter for TotalExpTime
            
            if Obj.List.isColumn('ExpTime') && Obj.List.isColumn('Nexp')
                Val = Obj.List.getCol('ExpTime').*Obj.List.getCol('Nexp');
            else
                Val = nan(Obj.Ntarget,1);
            end
        end

    end

    methods (Static)   % utilities
        function [RA,Dec]=radec2deg(RA, Dec)
            % Convert scalar coordinates (hms, sexagesimal, ddeg)  to deg.
            % Input  : - J2000 RA [H M S] or [deg] or sexagesimal.
            %          - J2000 Dec [Sign D M S] or [deg] or sexagesimal.
            % Output : - J2000 RA [deg].
            %          - J2000 Dec [deg].
            % Author : Eran Ofek (Jul 2024)
            % Example: telescope.Scheduler.radec2deg(1,1)
            
            RAD = 180./pi;
            
            if ~isnumeric(RA)
                RA = celestial.coo.convertdms(RA, 'SH', 'd');
            else
                if numel(RA)>1
                    RA = celestial.coo.convertdms(RA, 'H', 'd');
                else
                    %RA = RA;
                end
            end
            if ~isnumeric(Dec)
                Dec = celestial.coo.convertdms(Dec, 'SD', 'd');
            else
                if numel(Dec)>1
                    Dec = celestial.coo.convertdms(Dec, 'D', 'd');
                else
                    %Dec = Dec;
                end
            end
        end
    
        function HA = getHA(RA, JD, Long)
            % Calculate HA 
            % Input  : - RA [deg]
            %          - JD
            %          - Geodetic Longitude [deg].
            % Output : - HA [deg] (-180 to 180).
            % Author : Eran Ofek (Nov 2024)
            
            HA = celestial.convert.convert_ha(RA, JD, 'InUnits','deg',...
                                                      'OutUnits','deg',...
                                                      'Long',Long,...
                                                      'LongUnits','deg',...
                                                      'TypeLST','m',...
                                                      'OutRange','pi');
                                                  
        end
       
        function ObsArcLength=obsArcLength(Dec, Lat, AzAlt, Units, StepSize)
            % (Static) Calculate the observability arc-length given Dec, Lat and Az/Alt constraints.
            %   The visibility arc-length is the length of the arc from
            %   horizon to horizon given the horizon Az/Alt constraints.
            % Input  : - A vector of Declinations for which to calculate
            %            observability arc-length.
            %          - Observatory latitude.
            %          - A two column matrix of [Az, Alt] constraints.
            %          - Units. Default is 'deg'.
            %          - StepSize [deg]. Default is 1.
            % Output : - A vector of arc-length (same size as Dec).
            % Author : Eran Ofek (Oct 2025)
            % Example: S=telescope.Scheduler;                                      
            %          S.generateRegularGrid;
            %          S.populateMountAltConstraints(CMC);    

            arguments
                Dec
                Lat
                AzAlt
                Units    = 'deg';
                StepSize = 1;  % deg
            end
            HA = (-180:StepSize:(180-StepSize)).';
            Dec = Dec(:).';

            [Az, Alt] = celestial.coo.hadec2azalt(HA,Dec,Lat,Units);
            AltLimit = interp1(AzAlt(:,1), AzAlt(:,2), Az);
            ObsArcLength = sum(Alt>AltLimit, 1).*StepSize;
            % reshape to the same orientation of Dec
            ObsArcLength = reshape(ObsArcLength, size(Dec));

        end
    end
    
    
    methods % getter for coordinates and positions
        % X
        function varargout = azalt(Obj, JD)
            % Return targets Az/Alt/AirMass/ParAng
            % Input  : - Self.
            %          - JD. If empty, use object JD. Default is [].
            % Output : - Az [deg].
            %          - Alt [deg].
            %          - AirMass.
            %          - Paralactic Angle [deg].
            % Author : Eran Ofek (Jul 2024)
            % Example: S.azalt
            
            arguments
                Obj
                JD   = [];
            end
            if isempty(JD)
                JD = Obj.JD;
            end
            
            [varargout{1:nargout}] = celestial.coo.radec2azalt(JD, Obj.RA, Obj.Dec,'GeoCoo',Obj.GeoPos(1:2), 'InUnits','deg','OutUnits','deg','LSTType','m');
            %[Az, Alt, AirMass, ParAng] = celestial.coo.radec2azalt(JD, Obj.RA, Obj.Dec,'GeoCoo',Obj.GeoPos(1:2), 'InUnits','deg','OutUnits','deg','LSTType','m');
            
        end
        
        % X
        function [HA, LST] = halst(Obj, JD)
            % Return targets HA, LST
            % Input  : - Self.
            %          - JD. If empty, use object JD. Default is [].
            % Output : - HA [deg].
            %          - LST [deg].
            % Author : Eran Ofek (Jul 2024)
            % Example: S.halst
            
            arguments
                Obj
                JD   = [];
            end
            RAD = 180./pi;
            if isempty(JD)
                JD = Obj.JD;
            end
            
            LST = celestial.time.lst(JD, Obj.GeoPos(1)./RAD, 'm').*360;
            HA       = LST - Obj.RA;
            HA       = mod(HA,360);
            I180     = find(HA>180);
            HA(I180) = HA(I180) - 360;
           
        end
            
        % X
        function [SunAz, SunAlt, DSunAz, DSunAlt, SunRA, SunDec, EqOfTime]=sun(Obj, JD)
            % Return Sun position and Az/Alt derivatives
            % Input  : - Self.
            %          - Optional JD, if not given or empty, then use
            %            object JD.
            % Output : - Sun Az (equinox of date) [deg].
            %          - Sun Alt [deg].
            %          - dSunAz/dt [deg/s]
            %          - dSunAlt/dt [deg/s]
            %          - Sun RA (equinox of date) [deg].
            %          - Sun Dec [deg].
            %          - Equation of time [days].
            % Author : Eran Ofek (Jul 2024)
            % Example: [SunAz, SunAlt, DSunAz, DSunAlt, SunRA, SunDec, EqOfTime]=S.sun;
            
            arguments
                Obj
                JD    = [];
            end
            RAD     = 180./pi;
            SEC_DAY = 86400;
            
            if isempty(JD)
                JD = Obj.JD;
            end
            JD1 = JD + 1./SEC_DAY;
            
            
            [SunRA,SunDec,~,~,EqOfTime]=celestial.SolarSys.suncoo(JD, 'a');
            [SunAz, SunAlt] = celestial.coo.radec2azalt(JD, SunRA, SunDec,'GeoCoo',Obj.GeoPos(1:2), 'InUnits','rad', 'OutUnits','deg','LSTType','m');
            
            if nargout>2
                [SunRA1,SunDec1,~,~,~]=celestial.SolarSys.suncoo(JD1, 'a');

                EqOfTime = EqOfTime./1440;

                [SunAz1, SunAlt1] = celestial.coo.radec2azalt(JD1, SunRA, SunDec,'GeoCoo',Obj.GeoPos(1:2), 'InUnits','rad', 'OutUnits','deg','LSTType','m');

                DSunAz  = SunAz1 - SunAz;
                DSunAlt = SunAlt1 - SunAlt;

                SunRA  = SunRA.*RAD;
                SunDec = SunDec.*RAD;
            end

        end
        
        % ->
        function Dist=sphere_dist(Obj, RA, Dec)
            % Angular distance to a given position
            % Input  : - Self.
            %          - J2000 RA [H M S] or [deg] or sexagesimal.
            %          - J2000 Dec [Sign D M S] or [deg] or sexagesimal.
            % Output : Ang. distance to all targets [deg].
            % Author : Eran Ofek (Jul 2024)
            % Example: S.sphere_dist(100,20)
            %          S.sphere_dist([12 0 0],[-1 20 0 0])
            %          S.sphere_dist('06:00:00','+57:00:00');
            
            
            RAD = 180./pi;
            
            [RA, Dec] = telescope.Scheduler.radec2deg(RA, Dec);
            
            Dist = celestial.coo.sphere_dist_fast(RA./RAD, Dec./RAD, Obj.RA./RAD, Obj.Dec./RAD);
            Dist = Dist.*RAD;
            
        end
        
        % X
        function [MoonRA, MoonDec]=moonEqCoo(Obj, JD)
            % Return Moon RA/Dec
            % Input  : - Self.
            %          - JD. If empty, or not given, then use object JD.
            %            Default is [].
            % Output : - Moon RA (J2000) [deg].
            %          - Moon Dec (J2000) [deg].
            % Author : Eran Ofek (Jul 2024)
            % Example: S.moonEqCoo
            
            arguments
                Obj
                JD       = [];
            end
            RAD     = 180./pi;
            SEC_DAY = 86400;
            
            if isempty(JD)
                JD = Obj.JD;
            end
                        
            [MoonRA, MoonDec] = celestial.SolarSys.mooncool(JD, Obj.GeoPos(1:2), 'b');
            MoonRA  = MoonRA.*RAD;
            MoonDec = MoonDec.*RAD;
        end
        
        % X
        function [MoonAz, MoonAlt]=moonAzAlt(Obj, JD)
            % Return Moon Az/Alt
            % Input  : - Self.
            %          - JD. If empty use object JD.
            %            Default is empty.
            % Output : - Approximate Moon Az [deg]. (not precessed to eq.
            %            of date).
            %          - Approximate Moon Alt [deg].
            % Author : Eran Ofek (Jul 2024)
            % Example: [MoonRA, MoonDec] = S.moonAzAlt;
            
            arguments
                Obj
                JD   = [];
            end
            RAD     = 180./pi;
            SEC_DAY = 86400;
            
            if isempty(JD)
                JD = Obj.JD;
            end
        
            [MoonRA, MoonDec] = moonEqCoo(Obj, JD);
            [MoonAz, MoonAlt] = celestial.coo.radec2azalt(JD, MoonRA, MoonDec, 'GeoCoo',Obj.GeoPos(1:2), 'InUnits','deg','OutUnits','deg','LSTType','m');
            
        end
        
        % X
        function [MoonIllum, MoonPhase]=moonIllum(Obj, JD)
            % Return Moon phase and illumination fraction
            % Input  : - Self.
            %          - JD. If empty use object JD.
            %            Default is empty.
            % Output : - Moon illuminated fraction.
            %          - Moon pahse angle [deg].
            % Author : Eran Ofek (Jul 2024)
            % Example: [MoonRA, MoonDec] = S.moonIllum;
            
            arguments
                Obj
                JD   = [];
            end
            RAD     = 180./pi;
            
            if isempty(JD)
                JD = Obj.JD;
            end
            
            % Moon phase/illumination
            [MoonIllum, MoonPhase] = celestial.SolarSys.moon_illum(JD);
            MoonPhase = MoonPhase.*RAD;
            
        end
            
        % X
        function MoonDist=moonDist(Obj, JD)
            % Calculate Moon distance for all targets 
            % Input  : - Self.
            %          - JD. If empty use object JD.
            %            Default is [].
            % Output : - Vector angular distance between Moon and all
            %            targets.
            % Author : Eran Ofek (Jul 2024)
            % Example: DistMoon = S.moonDist;
            
            arguments
                Obj
                JD   = [];
            end
            RAD     = 180./pi;
            
            if isempty(JD)
                JD = Obj.JD;
            end
            
            [MoonRA, MoonDec] = moonEqCoo(Obj, JD);
            
            MoonDist = celestial.coo.sphere_dist_fast(MoonRA./RAD, MoonDec./RAD, Obj.RA./RAD, Obj.Dec./RAD);
            MoonDist = MoonDist.*RAD;
                        
        end
        
        % X
        function SunDist=sunDist(Obj, JD)
            % Calculate Sun distance for all targets 
            % Input  : - Self.
            %          - JD. If empty use object JD.
            %            Default is [].
            % Output : - Vector angular distance between Moon and all
            %            targets.
            % Author : Eran Ofek (Jul 2024)
            % Example: SunMoon = S.sunDist;
            
            arguments
                Obj
                JD   = [];
            end
            RAD     = 180./pi;
            
            if isempty(JD)
                JD = Obj.JD;
            end
            
            [~,~,~,~,SunRA, SunDec] = sun(Obj, JD);
                       
            SunDist = celestial.coo.sphere_dist_fast(SunRA./RAD, SunDec./RAD, Obj.RA./RAD, Obj.Dec./RAD);
            SunDist = SunDist.*RAD;
                        
        end
         
        % ->
        function [FlagCoo,FieldName] = cooInField(Obj, RA, Dec, Args)
            % Search for fields that contains a list of coordinates
            % Input  : - A celestial.targets object.
            %          - J2000 RA [H M S] or [deg] or sexagesimal.
            %          - J2000 Dec [Sign D M S] or [deg] or sexagesimal.
            %          * ...,key,val,...
            %            'HalfSize' - Half size of box to search around
            %                   each field. Default is [2.1 3.2] (deg).
            % Output : - A vector of logical indicating if the targets in
            %            the celestial.targets object contains one or the RA/Dec.
            %          - A string array of field names/IDs containin the
            %            coordinates.
            % Author : Eran Ofek (Mar 2023)
            % Example: S.cooInField(100,10);
            %          find(S.cooInField(352.59,1.88))
           
            arguments
                Obj
                RA     
                Dec    
                Args.HalfSize   = [2.1 3.2];  % deg
            end
            
            
            
            RAD = 180./pi;
            
            [RA, Dec] = telescope.Scheduler.radec2deg(RA, Dec);
            
            RA   = RA./RAD;
            Dec  = Dec./RAD;
            
            HalfSize  = Args.HalfSize./RAD;
            
            Nsrc = Obj.Ntarget; %Obj.List.sizeCatalog;
            FieldRA  = Obj.RA./RAD;
            FieldDec = Obj.Dec./RAD;
            FlagCoo  = false(Nsrc,1);
            for Isrc=1:1:Nsrc
                FlagCoo(Isrc) = celestial.coo.in_box(RA, Dec, [FieldRA(Isrc), FieldDec(Isrc)], HalfSize);
            end

            FieldName = Obj.List.Catalog.FieldName(FlagCoo);
            
        end
        
        function Flag=fieldsCoverHealpix(Obj, NSide, Pix, Args)
            % Given a list of healpix pixels, return the indices of target fields
            % that contains the healpix pixels.
            % Input  : - self.
            %          - NSide. If empty, then Pix is unique ID.
            %          - Healpix pixel or unique ID.
            %            Note that the function check the position of the
            %            healpix center, so you have to use pixel size
            %            which are much smaller than the field of view.
            %          * ...,key,val,...
            %            'Type' - Healpix type: 'nested'|'ring'.
            %                   Default is 'nested'.
            %            'HalfSize' - Assumed half size of fields
            %                   Default is [2.1 3.2] deg.
            % Output : - A vector of logical indicating if each target in
            %            scheduler list contains one of the healpix
            %            centers.
            % F=S.fieldsCoverHealpix(2.^16,[100;101;200])
            
            arguments
                Obj
                NSide
                Pix
                Args.Type       = 'nested';
                Args.HalfSize   = [2.1 3.2];  % deg
            end
            
            if isempty(NSide)
                % assume pix is unique id
                UID = Pix;
                [NSide, Pix] = celestial.healpix.pix2uniqueId(Pix);
            end
            
            [RA, Dec] = celestial.healpix.pix2ang(NSide, Pix, 'Type', Args.Type, 'CooUnits','deg');
            Ncoo = numel(RA);
            
            for Icoo=1:1:Ncoo
                if Icoo==1
                    Flag = cooInField(Obj, RA(Icoo), Dec(Icoo), 'HalfSize',Args.HalfSize);
                else
                    Flag = Flag & cooInField(Obj, RA(Icoo), Dec(Icoo), 'HalfSize',Args.HalfSize);
                end
            end
        end
        
        function ArcLength=getObsArcLength(Obj,MntNum)
            % Calculate the observability arc-length given Dec, Lat and Az/Alt constraints.
            %   The visibility arc-length is the length of the arc from
            %   horizon to horizon given the horizon Az/Alt constraints.
            %   The Alt constraints are taken per mount.
            % Input  : - self.
            %          - Optional mount. If [], use mount number from list.
            %            Default is [].
            % Output : - A column vector of arc-length [days].
            % Author : Eran Ofek (Oct 2025)
            % Example: S=telescope.Scheduler;  
            %          S.getObsArcLength;

            arguments
                Obj
                MntNum  = [];
            end

            Lat = Obj.GeoPos(2);

            Nt = Obj.Ntarget;
            ArcLength = nan(Nt,1);
            for It=1:1:Nt
                if isempty(MntNum)
                    Mnt = Obj.List.Catalog.MountNum(It);
                else
                    Mnt = MntNum;
                end
                Dec = Obj.List.Catalog.Dec(It);
                if isnan(Mnt)
                    ArcLength(It) = telescope.Scheduler.obsArcLength(Dec,Lat,Obj.AltConstraints)./360; % [days]
                else
                    TmpConst = Obj.MountAltConstraints(Mnt).Con;
                    TmpConst(:,2) = max(TmpConst(:,2), Obj.List.Catalog.MinAlt(It));
                    ArcLength(It) = telescope.Scheduler.obsArcLength(Dec,Lat,TmpConst)./360; % [days]
                end
            end
        end

        function [Obj, MinHA1, MaxHA1, FlagBad]=setMinMaxHA1(Obj, MinAlt, MinObsTime,SetHA1)
            % Set the MinHA1 and MaxH1 columns
            %   The setting is done based on the following criteria:
            %   The MinHA1 is set from MinAlt
            %   The MaxHA1 is set such that from this HA the target is
            %   visible to MinObsTime (till it sets at the Az/Alt
            %   constraints; i.e., no daylight considerations).
            % Input  : - self.
            %          - Min Alt [deg].
            %          - Min. obs. time [day].
            %          - Set MinHA1 and MaxHA1 parameters in target table.
            %            Default is false.
            % Output : - Updated object.
            %            Targets for which MinHA1 is NaN or FlagBad, the
            %            MinHA1 and MaxHA1 will be set to 0.
            %          - MinHA1 [day]
            %          - MaxHA1 [day]
            %          - Flag of bad targets (MaxHA1<MinHA1)
            % Author : Eran Ofek (Oct 2025)
            % Example: [~,MinHA1,MaxH1,F]=S.setMinMaxHA1(40,2.5./24);
            

            arguments
                Obj
                MinAlt  % [deg]
                MinObsTime  % [day]
                SetHA1 = false;
            end
            
            HA_MinAlt    = celestial.coo.alt2ha(MinAlt, Obj.List.Catalog.Dec, Obj.GeoPos(2), 'deg')./360;  % [day]
            MinHA1       = -HA_MinAlt;      % [day]
            %ArcLengthDay = Obj.getObsArcLength;  % [day]
            MaxHA1       = HA_MinAlt - MinObsTime;
            FlagBad      = MaxHA1<MinHA1;

            if SetHA1
                AllBad = FlagBad | isnan(MinHA1);

                Obj.List.Catalog.MinHA1 = MinHA1;
                Obj.List.Catalog.MinHA1(AllBad) = 0;
                Obj.List.Catalog.MaxHA1 = MaxHA1;
                Obj.List.Catalog.MaxHA1(AllBad) = 0;
            end


        end
    end
    
    methods (Static)  % read files
        function Tbl=read2table(Data)
            % Read file (mat, csv) or data into a table object
            % Input  : - A mat file or a csv file (with legal
            %            telescope.Scheduler fields).
            %            Alternatively, a table, an Astrocatalog, or
            %            telescope.Scheduler class object.
            % Output : - A table.
            % Author : Eran Ofek (Jul 2024)
            % Example: Tbl=telescope.Scheduler.read2table('data.csv');
            %
            %          S = telescope.Scheduler;
            %          S.generateRegularGrid;
            %          save S.mat S
            %          Tbl = telescope.Scheduler.read2table('S.mat');
           
            if ischar(Data) || isstring(Data)
                if contains(Data,'.mat')
                    % assume a mat file
                    Data = io.files.load2(Data);
                else
                    % assume input is csv file
                    Opts = detectImportOptions(Data);
                    Ifn = find(strcmp(Opts.VariableNames, 'FieldName'));
                    Opts.VariableTypes{Ifn} = 'string';
                    Data = readtable(Data, Opts);
                end
            end
            
            switch class(Data)
                case 'telescope.Scheduler'
                    Tbl = Data.List.Table;
                case 'AstroCatalog'
                    Tbl = Data.Table;
                case 'table'
                    Tbl = Data;
                otherwise
                    error('Unknown data class');
            end
        end
    end
    
    methods % load lists and tables
        % ->
        function Obj=injectDefaultColumns(Obj)
            % Inject or replace the column in List with the default values
            % in the Defaults property.
            % Input  : - self.
            % Output : - Object with updated List property.
            % Author : Eran Ofek (Jul 2024)
            % Example: injectDefaultColumns(S);

            arguments
                Obj
               
            end

            Nsrc = Obj.Ntarget; %Obj.List.sizeCatalog;
            DefFN = fieldnames(Obj.Defaults);
            Ndef  = numel(DefFN);
            for Idef=1:1:Ndef
               
                NewData = repmat(Obj.Defaults.(DefFN{Idef}), Nsrc, 1);
                Obj.List = replaceCol(Obj.List, NewData, DefFN{Idef}, Inf, '');
            end


        end

        % ->
        function Obj=generateRegularGrid(Obj, Args)
            % Generate a regular grid of targets using tile_the_sky
            % Input  : - Self.
            %            'ListName' - List Name to insert to object
            %                   property ListName.
            %                   Default is 'LAST'.
            %            'N_LonLat' - Number of fields along lon/lat.
            %                   Default is [56 42] (for LAST).
            %            'InjectDefaults' - Logical indicating if to
            %                   insert/replace all the columns indicated in the
            %                   Defaults property with their default values.
            %                   Default is true.
            % Output : - Updated object (with updated List).
            % Author : Eran Ofek (Jul 2024)
            % Example: S = telescope.Scheduler;
            %          S.generateRegularGrid;

            arguments
                Obj
                Args.ListName            = 'LAST';
                Args.N_LonLat   = [88 30] %[85 28];  %[56 42];

                %Args.DefaultArgs cell = {};
                
                Args.InjectDefaults logical = true;
            end


            RAD = 180./pi;

            [TileList,TileArea] = celestial.grid.tile_the_sky(Args.N_LonLat(1), Args.N_LonLat(2));
            Nsrc = size(TileList,1);
            
            RA  = TileList(:,1).*RAD;
            Dec = TileList(:,2).*RAD;

            Tbl = [RA, Dec];
            Obj.List = AstroCatalog({[RA, Dec]}, 'ColNames',{Obj.ColRA,Obj.ColDec});
            Obj = Obj.injectDefaultColumns;
            Obj.ListName = Args.ListName;
            
            FieldName = string(num2cell((1:1:Nsrc).'));
            Obj.List.Catalog = [table(FieldName), array2table(Obj.List.Catalog)];
            ColNames         = ['FieldName', Obj.List.ColNames];
            Obj.List.ColNames = ColNames;            

        end
        
        % ->
        function Obj=loadTable(Obj, Data, Type)
            % Read file (mat, csv) or data, and merge it into an existing telescope.Scheduler object
            %
            % Input  : - Self. (main data)
            %          - (secondary data) Data to merge with the main input.
            %            A mat file or a csv file (with legal
            %            telescope.Scheduler fields).
            %            Alternatively, a table, an Astrocatalog, or
            %            telescope.Scheduler class object.
            %            In the 'merge' option the columns data defined in
            %            the ColKeep property (e.g., 'GlobalCounter') will
            %            be taken from the main input, and all the rest
            %            from the data to merge.
            %          - How to merge the lists. Options are:
            %            'replace' - Replace the main data, with the
            %                   secondary data.
            %            'concat' - concat the secondary data at the end of
            %                   the main data.
            %            'merge' - Merge the primary and secondary data.
            %                   Merging is done as follows:
            %                   Field names that does not exist in the
            %                   primary data, will be concat at the end.
            %                   Field names that exist in the primary data
            %                   will replace the primary data. However, for
            %                   columns listed in the ColKeep property, the
            %                   data in the primray will be kept.
            %            'merge_replace' - like merge, but without keeping
            %                   the primary data in the ColKeep columns.
            %            Default is 'merge'.
            %
            % Output : - The updated object.
            % Author : Eran Ofek (Jul 2024)
            % Example: S=loadTable(S, 'data.csv', 'merge');
            %          
            %          S = telescope.Scheduler;
            %          S.generateRegularGrid;
            %          Tbl = S.List.Catalog(1:3,:);
            %          S.List.Catalog.LastJD(1)=100;
            %          S.List.Catalog.GlobalCounter(1:2)=5;
            %          Tbl.BasePriority(1)=2;       
            %          Tbl.FieldName(2)="M31";
            %          Tbl.FieldName(3)="M15";
            %          S1 = S.copy;
            %          S1.loadTable(Tbl,'merge');
           
            arguments
                Obj
                Data
                Type    = 'merge';  %'replace'|'concat'|'merge'
            end
            
            Tbl = telescope.Scheduler.read2table(Data);
            % dirty fix for tables containing only numeric FieldNames
            % see https://github.com/EranOfek/AstroPack/issues/513#issuecomment-2454310814
            
            switch lower(Type)
                case 'replace'
                    AC = AstroCatalog;
                    AC.Catalog = Tbl;
                    Obj.List   = AC;
                    %Obj.List = AstroCatalog;
                    %Obj.List.Catalog = Tbl;
                case 'concat'
                    Obj.List.Catalog = [Obj.List.Catalog; Tbl];
                case 'merge'
                    if Obj.Ntarget==0
                        AC = AstroCatalog;
                        AC.Catalog = Tbl;
                        Obj.List   = AC;
                    else
                        ExistFieldName = Obj.List.Catalog.(Obj.ColFieldName);

                        % convert FieldName to strings array
                        Tbl.(Obj.ColFieldName) = tools.string.convert2strings(Tbl.(Obj.ColFieldName));

                        NewFieldName   = Tbl.(Obj.ColFieldName);
                        
                        %returns the values in A that are not in B with no repetitions. C will be sorted.
                        [~,Ic]    = setdiff(NewFieldName, ExistFieldName);
                        
                        [~,Ia,Ib] = intersect(NewFieldName, ExistFieldName);
                        
                        %Priority  NightCounter       GlobalCounter      LastJD 
                        NcolKeep = numel(Obj.ColKeep);
                        Val      = cell(NcolKeep,1);
                        for IcolKeep=1:1:NcolKeep
                            Val{IcolKeep} = Obj.List.Catalog.(Obj.ColKeep{IcolKeep})(Ib);
                        end
                        Obj.List.Catalog(Ib,:) = Tbl(Ia,:);
                        for IcolKeep=1:1:NcolKeep
                            Obj.List.Catalog.(Obj.ColKeep{IcolKeep})(Ib) = Val{IcolKeep};
                        end
                        Obj.List.Catalog = [Obj.List.Catalog; Tbl(Ic,:)];
                    end
                case 'merge_replace'
                    ExistFieldName = Obj.List.Catalog.(Obj.ColFieldName);
                    NewFieldName   = Tbl.(Obj.ColFieldName);
                    
                    %returns the values in A that are not in B with no repetitions. C will be sorted.
                    [~,Ic]    = setdiff(NewFieldName, ExistFieldName);
                    
                    [~,Ia,Ib] = intersect(NewFieldName, ExistFieldName);
                    
                    Obj.List.Catalog(Ib,:) = Tbl(Ia,:);
                   
                    Obj.List.Catalog = [Obj.List.Catalog; Tbl(Ic,:)];
                    
                otherwise
                    error('Unknown Type option');
            end
            [Obj.Ntarget, Obj.Ncol] = Obj.List.sizeCatalog;
            
            % convert to string & trim spaces from FieldName
            Obj.List.Catalog.FieldName = tools.string.convert2strings(Obj.List.Catalog.FieldName);
           
            
        end
        
        % -> ObsScheduler
        function Obj=removeEntries(Obj, FN)
            % Remove entries by index or exact field name from scheduler
            % Input  : - self.
            %          - A list of indices to reomve:
            %            Either a string array (or cell array) of field
            %            names, or a vector of logicals to remove, or a
            %            vector of indices to remove.
            % Output : - Updated object.
            % Author : Eran Ofek (Apr 2025)
            % Example: S = telescope.Scheduler;
            %          S.generateRegularGrid;
            %          S.removeEntries(["1", "3"])

            if iscell(FN) || isstring(FN)
                [~,Igood] = setdiff(Obj.List.Catalog.FieldName, FN(:), 'rows','stable');
                Obj.List.Catalog = Obj.List.Catalog(Igood,:);
            else
                % logical flag or index
                if islogical(FN)
                    Obj.List.Catalog = Obj.List.Catalog(~FN,:);
                else
                    IndKeep = tools.array.notIndexVector(size(Obj.List.Catalog,1), FN);
                    Obj.List.Catalog = Obj.List.Catalog(IndKeep,:);
                end
            end
        end
        
        % -> ObsScheduler
        function Obj=populateMountAltConstraints(Obj, Data, Path)
            % populate MountAltConstraints
            % Input  : - self.
            %          - Data - options are:
            %            A structure array with Con field and elemnt per
            %            mount. Each element contains a two column matrix
            %            of [Az, Alt].
            %            A mat file name containing the structure.
            %            A cell array of string array of file names (one
            %            per mount).
            %          - Path of files. If empty use current dir.
            %            Default is [].
            % Output : - self. Populated with MountAltConstraints.
            % Author : Eran Ofek (Nov 2024)
            % Example: CMC = tools.cell.sprintf2cell('MountConst%d.txt',(1:1:12)');
            %          S.populateMountAltConstraints(CMC);
           
            arguments
                Obj
                Data
                Path = [];
            end
            
            if ~isempty(Path)
                PWD = pwd;
                cd(Path);
            end
                
            if isstruct(Data)
                Obj.MountAltConstraints = Data;
            elseif ischar(Data)
                % assume mat file with struct inside
                Data = io.files.load2(Data);
            else
                % assume string array or cell array
                % each element contains file to load (per mount)
                Nf = numel(Data);
                Obj.MountAltConstraints = struct('Con',cell(Nf,1));
                for If=1:1:Nf
                    Tmp    = load(Data{If});
                    [~,SI] = sort(Tmp(:,1));
                    Tmp    = Tmp(SI,:);
                    Tmp    = [[-1; Tmp(:,1); 361], [Tmp(1,2); Tmp(:,2); Tmp(end,2)]];
                    Nt     = size(Tmp,1);
                    Tmp(:,1) = Tmp(:,1) + (1:1:Nt).'.*100.*eps;
                    Obj.MountAltConstraints(If).Con = Tmp;
                end
            end
            
            if ~isempty(Path)
                cd(PWD);
            end
            
        end
    end

    methods % write lists and tables
        % -> ObsScheduler
        function save(Obj, FileName, OnlyTbl)
            % save the Targets object as a MAT file.
            % Input  : - A Targets object.
            %          - File name.
            %          - Save only table. Default is false (sacing object).
            % Author : Eran Ofek (Jan 2022)
            % Example: T=celestial.Targets;
            %          T.generateTargetList('last');
            %          T.write('try1.mat')
            
            arguments
                Obj
                FileName       = [];
                OnlyTbl        = false;
            end
            
            if isempty(FileName)
               FileName = Obj.FileName;
               if isempty(FileName)
                   error('FileName must be provided');
               end
            end
            
            if OnlyTbl
                Tbl = Obj.List.Table;
                save('-v7.3', FileName, 'Tbl');
            else
                save('-v7.3', FileName, 'Obj');
            end
        end
        
    end
    
    methods % read time services
        % service target requests posted by Units, single call
        function serviceTargetRequests(S, Args)
            % Treat target requests posted (currently, only via the redis
            %  Mailbox)
            %
            % If the request is stamped with a JD more than OuttaTime away,
            %   act as if it is intended as a simulated request:
            %   - set S.UseRealTime = false
            %   - use the time of the request for S.JD
            %   - don't save the updated persistence file
            %
            % Input  : - self.
            %          * ...,key,val,...
            %            See code
            % Output : null
            % Author : Enrico Segre (Nov 2024)
            
            arguments
                S
                %Args.TargetList     % current target list: file name or table | must be provided
                Args.SaveTargetList  = [];  % if empty, will not save target list - otherwise path and file name of file to save
                Args.AbortFile     = [];                      % abort file name including path
                Args.ObsLogPath    = tools.os.get_userhome;   % directory in which to write log file
                Args.ObsLogFile    = 'observations_log.txt'   % log file name
                Args.ToO_File      = '~/Scheduler/ToO.csv';               % ToO file name
                Args.ToO_RemoveFile= '~/Scheduler/ToO_Remove.csv';               % ToO file name
                Args.SelectMethod  = 'minam';                 % Target selection method.
                Args.OuttaTime = 1/48; % fraction of a day, to consider it a simulated time request
                Args.FunSchedRequested function_handle % Function that returns [Mounts, JDs]=F() - check if there is a request from a mount
                Args.FunTargetDispatch function_handle % [Success]=F(Mount, struct(Field, RA, Dec, Nexp, ExpTim)e) - write variable to mount
                Args.AcknowledgeTimeout = 10; % seconds the scheduler waits for the Unit to confirm acquisition of the target
            end

            % check for ToO
            if isfile(Args.ToO_File)
                try
                    S.loadTable(Args.ToO_File, 'merge_replace');
                    S.Logger.msgLog(LogLevel.Info,...
                        sprintf('New targets from %s have been ingested',...
                                 Args.ToO_File))
                    % backup latest version of target list
                    if ~isempty(Args.SaveTargetList)
                        Tbl = S.List.Table;
                        save('-v7.3',Args.SaveTargetList,'Tbl');
                    end
                    delete(Args.ToO_File);
                catch
                    % delete the file anyway, otherwise the error is
                    %  repeated forever
                    delete(Args.ToO_File);
                    S.Logger.msgLog(LogLevel.Error,...
                      sprintf('file %s cannot be ingested, check format and permissions',...
                               Args.ToO_File))
                    S.Logger.msgLog(LogLevel.Info,...
                        sprintf('offending file %s removed',Args.ToO_File))
                end
            end

            if isfile(Args.ToO_RemoveFile)
                try
                    Opts = detectImportOptions(Args.ToO_RemoveFile, 'TextType', 'string');
                    Opts.VariableTypes{1} = 'string';  % force first column to string
                    FieldToRemove = readtable(Args.ToO_RemoveFile, Opts);
                    FieldToRemove.Properties.VariableNames = {'FieldName'};
                    S = S.removeEntries(FieldToRemove.FieldName);
                    % backup latest version of target list
                    if ~isempty(Args.SaveTargetList)
                        Tbl = S.List.Table;
                        save('-v7.3',Args.SaveTargetList,'Tbl');
                    end
                    
                    delete(Args.ToO_RemoveFile);
                catch
                    % delete the file anyway, otherwise the error is
                    %  repeated forever
                    delete(Args.ToO_RemoveFile);
                    S.Logger.msgLog(LogLevel.Error,...
                      sprintf('remove file %s cannot be ingested, check format and permissions',...
                      Args.ToO_RemoveFile))
                    S.Logger.msgLog(LogLevel.Info,...
                        sprintf('offending file %s removed',Args.ToO_RemoveFile))
                end
            end
                
            
            % Check if scheduling is required and if so for which mount
            % Enrico's function #1
            [Mounts,JDs] = Args.FunSchedRequested('AcknowledgeTimeout',Args.AcknowledgeTimeout);
            %display(Mounts)
            for i=1:numel(Mounts)
                % get an appropriate target
                % Which time to use for not-yet-serviced requests? On
                %  one hand we would choose the best target available
                %  *now*, not at the time of the former request; on the
                %  other using the request time we can run in simulated
                %  time mode. Perhaps add an option for choosing.
                JDnow=celestial.time.julday;
                if abs(JDs(i)-JDnow)<Args.OuttaTime
                    % real time request
                    % will take JD from computer
                    S.UseRealTime = true;
                else
                   % given the time discrepancy, assumed it's a request in
                   %  simulated time
                   S.JD = JDs(i);
                   S.UseRealTime = false;
                end
                
                LogLine=sprintf('selecting target for mount %d, requested at JD=%.6f, now %.6f',...
                            Mounts(i),JDs(i),JDnow);
                S.Logger.msgLog(LogLevel.Info, LogLine);
                S.initNightCounter(false);
                TargetInd=[];
                try
                    % this can fail because of nearly concomitant requests
                    %  serviced out of order, and give "JD must be larger than LastJD"
                    %  See https://github.com/EranOfek/AstroPack/issues/510
                    [TargetInd, Priority, Tbl, Struct] = S.selectTarget([],...
                            'MountNum',Mounts(i), 'SelectMethod',Args.SelectMethod);
                catch exc
                    S.Logger.msgLog(LogLevel.Error,exc.message)
                    Struct=[];
                end
                % write the following arguments to mount:
                % Enrico's function #2
                if isempty(TargetInd)
                    % this can happpen if the scheduler has no target to
                    %  dispatch - for instance at daytime
                    LogLine=sprintf('No target for unit %d at this time',Mounts(i));
                    S.Logger.msgLog(LogLevel.Warning, LogLine);
                end
                % dispatch the target even if there is none, it will be the
                %  responsibility of the Unit to request one again later.
                %  This way no request is left pending
                Success=Args.FunTargetDispatch(Mounts(i),Struct,...
                            'AcknowledgeTimeout',Args.AcknowledgeTimeout);
                % However, increase counter and update the persistence file
                %  only if a real target was provided
                if ~isempty(TargetInd)
                    if Success
                        % update counters and LastJD
                        S.increaseCounter(TargetInd,[]);
                        
                        % backup latest version of target list
                        if ~isempty(Args.SaveTargetList) && S.UseRealTime
                            Tbl = S.List.Table;
                            %save('-v7.3','TargetList.mat','Tbl');
                            save('-v7.3',Args.SaveTargetList,'Tbl');
                        end
                        
                        % observation log
                        % FIXME: format? Level?
                        LogLine = sprintf('Mount=%3d  Target = %20s  RA=%10.6f  Dec=%10.6f Priority=%6.2f  Nexp=%3d ExpTime=%5.1f',...
                            Mounts(i), Struct.FieldName, Struct.RA, Struct.Dec,...
                            Priority(TargetInd), Struct.Nexp, Struct.ExpTime);
                        S.Logger.msgLog(LogLevel.Info, LogLine);
                    else
                        % Unit didn't receive the requested target
                        LogLine=sprintf('Unit %d has not acknowledged the new target within %g sec',...
                            Mounts(i),Args.AcknowledgeTimeout);
                        S.Logger.msgLog(LogLevel.Warning, LogLine);
                    end
                end
            end
            
        end
    end

    methods % real time Scheduler demon
        function S=demon(S,Args)
            % Execute scheduler in listening mode
            %   This method executes the telescope.Scheduler in an infinite
            %   loop. In each loop, checks if a new ToO file exists, and if
            %   so load it. Look for new target for mount and send it to
            %   mount. The communication with mounts is done using a user
            %   provided functions.
            % Input  : * ...,key,val,...
            %            See code for options
            % Output : - telescope.Scheduler object.
            % Author : Eran Ofek (Oct 2024)
            % Example: telescope.Scheduler.demon;

            arguments
                S  = telescope.Scheduler;
                Args.TargetList       = '~/Scheduler/TargetList.mat'; % current target list: file name or table, if [] then generate default LAST tiles
                Args.SaveTargetList   = '~/Scheduler/TargetList.mat';  % if empty, then do not save TargetList after update, otherwise path+file name to save
                Args.SetLastJD        = []; % if given than value will be inserted to LastJD
                Args.SetGlobalCounter = [];
                Args.SetNightCounter  = [];
                Args.AbortFile     = [];                      % abort file name including path
                Args.ObsLogPath    = tools.os.get_userhome;   % directory in which to write log file
                Args.ObsLogFile    = 'observations_log.txt'   % log file name
                Args.ToO_File      = '~/Scheduler/ToO.csv';               % ToO file name
                Args.SelectMethod  = 'minam';                 % Target selection method.

%                 Args.FunSchedRequested function_handle = @telescope.Scheduler.dispatchTargetToUnit% Function that returns [Mounts, JDs]=F() - check if there is a request from a mount
%                 Args.FunTargetDispatch function_handle = @telescope.Scheduler.unitsAskingTargets% [Success]=F(Mount, struct(Field, RA, Dec, Nexp, ExpTim)e) - write variable to mount
                Args.FunSchedRequested function_handle % Function that returns [Mounts, JDs]=F() - check if there is a request from a mount
                Args.FunTargetDispatch function_handle % [Success]=F(Mount, struct(Field, RA, Dec, Nexp, ExpTim)e) - write variable to mount
                Args.AcknowledgeTimeout = 10; % seconds the scheduler waits for the Unit to confirm acquisition of the target

                Args.CleanTargets  = false;
            end
            
            if isempty(Args.TargetList)
                % generate regular grid
                S.generateRegularGrid;
                S.Logger.msgLog(LogLevel.Info, "list of targets generated, on a regular grid");
            else
                try
                S.Logger.msgLog(LogLevel.Info, ...
                    sprintf("list of targets read from file %s",Args.TargetList));
                S.loadTable(Args.TargetList,'replace');
                catch nofile
                    S.Logger.msgLog(LogLevel.Error, nofile.message)
                end
            end
            
            % load mount obstruction files:
            PathMC = '~/Scheduler';  % modify to the scheduler dir...
            CMC = tools.cell.sprintf2cell('MountConst%d.txt',(1:1:12)');
            try
                S.populateMountAltConstraints(CMC,PathMC);
            catch
                % i.e. file or path not found
                S.Logger.msgLog(LogLevel.Warning, ...
                    sprintf('mount obstructions file not found in %s',PathMC))
            end

            if ~isempty(Args.SetLastJD)
                S = insertColList(S, 'LastJD',Args.SetLastJD, []);
            end

            % set global counters if passed by argument
            if ~isempty(Args.SetGlobalCounter)
                S = insertColList(S, 'GlobalCounter',Args.SetGlobalCounter, []);
            end
            if ~isempty(Args.SetNightCounter)
                S = insertColList(S, 'NightCounter',Args.SetNightCounter, []);
            end

            % set target service functions using redis if not specified
            % otherwise via argments
            if ~isfield(Args,'FunTargetDispatch')
               Args.FunTargetDispatch =  @S.dispatchTargetToUnit;
            end
            
            if ~isfield(Args,'FunSchedRequested')
               Args.FunSchedRequested =  @S.unitsAskingTargets;
            end

            % log file
            LogFileName = sprintf('%s%s%s', Args.ObsLogPath, filesep, Args.ObsLogFile);
            S.Logger.LogF.FileName = LogFileName;

            % infinte loop
            Cont = true;
            while Cont
                pause(0.5) % don't run full throttle
                
                if Args.CleanTargets
                    S = S.cleanTargets;
                end

                S.serviceTargetRequests('ToO_File',Args.ToO_File,...
                                'SaveTargetList',Args.SaveTargetList,...
                                'FunSchedRequested',Args.FunSchedRequested,...
                                'FunTargetDispatch',Args.FunTargetDispatch,...
                                'SelectMethod',Args.SelectMethod,...
                                'AcknowledgeTimeout',Args.AcknowledgeTimeout);
                
                if ~isempty(Args.AbortFile) && isfile(Args.AbortFile)
                    delete(Args.AbortFile);
                    Cont = false;
                end
            end

        end
    
    end
    
    methods (Static) % ancillaries of real time Scheduler demon
        function [Units,JDs]=unitsAskingTargets(Args)
            % poll the Mailbox (here the Redis cache on localhost by
            % default), and return the number of the units which have asked
            % for a target, together with the JD of their request. The
            % results are sorted from oldest to newest
            arguments
                Args.Mailbox;
            % Mailbox contains hashes TargetRequest:MountNumber, with fields:
            %         Status - 'requesting', 'provided', 'acquired',
            %                  'acknowledged','refused', 'observed', 'failed'
            %         JD  - the time the last operation was performed
            %         Target  - a jsonencoded struct with FieldName, Ra, Dec,
            %                    Nexp, ExpTime
            %
            % Mailbox.Status meaning:
            %
            %  'requesting':   set by the Unit, when asking for a new target
            %  'provided':     set by the Scheduler, when dispatching a
            %                  target (or none available)
            %  'acquired':     set by the Unit, when receiving a nonempty
            %                  target
            %  'acknowledged': set by the unit when receiving an empty
            %                  target
            %  'refused':      RFU. The Unit does not refuse targets yet
            %  'observed':     set by the Unit at successful completion of
            %                  the observation. Not checked back, yet, by
            %                  the Scheduler
            %  'failed':       set by the Unit if there are troubles during
            %                  the observation. Not checked back, yet, by
            %                  the Scheduler
            %  
                Args.AcknowledgeTimeout = 10; % seconds the scheduler waits for the Unit to confirm acquisition of the target
            end
            if ~isfield(Args,'Mailbox')
                try
                    Args.Mailbox= Redis('localhost', 6379, 'password', 'foobared');
                catch
                    LogLine='cannot connect to Redis and cannot check for incoming requests';
                    S.Logger.msgLog(LogLevel.Fatal, LogLine);
                   return
                end
            end
            
            if ~isempty(Args.Mailbox)
                % scan the Mailbox for messages from Units demanding a
                %  target
                Req=Args.Mailbox.keys('TargetRequest:*'); % warning: blocking
                NReq=numel(Req);
                Units=nan(1,NReq);
                JDs=nan(1,NReq);
                for i=1:NReq
                    SchedIsNeeded=strcmpi(Args.Mailbox.hget(Req{i},'Status'),...
                        'requesting');
                        if SchedIsNeeded
                            Units(i)=sscanf(Req{i},'TargetRequest:%d');
                            JDs(i)=str2double(Args.Mailbox.hget(Req{i},'JD'));
                        end
                end
                % filter out Units not in 'requesting' state and sort the
                %  results in ascending order of JD
                Units=Units(~isnan(JDs));
                JDs=JDs(~isnan(JDs));
                [JDs,k]=sort(JDs);
                Units=Units(k);
            end
        end
        
        function Success=dispatchTargetToUnit(Unit,TargetStruct,Args)
            %
            arguments
                Unit double;
                TargetStruct struct;
                Args.Mailbox;
                Args.AcknowledgeTimeout = 10; % seconds the scheduler waits for the Unit to confirm acquisition of the target
            end
            
            Success=false;
            
            if isempty(TargetStruct)
                % this can happpen if the scheduler has no target to
                %  dispatch - for instance at daytime
                target=[];
            else
                target=struct('FieldName',TargetStruct.FieldName,...
                    'RA',TargetStruct.RA,...
                    'Dec',TargetStruct.Dec,...
                    'Nexp',TargetStruct.Nexp,...
                    'ExpTime',TargetStruct.ExpTime);
            end
            
            if ~isfield(Args,'Mailbox')
                try
                    Args.Mailbox= Redis('localhost', 6379, 'password', 'foobared');
                catch
                    LogLine='cannot connect to Redis and cannot dispatch targets to units';
                    S.Logger.msgLog(LogLevel.Fatal, LogLine);
                    return
                end
            end
            
            Req=sprintf('TargetRequest:%d',Unit);
            try
                Args.Mailbox.hset(Req,'Target',jsonencode(target),...
                    'JD',sprintf('%.8f',celestial.time.julday),...
                    'Status','provided');
            catch
            end
            
            % now should we stand here polling till we get
            %  a confirmation that the unit acknowledged?
            t0=now;
            ReqStatus='';
            while (now-t0)*86400<Args.AcknowledgeTimeout && ...
                    ~any(strcmpi(ReqStatus,{'acquired','failed','refused','acknowledged'}))
                ReqStatus=Args.Mailbox.hget(Req,'Status');
                Success=strcmpi(ReqStatus,'acquired') || strcmpi(ReqStatus,'acknowledged');
            end
        end
        
    end

    
    methods  % setters to Data table
        % X
        function Obj = insertColList(Obj, ColName, Val, Index)
            % set the value of specific column in List.
            % Input  : - celestial.Targets object.
            %          - Table column name to set (e.g., 'LastJD').
            %          - Vector of values.
            %          - Vector of indices in which to insert the values.
            %            If empty, then assume insert scalar value for entire
            %            column, or insert vector to entire column.
            %            Default is [].
            % Output : - celestial.Targets in which the Data table is
            %            updated.
            % Author : Eran Ofek (Jul 2024)
            % Example: S = celestial.Scheduler;
            %          S.generateRegularGrid;
            %          S.insertColList('Priority',1)
           
            arguments
                Obj
                ColName
                Val
                Index    = [];
            end
            
            if nargin<3
                error('ColName and Val must be provided');
            end

            Nsrc = Obj.Ntarget; %Obj.List.sizeCatalog;

            
            ColInd = colname2ind(Obj.List, ColName);
            if isnan(ColInd) && isempty(Index)
                if isempty(Index)
                    if numel(Val)==1
                        Val = repmat(Val, Nsrc, 1);
                    end
                    Obj.List.insertCol(Val, Inf, ColName, '');
                else
                    error('For column insertion index must be empty');
                end
            else
                if isempty(Index)
                    Index = (1:1:Nsrc).';
                end

                if numel(Val)==1
                    Val = repmat(Val, Nsrc, 1);
                end
                Obj.List.Catalog.(ColName)(Index) = Val;

            end
            
        end
        
        % ->
        function Result = selectRows(Obj, Rows, Args)
            % Select rows from scheduler target list.
            % Input  : - self.
            %          - Rows. Either vector of logicals, or vector of
            %            indices.
            %          * ...,key,val,...
            %            'CreateNewObj' - A logical indicating if to create
            %                   a new object. Default is true.
            % Output : - Updated self.
            % Author : Eran Ofek (Dec 2024)
            % Example: S1=S.selectRows(1:2)
           
            arguments
                Obj
                Rows
                Args.CreateNewObj logical   = true;
            end
            
            if Args.CreateNewObj
                Result = Obj.copy;
            else
                Result = Obj;
            end
            
            Result.List.Catalog = Result.List.Catalog(Rows,:);
            Result.Ntarget      = size(Result.List.Catalog,1);
        end
    end
    
    
    methods % visibility
        % X
        function [SunSet, SunRise]=getSunSetRise(Obj, JD, Args)
            % Get Sun rise/set above some reference altitude
            % Input  : - self.
            %          - JD or [D M Y] around to which to search for the
            %            Sun set and rise.
            %          * ...,key,val,...
            %            'RefAlt' - Reference altitude [deg].
            %                   Default is the 'MaxSunAlt' property.
            %            'TimeStep' - Time step in which to calculate the
            %                   Sun alt [day]. Default is 5./1440.
            % Output : - JD of Sun set (crossing of ref. alt.).
            %          - JD of Sun rise.
            % Author : Eran Ofek (Feb 2025)
            % Example: [SunSet, SunRise]=S.getSunSetRise
        
            arguments
                Obj
                JD    = [];   % or [D M Y H M S]
                Args.RefAlt   = [];
                Args.TimeStep = 5./1440;
            end
            
            if isempty(JD)
                JD = celestial.time.julday;
            end
            if numel(JD)>1
                JD = celestial.time.julday(JD);
            end
            if isempty(Args.RefAlt)
                RefAlt = Obj.MaxSunAlt;
            else
                RefAlt = Args.RefAlt;
            end
            
            SunJD  = ((JD-0.6):Args.TimeStep:(JD+1)).';
            SunAlt = Obj.sunAlt(SunJD, Obj.GeoPos);
            %SunAlt - Ob.MaxSunAlt;
            
            R0 = tools.find.find_local_zeros(SunJD, SunAlt - RefAlt);
            I1 = find(R0(:,2)<0, 1, 'first');
            SunSet  = R0(I1,1);
            SunRise = R0(I1+1,1);
        end
        
        % ->
        function [Result, JD, MapAll]=mountConstraintsAnalaysis(Obj, Ind, JD, Args)
            % Analyze mount obscuration constraints for target visibility.
            % Input  : - self.
            %          - Either target index in list or [RA Dec] in deg.
            %          - UTC JD or [D M Y] of night or two elemnt vector with
            %            start JD and stop JD in between to calculate the
            %            visibility. If single time, then will calculate
            %            visibility for the entire night.
            %            Default is the current JD.
            %          * ...,key,val,...
            %            'Mount' - List of mounts for which to calculate
            %                   visibility.
            %                   Default is (1:1:12).'
            %            'TimeStep' - Time step in which to calculate
            %                   visibility [day]. Default is 5./1440
            % Output : - A structure with the following fields:
            %            .ObsTime - A vector of total visible time above
            %                   AltMountConstraints tables. Entry per requested
            %                   mount.
            %            .BestObsTime - Longest observed time [day].
            %            .BestMount - Index of best mount in Mount list.
            %          - Vector of JD in which the visibility map was
            %            calculated.
            %          - Visibility map (JD, Mount) where NaN indicate not
            %            visible and numbers are for the airmass.
            % Author : Eran Ofek (Feb 2025)
            % Example: CMC = tools.cell.sprintf2cell('MountConst%d.txt',(1:1:12)');
            %          S.populateMountAltConstraints(CMC);
            %          S.mountConstraintsAnalaysis
            
            arguments
                Obj(1,1)
                Ind
                JD            = celestial.time.julday;
                Args.Mount    = (1:1:12).';
                Args.TimeStep = 5./1440;
            end
            RAD = 180./pi;
            
            if numel(Ind)==2
                RA  = Ind(1);
                Dec = Ind(2);
            else
                RA  = Obj.List.table.RA(Ind);
                Dec = Obj.List.table.Dec(Ind);
            end
            
            if numel(JD)>2
                JD = celestial.time.julday(JD);
            end
            if numel(JD)==2
                JD = (JD(1):Args.TimeStep:JD(2)).';
            end
            if numel(JD)==1
                % calculate for entire night
                [SunSet, SunRise] = Obj.getSunSetRise;
                JD = (SunSet:Args.TimeStep:SunRise).';            
            end
            
            [Az, Alt, AM] = celestial.coo.radec2azalt(JD, RA, Dec, 'GeoCoo',Obj.GeoPos, 'InUnits','deg');
            
            Nmnt = numel(Args.Mount);
            Njd  = numel(JD);
            MapAll = nan(Njd, Nmnt);
            for Im=1:1:Nmnt
                Imnt = Args.Mount(Im);
                AzAltConst = Obj.MountAltConstraints(Imnt).Con;
                
                % Alt constraints for given Az
                InterpAlt      = interp1(AzAltConst(:,1), AzAltConst(:,2), Az);
                FlagObservable = Alt>InterpAlt;
                
                MapAll(FlagObservable,Imnt) = AM(FlagObservable);
            end
            
            Result.ObsTime   = sum(~isnan(MapAll)).*Args.TimeStep;
            [Result.BestObsTime, Result.BestMount] = max(Result.ObsTime);
        end
        
        function [Flag, Alt, AltLimit]=checkAltConstraints(Obj, JD, Mount)
            % Check Alt of targets agains the AltConstraints property.
            % Input  : - Self..
            %          - JD. If empty, use object JD. Default is [].
            %          - Mount number. If not empty, then check agains
            %            MountAltConstraints using the mount number.
            % Output : - A vector of logical flags (per target) indicating
            %            if each target is above the Alt limit in the
            %            AltConstraints property.
            %          - A vector of the Alt of each source.
            %          - A vector of the AltLimit for each source, ad
            %            interpolated from the AltConstraints property.
            % Author : Eran Ofek (Jul 2024)
            % Example: S.checkAltConstraints
            
            arguments
                Obj
                JD    = [];
                Mount = [];
            end
            
            [Az, Alt] = Obj.azalt(JD);
            
            if isempty(Mount)
                AltLimit = interp1(Obj.AltConstraints(:,1), Obj.AltConstraints(:,2), Az);
                Flag     = Alt>AltLimit;
            else
                AltLimit = interp1(Obj.MountAltConstraints(Mount).Con(:,1), Obj.MountAltConstraints(Mount).Con(:,2), Az);
                Flag     = Alt>AltLimit;
            end
        end
        
        function [Flag,MoonIllum,MoonAlt,MinMoonDist]=checkMoonConstraints(Obj, JD)
            % Check Moon distance of targets against the MoonConstraints property (distance/illumination).
            % Input  : - Self.
            %          - JD. If empty, use object JD. Default is [].
            % Output : - A vector of logical flags (per target) indicating
            %            if each target distance from the Moon is larger than
            %            the minium distance interpolated from the
            %            MoonConstraints property (distance as a function
            %            of illumination).
            %          - Moon illuminated fraction.
            %          - Moon Alt [deg].
            %          - Vector of min Moon distance per target, as
            %            interpolated from the MoonConstraints property.
            % Author : Eran Ofek (Jul 2024)
            % Example: S.checkMoonConstraints
           
            arguments
                Obj
                JD   = [];
            end
            if isempty(JD)
                JD = Obj.JD;
            end
            
            MoonDist    = Obj.moonDist(JD);
            [~,MoonAlt] = Obj.moonAzAlt(JD);
            MoonIllum   = Obj.moonIllum(JD);
            
            MinMoonDist = interp1(Obj.MoonConstraints(:,1), Obj.MoonConstraints(:,2), abs(MoonIllum));
            
            Flag        = MoonDist>MinMoonDist | MoonAlt<0;
            
        end
        
        function [Flag]=applyColumnConstraints(Obj, ColName, ColVal, JD)
            % Apply for each column in List, its appropriate constraints
            % Input  : - self.
            %          - Column name.
            %          - Column vector of values. If empty, then extract
            %            from List using ColName. Default is [].
            %          - Lines on which to apply the constraints. The rest
            %            will be set to false. If empty, use all lines.
            %            Default is [].
            % Output : - A vector of logicals indicatins (per target)
            %            indicating if the target passes the criterion specified in
            %            the column.
            % Author : Eran Ofek (Jul 2024)
            % Example: S.applyColumnConstraints('MaxHA')
            
            arguments
                Obj
                ColName
                ColVal    = [];
                JD        = [];
                %Lines     = [];
            end
            SEC_DAY = 86400;
            
            %FunColVal = @(x) Obj.List.Catalog.(x);
            if isempty(ColVal)
                %ColVal = Obj.List.getCol(ColName);
                ColVal = Obj.List.Catalog.(ColName);  % faster
            end
            if isempty(JD)
                JD = Obj.JD;
            end
            
            JD1 = JD + Obj.TotalExpTime./SEC_DAY;  % predicted end of visit
            
            Nline = Obj.Ntarget; %Obj.List.sizeCatalog;
            %if isempty(Lines)
            %    Lines = (1:1:Nline).';
            %end
            %Flag = false(Nline, 1);
            switch ColName
                case 'MinAlt'
                    %ColVal = FunColVal(ColName);

                    [~,Alt] = Obj.azalt(JD);
                    [~,Alt1] = Obj.azalt(JD1);
                    Flag = Alt>ColVal & Alt1>ColVal;
                case 'MaxAlt'
                    %ColVal = FunColVal(ColName);

                    [~,Alt] = Obj.azalt(JD);
                    Flag = Alt<=ColVal;
                case 'MaxHA'
                    %ColVal = FunColVal(ColName);

                    [HA] = Obj.halst(JD);
                    [HA1] = Obj.halst(JD1);
                    
                    Flag = abs(HA)<ColVal & abs(HA1)<ColVal;
                % case 'MaxCounter'
                %     %ColVal = FunColVal(ColName);
                % 
                %     %GlobalCounter = Obj.List.getCol('GlobalCounter');
                %     GlobalCounter = Obj.List.Catalog.GlobalCounter;
                % 
                %     if isnan(GlobalCounter)
                %         error('GlobalCounter is missing');
                %     end
                %     Flag = ColVal>GlobalCounter;
                case 'MinMoonDist'
                    %ColVal = FunColVal(ColName);

                    Flag = Obj.moonDist(JD)>ColVal;
                case 'StartJD'
                    %ColVal = FunColVal(ColName);

                    Flag = JD>ColVal;
                case 'StopJD'
                    %ColVal = FunColVal(ColName);

                    Flag = JD<ColVal;
                case 'MinVisibility'
                    %ColVal = FunColVal(ColName);

                    LeftTime = Obj.leftVisibilityTime(JD);
                    %NightCounter = Obj.List.getCol('NightCounter');
                    NightCounter = Obj.List.Catalog.NightCounter;

                    if isnan(NightCounter)
                        error('NightCounter is not available');
                    end
                    Flag     = NightCounter>0 | (NightCounter==0 & LeftTime>ColVal);
                    
                otherwise
                    % skip
                    Flag = true(Nline, 1);
            end
                    
            
        end
        
        function [Flag, FlagsIn, Summary]=isVisible(Obj, JD, Args)
            % Check if targets are visible given all their specified criteria
            % Input  : - Self.
            %          - JD. If empty, use object JD. Default is [].
            %          * ...,key,val,...
            %            'MountNum' - Mount number. If given, then choose
            %                   only targts assigned to this specific mount.
            %                   If empty, then ignore.
            %                   Default is [].
            %            'SkipMinVisibility' - Default is false.
            % Output : - A vector of flags (one per target) indicating if
            %            the targets are visible according to all criteria.
            %          - Structure containing vector of flags for each used
            %            constraint.
            %          - A structure with some summary of information.
            % Author : Eran Ofek (Jul 2024)
            % Example: S.isVisible
            
            arguments
                Obj
                JD    = [];
                Args.MountNum                   = [];
                Args.SkipMinVisibility logical  = false;
            end
            %RAD     = 180./pi;
            SEC_DAY  = 86400;
            
            if isempty(JD)
                JD = Obj.JD;
            end
            
            JD1 = JD + Obj.TotalExpTime./SEC_DAY;
            
            % check Sun altitude
            [~,Summary.SunAlt]= Obj.sun(JD);
            [~,SunAlt1]= Obj.sun(JD1);
            FlagsIn.SunAlt    = Summary.SunAlt<Obj.MaxSunAlt & SunAlt1<Obj.MaxSunAlt;
            
            % check Sun distance
            Summary.SunDist   = Obj.sunDist(JD);
            SunDist1          = Obj.sunDist(JD1);
            FlagsIn.SunDist   = Summary.SunDist>Obj.MinSunDist & SunDist1>Obj.MinSunDist;
            
            
            % Alt constraints per mount
            if ~isempty(Obj.MountAltConstraints) && ~isempty(Args.MountNum) && ~isnan(Args.MountNum)
                % assign individual mounts constraints
                                
                [FlagsIn.Alt, Summary.Alt] = Obj.checkAltConstraints(JD, Args.MountNum);
                [FAlt1]                    = Obj.checkAltConstraints(JD1, Args.MountNum);
                FlagsIn.Alt                = FlagsIn.Alt & FAlt1;
            else
                % AltConstraints (regular)
                [FlagsIn.Alt, Summary.Alt] = Obj.checkAltConstraints(JD);
                [FAlt1]                    = Obj.checkAltConstraints(JD1);
                FlagsIn.Alt                = FlagsIn.Alt & FAlt1;
            end
                
            
            % MoonConstraints
            [FlagsIn.Moon, Summary.MoonIllum]= Obj.checkMoonConstraints(JD);
            
            % go over all columns in List
            Ncol = Obj.Ncol; %[~,Ncol] = Obj.List.sizeCatalog;
            for Icol=1:1:Ncol
                ColName = Obj.List.ColNames{Icol};
                if Args.SkipMinVisibility && strcmp(ColName, 'MinVisibility')
                    FlagsIn.(ColName) = true;
                else
                    FlagsIn.(ColName) = Obj.applyColumnConstraints(ColName, [], JD);
               
                end
            end
            
            % Merge all flags
            FN   = fieldnames(FlagsIn);
            Nfn  = numel(FN);
            Nsrc = Obj.Ntarget; %Obj.List.sizeCatalog; 
            Flag = true(Nsrc,1);
            for Ifn=1:1:Nfn
                Flag = Flag & FlagsIn.(FN{Ifn});
            end
            % [FlagsIn.SunDist, FlagsIn.Alt, FlagsIn.Moon, FlagsIn.MinAlt, FlagsIn.MaxAlt, FlagsIn.MaxHA, FlagsIn.StartJD, FlagsIn.MaxCounter, FlagsIn.MinMoonDist]
            
            if ~isempty(Args.MountNum)
                Flag = Flag & (isnan(Obj.List.Catalog.MountNum) | Args.MountNum==Obj.List.Catalog.MountNum);
            end
            
        end
        
        function VisibilityTime = leftVisibilityTime(Obj, JD)
            % Left visibility time for all targets
            % Input  : - Target object.
            %          - JD. If empty use object JD. Default is [].
            %          * see code
            % Output : - Vector of left time for target visibility [day].
            % Author : Eran Ofek (Jul 2024)
            % Example: S=telescope.Scheduler;
            %          S.generateRegularGrid;
            %          [VisibilityTime] = S.leftVisibilityTime;
            
            arguments
                Obj
                JD             = [];
                %Args.TimeRes   = 5./1440;   % time resolution [day]
            end
            RAD     = 180./pi;
            
            Args.TimeRes = Obj.TimeRes;  % Time resolution
            
            if isempty(JD)
                JD = Obj.JD;
            end
            
            [SunCrossingTime, NextIsRise] = telescope.Scheduler.nextSunHorizon(JD, Obj.GeoPos, 'AltThreshold', Obj.MaxSunAlt);
            
            Ntarget = Obj.Ntarget; %Obj.List.sizeCatalog;
            
            if NextIsRise
                VecJD = (JD:Args.TimeRes:SunCrossingTime).';
                
                Njd   = numel(VecJD);
                VisibilityCounter = zeros(Ntarget,1);
                VisibilityStatus  = true(Ntarget,1);  % become false after source is not visible for the first time
                for Ijd=1:1:Njd
                    % FFU: note that here we do not use MountNum
                    % This is incorrect and should be fixed
                    [FlagAll] = isVisible(Obj, VecJD(Ijd), 'SkipMinVisibility',true);
                    VisibilityStatus  = VisibilityStatus & FlagAll;
                    VisibilityCounter = VisibilityCounter + FlagAll.*VisibilityStatus;
                end
                VisibilityTime = VisibilityCounter .* Args.TimeRes;
            else
                % night did not started yet
                % set viaibility time to zero
                VisibilityTime = zeros(Ntarget,1);
            end
        end
    
        function Obj = popNightVisibility(Obj, JD)
            % Populate the NightVisibility matrix indicating the visibility of each source
            % as a function of time from SunSet to SunRise
            
            arguments
                Obj
                JD     = [];
                
            end
            RAD = 180./pi;
            
            if isempty(JD)
                JD = Obj.JD;
            end
            
            [SunTime]=celestial.SolarSys.sun_rise_set(JD, Obj.GeoPos./RAD, 0, 0);
            SunRise = floor(JD) +0.5 + SunTime(4);
            SunSet  = floor(JD) -0.5 + SunTime(6);
            
            VecJD = (SunSet:Obj.TimeRes:SunRise).';
            Njd   = numel(VecJD);
            Nsrc  = Obj.Ntarget; %Obj.List.sizeCatalog;
            
            Obj.NightVis = false(Nsrc, Njd);
            for Ijd=1:1:Njd
                % FFU: need to add MountNum
                Obj.NightVis(:, Ijd) = Obj.isVisible(VecJD(Ijd));
            end
            Obj.NightSunSet  = SunSet;
            Obj.NightSunRise = SunRise;
            
        end
            
        % X
        function Result=timeSinceSunSet(Obj, JD)
            % Time (days) since last Sunset.
            % Input  : - self
            %          - JD. Default is [].
            % Output : - Time (days) since last Sunset.
            % AUthor : Eran Ofek (Sep 2024)
            % Example: TS.timeSinceSunSet

            arguments
                Obj
                JD = [];
            end
            RAD = 180./pi;

            if isempty(JD)
                JD = Obj.JD;
            end
            
            VecJD = JD+(-1:0.005:1).';
            [~, SunAlt] = Obj.sun(VecJD);
            Ze = tools.find.find_local_zeros(VecJD,SunAlt);
            Flag = Ze(:,1)<JD;
            Ze  = Ze(Flag,:);
            SetJD = Ze(find(Ze(:,2)<0,1,"last"),1);

            Result = JD - SetJD;

        end
    end


    methods % counters
        function Obj=increaseCounter(Obj, Ind, LastJD, CountersName, ColLastJD)
            % Increase Global/Night counters for target
            % Input  : - Self.
            %          - Target index, or FieldName.
            %          - Value for LastJD to update in table.
            %            If empty, use current time.
            %            If NaN, do not update.
            %            Default is [].
            %          - Cell array of colun names containing counters to
            %            increase.
            %            Default is {'GlobalCounter', 'NightCounter'}.
            %          - ColLastJD. Default is 'LastJD'.
            % Output : - Updated object.
            % Author : Eran Ofek (Jul 2024)
            % Example: S.increaseCounter("1")
            
            arguments
                Obj
                Ind
                LastJD       = [];
                CountersName = {'GlobalCounter', 'NightCounter'};
                ColLastJD    = 'LastJD';
            end
                        
            Obj.initNightCounter(false);
            
            if ~isnumeric(Ind)
                Ind = strcmp(Obj.List.Catalog.(Obj.ColFieldName), Ind);
            end
            
            Nc = numel(CountersName);
            for Ic=1:1:Nc
                Obj.List.Catalog.(CountersName{Ic})(Ind) = Obj.List.Catalog.(CountersName{Ic})(Ind) + 1;
            end
            
            if isempty(LastJD)
                LastJD = celestial.time.julday();
            end
            if ~isnan(LastJD)
                Obj.List.Catalog.(ColLastJD)(Ind) = LastJD;
            end
           
        end
        
        function Result=isNewNight(Obj, JD)
            % Check if new night
            % Input  : - self.
            % Output : - true if new night.
            % Author : Eran Ofek (Sep 2024)
            % Example: S.isNewNight

            arguments
                Obj
                JD = [];
            end
            RAD = 180./pi;

            if Obj.Ntarget==0
                Result = false;
            else

                if isempty(JD)
                    JD = Obj.JD;
                end
                
                LastReset = Obj.List.Catalog.LastMaxNightReset(1);
                TimeSinceLastReset = JD - LastReset;
    
                TimeSinceLastSunSet = Obj.timeSinceSunSet(JD);
                DeltaTime = TimeSinceLastReset-TimeSinceLastSunSet;
                if DeltaTime<0.5
                    % no need to reset because already reseted 
                    Result = false;
                else
                   % new night identified
                   Result = true;
                end
            end

        end

        function Obj=initNightCounter(Obj, IsForce)
            % Set NightCounter to 0 for all targets
            % Input  : - self
            %          - Force initiate.
            %            If true then initiate.
            %            If false then initiate only if a new night.
            %            Default is false.
            % Output : - Updated object.
            % Author : Eran Ofek (Sep 2024)

            arguments
                Obj
                IsForce logical = true;
            end

            if IsForce
                InitC = true;
            else
                InitC = Obj.isNewNight;
            end

            if InitC
                Nsrc = Obj.Ntarget; %Obj.List.sizeCatalog;
                Obj.List.Catalog.NightCounter = zeros(Nsrc,1);
                Obj.List.Catalog.LastMaxNightReset = zeros(Nsrc,1) + celestial.time.julday;
            end
        end
    end

    
    methods % targets selection
        function [Result,Struct]=getTarget(Obj, ObjectIndex)
            % Get properties of selected targets by index or target name
            % Input  : - A celestial.Targets object.
            %          - Vector of indices, or cell array of target names.
            % Output : - A table with the selected targets.
            %          - A structure array with the selected targets.
            % Author : Eran Ofek (Apr 2022)
            % Example: T=celestial.Targets.generateTargetList('last');
            %          [ResT, ResS] = T.getTarget(1:2)

            arguments
                Obj
                ObjectIndex
            end

            if ~isnumeric(ObjectIndex)
                % assume TargetName is provided
                ObjectIndex = find(strcmp(Obj.FieldName,ObjectIndex));
            end

            Result = Obj.List.Catalog(ObjectIndex,:);
            if nargout>1
                Struct = table2struct(Result);
            end
        end
    
        function [Ind, RA, Dec] = getPrevTarget(Obj, Mnt, JD)
            % Get previously observed target for a given monut
            % Input  : - self.
            %          - Mount number. If empty then return [].
            %          - Current JD Default is now.
            % Output : - Index of target previously observed with the
            %            specific mount.
            %          - RA of previous target [deg].
            %          - Dec of previous target [deg].
            % Author : Eran Ofek (Oct 2025)
            % Example: [Ind, RA, Dec] = S.getPrevTarget(1)

            arguments
                Obj
                Mnt
                JD   = celestial.time.julday();
            end

            if isempty(Mnt)
                Ind = [];
                RA  = [];
                Dec = [];
            else
                Imnt = find(Obj.List.Catalog.MountNum==Mnt);

                [MaxLastJD,Imax] = max(Obj.List.Catalog.LastJD(Imnt));
                if (JD-MaxLastJD)>0.5
                    % prev obs done more than 0.5 days ago:
                    % assume previous observations are not relevant

                    Ind = [];
                    RA  = [];
                    Dec = [];
                else
                    Ind = Imnt(Imax);
                    RA  = Obj.List.Catalog.RA(Ind);
                    Dec = Obj.List.Catalog.Dec(Ind);
                end
            end

        end


        function [TargetInd, Priority, Tbl, Struct] = selectTarget(Obj, JD, Args)
            % Select best target for observation
            %   Highest priority & isVisible.
            %   If several targets with the same priority, select westward.
            % Input  : - Self.
            %          - JD. If empty, use object JD. Default is [].
            %          * ...,key,val,...
            %            'MountNum' - Mount number. If given, then will
            %                   select only targets with the specific mount
            %                   number, or NaN mount number.
            %                   If not given (empty), then choose from all.
            %                   Default is [].
            %            'SelectMethod' - If several objects with the same
            %                   priority, this is the selection method:
            %                   'westward' - westward HA.
            %                   'eastward' - eastward HA.
            %                   'first' - first in list.
            %                   'mindist' - Min. angular distance to
            %                           previous field.
            %                   'minam' - Minimum airmass.
            %                   Default is 'minam'.
            %            'IndPrev' - Index of previous observations.
            %                   If empty, will get automatically based on
            %                   the LastJD. Default is [].
            %            'UseDistW' - Logical indicating if to use distance
            %                   weights for targets allocated to specific mounts.
            %                   Default is false.
            % Output : - Target index in Obj.List.
            %          - Vector of all target priority.
            %          - Table with best target info.
            %          - Structure with best target info.
            % Author : Eran Ofek (Jul 2024)
            % Example: [TargetInd, BestPriority, Tbl, Struct] = S.selectTarget;
            %          [TargetInd, BestPriority, Tbl, Struct] = S.selectTarget(2451545.5,'MountNum',1);
            
            arguments
                Obj
                JD    = [];
                Args.MountNum     = [];
                Args.SelectMethod = 'minam'; %'mindist'; %'westward';
                Args.IndPrev      = [];
                Args.UseDistW     = true;
            end
            RAD = 180./pi;
            
            if isempty(JD)
                JD = Obj.JD;
            end
            
            W   = Obj.weight(JD);
            if Args.UseDistW
                [~, PrevRA, PrevDec] = Obj.getPrevTarget(Args.MountNum);
                if ~isempty(PrevRA) && ~isempty(PrevDec)
                    WeightD = Obj.weightDist(PrevRA, PrevDec);
                    W       = W.*WeightD;
                end
            end
            [IsV,FlagsIn] = Obj.isVisible(JD, 'MountNum',Args.MountNum);
            Priority = W.*IsV;
            % select target for observation
            [MaxPriority] = max(Priority);
            % if there are several targets with the same priority - select
            % eastward
            Iall = find(abs(MaxPriority-Priority)<0.001);
            switch lower(Args.SelectMethod)
                case 'westward'
                    [~, IndMinHA] = max(Obj.HA(Iall));
                case 'minam'
                    [~,IndMinAM] = min(Obj.AirMass(Iall));
                    IndMinHA = IndMinAM;
                case 'mindist'
                    % select based on min distance to current position
                    if isempty(Args.IndPrev)
                        [~,IndPrev] = max(Obj.List.Catalog.LastJD);
                    else
                        IndPrev = Args.IndPrev;
                    end
                    Dist = celestial.coo.sphere_dist_fast(Obj.List.Catalog.RA(Iall)./RAD,...
                                                          Obj.List.Catalog.Dec(Iall)./RAD,...
                                                          Obj.List.Catalog.RA(IndPrev)./RAD,...
                                                          Obj.List.Catalog.Dec(IndPrev)./RAD);
                    [~,IndMinHA] = min(Dist);
                    
                case 'eastward'
                    [~, IndMinHA] = min(Obj.HA(Iall));
                case 'first'
                    IndMinHA = 1;                    
                otherwise
                    error('Unknown SelectMethod option');
            end
            TargetInd = Iall(IndMinHA);
            
            if IsV(TargetInd)==0
                TargetInd = [];  %('No target to observe');
                Tbl       = [];
                Struct    = [];
            else
                [Tbl,Struct]=getTarget(Obj, TargetInd);
            end
            
        end
    end
    
    methods % priority
        function W=weight(Obj, JD, Args)
            % Calculate priority weight (without visibility) for periodic cadence
            % Input  : - Self.
            %          - JD. If empty, use object JD.
            %            Default is [].
            %          * ...,key,val,...
            %            See code.
            % Output : - Cadene Weight (without visibility information)
            % Author : Eran Ofek (Jul 2024)
            % Example: S.weight
           
            arguments
                Obj
                JD      = [];
                Args.ColLastJD  = 'LastJD';
                Args.PriorityAfterMaxN = 0.001;
            end
           
            if isempty(JD)
                JD = Obj.JD;
                HA = Obj.HA;
            else
                HA = Obj.getHA(Obj.RA, JD, Obj.GeoPos(1));
            end
            
            LastJD = Obj.List.Catalog.(Args.ColLastJD);
            
            Nsrc         = Obj.Ntarget; %Obj.List.sizeCatalog;
            NightCounter = Obj.List.Catalog.NightCounter;
            
            W            = zeros(Nsrc,1);
            Fnc0         = NightCounter==0;
            Inc0         = find(Fnc0);
            In0          = find(~Fnc0);
            
            if any((JD-LastJD)<0)
                error('JD must be larger than LastJD');
            end
            W(Inc0) = telescope.Scheduler.fermiExpWeight(JD-LastJD(Inc0), 'Cadence', Obj.List.Catalog.Cadence(Inc0),...
                                                            'WeightHigh',Obj.List.Catalog.WeightHigh(Inc0),...
                                                            'WeightLow',Obj.List.Catalog.WeightLow(Inc0),...
                                                            'CadenceRiseTime',Obj.List.Catalog.CadenceRiseTime(Inc0),...
                                                            'WeightDecayTime',Obj.List.Catalog.WeightDecayTime(Inc0));
            
            W(In0)  = telescope.Scheduler.fermiExpWeight(JD-LastJD(In0), 'Cadence', Obj.List.Catalog.NightCadence(In0),...
                                                            'WeightHigh',Obj.List.Catalog.NightWeightHigh(In0),...
                                                            'WeightLow',Obj.List.Catalog.NightWeightLow(In0),...
                                                            'CadenceRiseTime',Obj.List.Catalog.NightCadenceRiseTime(In0),...
                                                            'WeightDecayTime',Obj.List.Catalog.NightWeightDecayTime(In0));
            
            % Add BasePriority
            W = W + Obj.List.Catalog.BasePriority;
            
            MaxNC = Obj.List.Catalog.MaxNightN;
            FlagNC = NightCounter>=MaxNC;
            % This line is responsible for issue #638
            %W(FlagNC) = Obj.List.Catalog.BasePriority(FlagNC);
            % Fixed by setting the priority to a low number
            W(FlagNC) = Args.PriorityAfterMaxN;

            % treat MaxCounter
            FlagGC = Obj.List.Catalog.GlobalCounter>=Obj.List.Catalog.MaxCounter;
            W(FlagGC) = Args.PriorityAfterMaxN;
                        
            % Add extra priority to targets in HA range
            % only if this is the first observation during the night
            HA_Day  = HA./360;  % [day]
            
            Flag_HA = HA_Day> Obj.List.Catalog.MinHA1 & HA_Day<Obj.List.Catalog.MaxHA1 & Obj.List.Catalog.NightCounter==0;
            W(Flag_HA) = W(Flag_HA) + Obj.List.Catalog.ExtraPriorityHA(Flag_HA);
            
            % Check MaxNightCounter
            %Flag_MNC = Obj.List.Catalog.NightCounter>=Obj.List.Catalog.MaxNightCounter;
            %W(Flag_MNC) = Obj.List.Catalog.BasePriority(Flag_MNC);
            
        end

        function W=weightDist(Obj, RA, Dec, Args)
            % Weight targets by distance from a given position (RA, Dec)
            %   Weight of the form DistWeightNorm.*(1+Dist).^-WeightDistPL
            % Input  : - self.
            %          - RA [deg].
            %          - Dec [deg].
            %          * ...,key,val,...
            %            'DistWeightNorm' - DistWeightNorm factor.
            %                   If empty, use data from target list with
            %                   column name provided in DistWeightNormCol.
            %                   If doesn't exist, the use 1.
            %                   Default is 1.01
            %            'DistWeightPL' - Like 'DistWeightNorm', but for
            %                   the power-law index DistWeightPL.
            %                   If doesb't exist use 0.
            %                   Default is 0.01.
            %            'DistwWeightNormCol' - Column name containing
            %                   DistWeightNorm.
            %                   Default is 'DisrWeightNorm'.
            %            'DistwWeightPLCol' - Column name containing
            %                   DistWeightPL.
            %                   Default is 'DisrWeightPL'.
            % Output  : - Weights per target.
            % Author : Eran Ofek (Oct 2025)
            % Example: W=S.weightDist(RA, Dec)

            arguments
                Obj 
                RA 
                Dec 
                Args.DistWeightNorm   = 1.01;
                Args.DistWeightPL     = 0.01;
                Args.DistWeightNormCol= 'DistWeightNorm';
                Args.DistWeightPLCol  = 'DistWeightPL';
            end

            RAD = 180./pi;

            Dist = celestial.coo.sphere_dist_fast(RA./RAD, Dec./RAD, Obj.List.Catalog.RA./RAD, Obj.List.Catalog.Dec./RAD);

            if isempty(Args.DistWeightNorm)
                if tools.table.isColumn(Obj.List.Catalog, Args.DistWeightNormCol)
                    DistWeightNorm = Obj.List.Catalog.(Args.DistWeightNormCol);
                else
                    DistWeightNorm = 1;
                end
            else
                DistWeightNorm = Args.DistWeightNorm;
            end
            if isempty(Args.DistWeightPL)
                if tools.table.isColumn(Obj.List.Catalog, Args.DistWeightPLCol)
                    DistWeightPL = Obj.List.Catalog.(Args.DistWeightPLCol);
                else
                    DistWeightPL = 0;
                end
            else
                DistWeightPL = Args.DistWeightPL;
            end

            W    = DistWeightNorm./((1+Dist.*RAD).^DistWeightPL );

        end
    end
    
    methods % simulations
        function [TargetSt]=simulate(Obj, Args)
            % Simulate scheduler and target selection
            % Example: S = telescope.Scheduler;
            %          S.generateRegularGrid;
            %          S.simulate;

           
            arguments
                Obj
                Args.Init logical  = false;
                Args.StartJD    = 2451545.0;
                Args.StopJD     = 2451545.0+10;
                Args.TimeStep   = 440./86400;
                Args.Verbose logical  = true;
                Args.Plot logical     = true;
            end
            
            if Args.Init
                Obj.generateRegularGrid;
            end
            
            Obj.UseRealTime = false;  % simulation mode
            
            VecJD = (Args.StartJD:Args.TimeStep:Args.StopJD).';
            % calc Sun Alt to skip daytime
            
            [~,SunAlt] = Obj.sun(VecJD);
            VecJD      = VecJD(SunAlt<Obj.MaxSunAlt);
            Njd        = numel(VecJD);
            
            Ic         = 0;
            Inc        = 0;
            ColorV     = colororder;
            Ncolor     = size(ColorV,1);
            for Ijd=1:1:Njd
                JD = VecJD(Ijd);
                Obj.JD = JD;
                
                if Ijd==1 || (JD-VecJD(Ijd-1))>0.1
                    % begining of night 
                    % init NightCounter (set to 0 at begining of night)
                    Obj.initNightCounter;
                    Inc = Inc + 1; % Night counter
                    %Inc
                end
                
       %problems:
       %no cadence observations...
       %night or over night...   
                
                % select target for observation
                [TargetInd, AllPriority, Tbl, Struct] = Obj.selectTarget(JD);
                                
                % Increase counters and update LastJD
                Obj.increaseCounter(TargetInd, JD);
                
                % Update priority
                Obj.List.Catalog.Priority = AllPriority;
                
%                 if TargetInd==424
%                     % bug in MinVisibility - reject all based on
%                     % MinVisibility...
%                     'b'
%                 end
                if Args.Verbose
                    [~,SunAlt] = Obj.sun(JD);
                    Time = convert.time(JD,'JD','StrDate');
                    
                    fprintf('Time=%s    SunAlt=%6.2f  TargetInd=%d  P=%7.3f\n', Time{1}, SunAlt, TargetInd, AllPriority(TargetInd));

                end
                
                if Ijd==1 && Args.Plot
                    axesm ('aitoff', 'Frame', 'on', 'Grid', 'on');
                    hold on;
                end
                
                if ~isempty(TargetInd)
                    Ic = Ic + 1;
                    TargetSt(Ic).TargetInd = TargetInd;
                    TargetSt(Ic).JD  = JD;
                    TargetSt(Ic).RA  = Struct.RA;
                    TargetSt(Ic).Dec = Struct.Dec;
                    [~,~,AM] = Obj.azalt(JD);
                    [TargetSt(Ic).AM]  = AM(TargetInd);
                    
                    if Args.Plot
                        TargetNC = Obj.List.Catalog.NightCounter(TargetInd);
                        Hp=plotm(TargetSt(Ic).Dec, TargetSt(Ic).RA,'.','MarkerSize',14);
                        %Hp.Color = ColorV(mod(Inc, Ncolor) + 1,:);
                        Hp.Color = ColorV(mod(TargetNC, Ncolor) + 1,:);
                        drawnow;
                    end
                end
            
            
                %if isempty(TargetInd)
                %    'No Target'
                %end
                %'a';
            end
            
            
        end
    end
    
    methods % targets search
        function Ind=searchFieldName(Obj, SearchFN, Args)
            % Search target list by FieldName (exact or substring)
            % Input  : - self.
            %          - FieldName string to search.
            %            If numeric, then will be converted to string.
            %          * ...,key,val,...
            %            'Exact' - If true use strcmpi, else use contains.
            %                   Default is false.
            % Output : - Vector of indices of found targets.
            % Author : Eran Ofek (Nov 2024)
            % Example: S.searchFieldName(1000)
            
            arguments
                Obj(1,1)
                SearchFN
                Args.Exact logical   = false;
            end
            
            if isnumeric(SearchFN)
                SearchFN = num2str(SearchFN);
            end
            
            if Args.Exact
                Ind = find(strcmpi(Obj.List.Catalog.FieldName, SearchFN));
            else
                Ind = find(contains(Obj.List.Catalog.FieldName, SearchFN));
            end
        end
            
        function Ind=coneSearch(Obj, RA, Dec, SearchRadius, Args)
            % Search indices of targets in list by coordinates
            % Input  : - self.
            %          - J2000.0 RA. Sexagesimal char array or numeric.
            %          - J2000.0 Dec. Sexagesimal char array or numeric.
            %          - Search radius. Default is 1000.
            %          * ...,key,val,...
            %            'CooUnits' - Input coordinates units: 'rad'|'deg'.
            %                   Default is 'deg'.
            %            'SearchRadiusUnits' - Search radius units.
            %                   Default is 'arcsec'.
            % Output : - Indices of targets in list found in conde serch.
            % Author : Eran Ofek (Nov 2024)
            % Example: S.coneSearch(1,1,1e4)
            
            arguments
                Obj(1,1)
                RA
                Dec
                SearchRadius             = 1000;
                Args.CooUnits            = 'deg';
                Args.SearchRadiusUnits   = 'arcsec';
            end
           
            RAD = 180./pi;
            
            SearchRadiusRad = convert.angular(Args.SearchRadiusUnits, 'rad', SearchRadius);
            if ischar(RA) && ischar(Dec)
                % assume input coo is in sexagesimal
                
                RA  = celestial.coo.convertdms(RA, 'gH', 'r');
                Dec = celestial.coo.convertdms(Dec, 'gD', 'r');
            else
                Conv = convert.angular(Args.CooUnits, 'rad');
                RA   = RA.*Conv;
                Dec  = Dec.*Conv;
            end
            
            D = celestial.coo.sphere_dist_fast(RA, Dec, Obj.List.Catalog.RA./RAD, Obj.List.Catalog.Dec./RAD);
            Ind = find(D<SearchRadiusRad);
            
        end
        
        
    end
    
    methods % edit table
        function Obj=editInspectTable(Obj, Args)
            % edit and inspect scheduler list
            % Input  : - self.
            %          * ...,key,val,...
            %            'SaveAs' - The name of the variable containing the
            %                   table, in the matlab base session.
            %                   This object will be modified when the table
            %                   is edited.
            %                   Default is 'S.List.Catalog'.
            %            See more options in code.
            % Output : - self.
            % Author : Eran Ofek (May 2025)
            % Example. ObsS.editInspectTable

            arguments
                Obj
                Args.SaveAs            = 'ObsS.List.Catalog';
                Args.Position          = [];
                Args.InspectFun        = {}
                % syntax error, solve it and uncomment!
%                                      {@(x,y) disp(x),...
%                                       @(x,y) web(VO.search.simbad_url(x.RA./(180./pi), x.Dec./(180./pi)).URL),...
%                                       @(x,y) web(VO.NED.ned_link(x.RA./(180./pi), x.Dec./(180./pi)).URL),...
%                                       @(x,y) web(VO.SDSS.navigator_link(x.RA./(180./pi), x.Dec./(180./pi)).URL),...
%                                       @(x,y) web(VO.DECaLS.decals_viewer_link(x.RA./(180./pi), x.Dec./(180./pi)).URL),...
%                                       @(x,y) web(VO.PS1.navigator_link(x.RA./(180./pi), x.Dec./(180./pi)).URL),...
%                                       @(x,y) telescope.obs.daily_observability([35 30]./(180./pi), celestial.time.julday, x.RA./(180./pi), x.Dec./(180./pi)),...
%                                       @(x,y) telescope.obs.yearly_observability(floor(celestial.time.jd2year(celestial.time.julday)), [x.RA./(180./pi), x.Dec./(180./pi)], [35 30]./(180./pi),0,2,0),...
%                                       };
    
                Args.InspectFunArgs    = {{},{},{},{}, {}, {}, {}, {}};
                Args.FunName           = {"Display Line", "SIMBAD", "NED", "SDSS", "DECaLS", "PS1", "Daily Observability", "Yearly Observability"};
            end

            tools.gui.editInspectTable(Obj.List.Catalog, 'InspectFun',Args.InspectFun, 'InspectFunArgs',Args.InspectFunArgs, 'FunName',Args.FunName, 'AddLineNumber',false, 'SaveObj',Args.SaveAs);

            

        end
    
        function Obj=cleanTargets(Obj, Args)
            % Clean targets from list if StopJD exceeds current JD.
            % Input  : - self.
            %          * ...,key,val,...
            %            'ClaenOld' - Clean targets if their StopJD<current
            %                   JD. Default is true.
            % Output : - self updated.
            % Author : Eran Ofek (Jun 2025)
            % Example: S.cleanTargets

            arguments
                Obj
                Args.CleanOld   = true;
                Args.SaveTargetList   = '~/Scheduler/TargetList.mat';  % if empty, then do not save TargetList after update, otherwise path+file name to save
                %Args.CleanOwner = {};
            end

            JD = celestial.time.julday;
            if Args.CleanOld
                Obj.Logger.msgLog(LogLevel.Info,...
                    "purging targets with StopJD older than now");
                FlagGood = Obj.List.Catalog.StopJD>JD;
                Obj.Logger.msgLog(LogLevel.Info,...
                    sprintf("%d total targets, %d can be dropped",...
                            Obj.Ntarget,sum(~FlagGood)));
                Obj.List.Catalog = Obj.List.Catalog(FlagGood,:);
                % recalculate Ntarget
                Obj.Ntarget = size(Obj.List.Catalog,1);
                Obj.Logger.msgLog(LogLevel.Info,...
                   sprintf("there are now %d targets",Obj.Ntarget));
                % backup latest version of target list
                if ~isempty(Args.SaveTargetList)
                    Tbl = Obj.List.Table;
                    save('-v7.3',Args.SaveTargetList,'Tbl');
                end
            end


        end
    end
    
    methods % plots
        function dailyObservability(Obj, Ind, JD)
            % Daily observability plot for target
            % Input  : - Self.
            %          - Target index, or a two element vector of
            %            [RA, Dec] (deg).
            %          - JD. If empty, use object JD. Default is [].
            % Output : null
            % Author : Eran Ofek (Jul 2024)
            % Example: S.dailyObservability(1000)
            
            arguments
                Obj
                Ind
                JD   = [];
            end
            RAD = 180./pi;
            
            if isempty(JD)
                JD = Obj.JD;
            else
                if numel(JD)>1
                    JD = celestial.time.julday(JD);
                end
            end
                        
            if numel(Ind)==2
                RA  = Ind(1)./RAD;
                Dec = Ind(2)./RAD;
            else
                RA  = Obj.List.Catalog.RA(Ind)./RAD;
                Dec = Obj.List.Catalog.Dec(Ind)./RAD;
            end
            telescope.obs.daily_observability(Obj.GeoPos(1:2)./RAD, JD, RA, Dec);
        end
        
        function yearlyObservability(Obj, Ind, Year, AirMassLimit)
            % Yearly observability plot for target
            % Input  : - Self.
            %          - Target index, or a two element vector of
            %            [RA, Dec] (deg).
            %          - Year. Default is 2024.
            %          - AirMass limit. Default is 2.
            % Output : null
            % Author : Eran Ofek (Jul 2024)
            % Example: S.yearlyObservability(1000)
            
            arguments
                Obj
                Ind
                Year         = 2024;
                AirMassLimit = 2;
            end
            RAD = 180./pi;            
                        
            if numel(Ind)==2
                RA  = Ind(1)./RAD;
                Dec = Ind(2)./RAD;
            else
                RA  = Obj.List.Catalog.RA(Ind)./RAD;
                Dec = Obj.List.Catalog.Dec(Ind)./RAD;
            end
            telescope.obs.yearly_observability(Year, [RA, Dec], Obj.GeoPos(1:2)./RAD, 0, AirMassLimit, 0);
        end
        
    end
    
    methods % plots
        function Hp=plot(Obj, Args)
            % plot a sky map with fields position in Aitoff projection.
            % Input  : - self.
            %          * ...,key,val,...
            %            'FieldAndVal' - a cell array of pairs of
            %                   arguments: field name and its value.
            %                   Only fields with these values will be
            %                   selected. Default is {}.
            %            'MarkerSize' - Default is 14.
            %            'Color' - Default is 'b'.
            % Output : - Figure handle. The figure is in hold on mode.
            % Example: S.plot
            %          S.plot('FieldAndVal',{'MountNum',1})    

            arguments
                Obj
                Args.FieldAndVal  = {};
                Args.MarkerSize   = 14;
                Args.Color        = 'b';
            end

            if isempty(Args.FieldAndVal)
                F = true(Obj.Ntarget,1);
            else
                Nf = numel(Args.FieldAndVal);
                F = true(Obj.Ntarget,1);
                for If=1:2:Nf-1
                    Field = Args.FieldAndVal{If};
                    Val   = Args.FieldAndVal{If+1};
                    F = F & Obj.List.Catalog.(Field) == Val;
                end
            end

            axesm ('aitoff', 'Frame', 'on', 'Grid', 'on');
            hold on;
               
            if any(F)    
                Hp=plotm(Obj.Dec(F), Obj.RA(F),'.');
                Hp.MarkerSize = Args.MarkerSize;
                Hp.Color      = Args.Color;
            end
            %Hp.Color = ColorV(mod(Inc, Ncolor) + 1,:);
            %Hp.Color = ColorV(mod(TargetNC, Ncolor) + 1,:);
            %drawnow;
        end

        %function plotScatter
        %    % 
        %
        %end
        
        function plotMountConstraints(Obj, Mounts)
            % Plot Az/Alt mount constraints
            % Input  : - self.
            %          - Mounts to plot. Default is (1:1:12)
            % Output : plot the Az vs. Alt mount constraints per mount.
            % Author : Eran Ofek (Feb 2025)
            % Example: CMC = tools.cell.sprintf2cell('MountConst%d.txt',(1:1:12)');
            %          S.populateMountAltConstraints(CMC);
            %          S.plotMountConstraints([1 3])
        
            arguments
                Obj(1,1)
                Mounts = (1:1:12);
            end
                   
            %Nmnt = numel(Obj.MountAltConstraints);
            Nmnt = numel(Mounts);
            [Colors,Markers] = plot.colorMarkerOrder;
            for Im=1:1:Nmnt
                Imnt = Mounts(Im);
                H=plot(Obj.MountAltConstraints(Imnt).Con(:,1), Obj.MountAltConstraints(Imnt).Con(:,2));
                H.Color = Colors(Imnt,:);
                H.LineStyle = Markers{Imnt};
                hold on;
            end
            axis([0 360 0 90]);
            
            CellMnt = num2cell(Mounts);
            Str  = {'M%d'};
            Cell = tools.cell.cell_sprintf(repmat(Str,Nmnt,1), CellMnt(:));
            legend(Cell{:}, 'Location','NorthEast')
        end
            
    end

    
    methods (Static)  % static utilities
        function [Alt, Az, dAlt, dAz] = sunAlt(JD, GeoPos)
            % Return Sun geometric Alt and Az [no refraction] (Static)
            % Input  : - Vector of JD
            %          - Geo pos [Lon, Lat] in deg.
            % Output : - Sun Alt [deg].
            %          - Sun Az [deg]
            %          - Sun dAlt/dt [deg/sec]
            %          - Sun dAz/dt [deg/sec]
            % Author : Eran Ofek (Jan 2022)
            % Example: [Alt, Az] = telescope.Scheduler.sunAlt(2451545, [1 1])
            
            RAD = 180./pi;
            
            [RA, Dec] = celestial.SolarSys.suncoo(JD, 'a');
            RA  = RA.*RAD;
            Dec = Dec.*RAD;
            LST     = celestial.time.lst(JD, GeoPos(1)./RAD, 'm').*360;  % [deg]
            HA      = LST - RA;
            [Az,Alt]= celestial.coo.hadec2azalt(HA./RAD, Dec./RAD, GeoPos(2)./RAD);
            Az  = Az.*RAD;
            Alt = Alt.*RAD;
            
            if nargout>2
                JD1 = JD + 1./86400;
                [RA, Dec] = celestial.SolarSys.suncoo(JD1, 'a');
                RA  = RA.*RAD;
                Dec = Dec.*RAD;
                LST     = celestial.time.lst(JD1, GeoPos(1)./RAD, 'm').*360;  % [deg]
                HA      = LST - RA;
                [Az1,Alt1] = celestial.coo.hadec2azalt(HA./RAD, Dec./RAD, GeoPos(2)./RAD);
                Az1  = Az1.*RAD;
                Alt1 = Alt1.*RAD;
                dAlt = Alt1 - Alt;
                dAz  = Az1 - Az;
            end
            
        end

        function TargetName = radec2name(RA,Dec, Fun)
            % given RA/Dec [deg] generate names in cell array %03d+%02d
            % Input  : - RA [deg].
            %          - Dec [deg].
            %          - Function for calculating the RA/Dec number.
            %            Default is @round.
            % Output : - Cell array of strings of the format %03d+%02d.
            % Author : Eran Ofek (Dec 2022)
            % Example: telescope.Scheduler.radec2name(20,10)

            arguments
                RA
                Dec
                Fun = @round;
            end
            
            RA  = mod(RA, 360);

            Ntarget      = numel(RA);
            TargetName  = cell(Ntarget,1);
            Sign = sign(Dec);
            for Itarget=1:1:Ntarget
                if Sign(Itarget)>0 
                    TargetName{Itarget} = sprintf('%03d+%02d', Fun(RA(Itarget)), Fun(abs(Dec(Itarget))));
                else
                    TargetName{Itarget} = sprintf('%03d-%02d', Fun(RA(Itarget)), Fun(abs(Dec(Itarget))));
                end
            end
        end
                            
        function [Time, IsRise] = nextSunHorizon(JD, GeoPos, Args)
            % look for next Sun horizon crossing (including refraction)
            % Input  : - JD
            %          - GeoPos [Lon Lat] in deg.
            %            Default is [35 32].
            %          * ...,key,val,...
            %            'AltThreshold' - Default is -0.8333 deg (for
            %                       rise/set).
            %            'Step' - Initial step size [min]. Default is 10.
            % Output : - UTC JD of next sun crossing the horizon.
            %          - A logical flag indicating if rise (true), or set
            %            (false).
            % Author : Eran Ofek (Jan 2022)
            % Example: [Time, IsRise] = telescope.Scheduler.nextSunHorizon
            
            arguments
                JD           = celestial.time.julday;
                GeoPos       = [35 32];
                
                Args.AltThreshold  = -0.83333;  % [deg]
                Args.Step          = 10;    % [min]
            end
            RAD           = 180./pi;
            MIN_IN_DAY    = 1440;
            
            VecJD = JD + (0:Args.Step:MIN_IN_DAY).'./MIN_IN_DAY;

            [SunAlt] = telescope.Scheduler.sunAlt(VecJD, GeoPos);
            %SunAlt1 = celestial.Targets.sunAlt(VecJD, GeoPos);
            
            DiffSign  = [0; diff(sign(SunAlt))];
            Iapprox   = find(abs(DiffSign) == 2, 1, 'first');
            JDapprox  = VecJD(Iapprox);
            Range     = [JDapprox - 2.*(Args.Step+2)./MIN_IN_DAY, JDapprox + 2.*(Args.Step+2)./MIN_IN_DAY];
            
            if sign(DiffSign(Iapprox))==-1
                % set
                IsRise = false;
            else
                % rise
                IsRise = true;
            end
                       
            Time = tools.find.fun_binsearch(@celestial.Targets.sunAlt, Args.AltThreshold, Range, 0.1./1440, GeoPos);
            
        end
        
        function [RA, Dec] = earthShadow(JD, Dist, Args)
            % Calculate the J2000.0 equatorial coordinates of the Earth shadow at a given height
            % Input  : - JD (UT1 time scale).
            %          - Topocentric distance to point in shadow for which to
            %            calculate the position. Default is 42164 km.
            %            If empty, use default.
            %          * ...,key,val,...
            %            'DistUnits' - Default is 'km'.
            %            'GeoPos' - [Lon, Lat, Height] must be in [rad, rad, m].
            %                   Default is [35 32 0]./(180./pi);  % [rad rad m]
            %            'RefEllipsoid' - Default is 'WGS84'.
            %            'OutUnitsDeg' - Output is in degrees. Default is true.
            % Output : - J2000.0 RA of shadow point.
            %          - J2000.0 Dec of shadow point.
            %          - J2000.0 RA of anti Sun direction.
            %          - J2000.0 Dec of anti Sun direction.
            % Author : Eran Ofek (Jan 2022)
            % Example:
            % [RA,Dec]=celestial.Targets.earthShadow(2451545 +(0:0.1:365)');

            arguments
                JD
                Dist                      = 42164;
                Args.DistUnits            = 'km';
                Args.GeoPos               = [35 32 0]./(180./pi);  % [rad rad m]
                Args.RefEllipsoid         = 'WGS84';
                Args.OutUnitsDeg logical  = true;
            end
            Cell = namedargs2cell(Args);
            [RA, Dec] = celestial.SolarSys.earthShadowCoo(JD, Dist, Cell{:});
        end
        
        function W=fermiExpWeight(T, Args)
            % fermi-rise exp-decay weight function for cadence priority
            % Input  : - Time now - Time of last observations.
            %          * ...,key,val,...
            %            'Cadence' - Cadence. Default is 0.7.
            %            'WeightHigh' - Max Weight following Fermi
            %                   rise. Default is 1.1
            %            'WeightLow' - Min Weight following the exp.
            %                   decay. Default is 1.
            %            'CadenceRiseTime' - Fermi rise time scale.
            %                   Default is 0.5.
            %            'WeightDecayTime' - Exp. decay time scale.
            %                   Default is 2.
            % Output : - Vector of weights.
            % Author : Eran Ofek (Dec 2022)
            % Example: t=(0:0.01:10)';
            %          W=telescope.Scheduler.fermiExpWeight(t);
           
            arguments
                T
                Args.Cadence          = 0.7;  % Cadence
                Args.WeightHigh       = 1.1;  % WeightHigh
                Args.WeightLow        = 1.0;  % WeightLow
                Args.CadenceRiseTime  = 0.5;  % CadenceRise
                Args.WeightDecayTime  = 2; %-20;    % Use - for rising
            end
            
            Ones = ones(size(T));
            Args.Cadence    = Args.Cadence.*Ones;
            Args.WeightHigh = Args.WeightHigh.*Ones;
            Args.WeightLow  = Args.WeightLow.*Ones;
            Args.CadenceRiseTime = Args.CadenceRiseTime.*Ones;
            Args.WeightDecayTime = Args.WeightDecayTime.*Ones;
                        
            W = Ones;
            FlagR = T<Args.Cadence;
            
            W(FlagR)  = Args.WeightHigh(FlagR)./(1 + exp(-(T(FlagR)-Args.Cadence(FlagR))./Args.CadenceRiseTime(FlagR)));
            W(~FlagR) = Args.WeightLow(~FlagR) + (Args.WeightHigh(~FlagR)-Args.WeightLow(~FlagR)).*exp(-(T(~FlagR)-Args.Cadence(~FlagR))./Args.WeightDecayTime(~FlagR));        
            
        end
        
    end
    
    methods (Static)  % in other files / unitTest
        Result = unitTest
    end 

end
    
