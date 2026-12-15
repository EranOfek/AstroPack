function Result = unitTest()
    % unitTest for celestial.healpix
    
	%io.msgStyle(LogLevel.Test, '@start', 'test started');
    RAD = 180./pi;
        
    % test celestial.healpix.ang2pix and celestial.healpix.pix2ang
      
    %% celestial.healpix  nest2xyf & xyf2nest
    NSide = 8;         
    Pix=(0:767); 
    [X,Y,F] = celestial.healpix.nest2xyf(NSide, Pix);
    [p] = celestial.healpix.xyf2nest(NSide,X,Y,F);
    if max(abs(Pix-double(p)))>0
        error('Problem with celestial.healpix.nest2xyf or celestial.healpix.xyf2nest');
    end

    %% celestial.healpix.pixRadius
    NSide = [1 2 4 8 16 64 256];
    [R, MaxR] = celestial.healpix.pixRadius(NSide);
    % cap area equals pixel area
    if max(abs(2.*pi.*(1-cos(R)) ./ (4.*pi./(12.*NSide.^2)) - 1)) > 1e-10
        error('Problem with celestial.healpix.pixRadius: equal-area radius');
    end
    % healpy max_pixrad values
    MaxRHealpy = [0.8410686705679302 0.48146047147606696 0.2543334045529589 ...
                  0.13042543553450464 0.06601476143251347 0.01665302521141051 0.004172560737300081];
    if max(abs(MaxR./MaxRHealpy - 1)) > 1e-12 || ~isequal(size(MaxR), size(NSide))
        error('Problem with celestial.healpix.pixRadius: max radius');
    end

    %% celestial.healpix.healpixVertices (vs healpy.boundaries, step=1)
    [Lon, Lat] = celestial.healpix.healpixVertices(16, [197; 31], 'nested');
    LonHealpy = [0.99959766 0.91629786 0.96664389 1.04719755; ...
                 0.98174770 0.93266032 0.98174770 1.03083509];
    LatHealpy = [1.00181067 0.94842784 0.89458259 0.94842784; ...
                 0.52359878 0.47611906 0.42977543 0.47611906];
    if max(abs([Lon(:) - LonHealpy(:); Lat(:) - LatHealpy(:)])) > 1e-7
        error('Problem with celestial.healpix.healpixVertices: corners differ from healpy');
    end
    % ring numbering gives the same corners
    [Lon0, Lat0] = celestial.healpix.mex.pix2ang_nested(16, [197; 31]);
    PixRing = celestial.healpix.mex.ang2pix_ring(16, Lon0, Lat0);
    [LonR, LatR] = celestial.healpix.healpixVertices(16, double(PixRing), 'ring');
    if max(abs([LonR(:) - Lon(:); LatR(:) - Lat(:)])) > 1e-12
        error('Problem with celestial.healpix.healpixVertices: ring and nested differ');
    end

    %% celestial.healpix.coneSearch: cone smaller than a pixel returns its pixel
    Pix0 = celestial.healpix.mex.ang2pix_nested(4, 1, 0.5);
    Pix  = celestial.healpix.coneSearch(4, 1, 0.5, 1e-4);
    if ~any(Pix==Pix0)
        error('Problem with celestial.healpix.coneSearch: small cone misses the centre pixel');
    end

    %% celestial.healpix.findNeighbors
    RAD = 180./pi;
    Pix=(1:1e5);
    In1 =celestial.healpix.findNeighbors(2.^16,Pix);
    In2 = celestial.healpix.mex.neighbors_nested(2.^16, int64(Pix));

    [Lon0,Lat0]=celestial.healpix.pix2ang(2.^16, Pix);
    Lon0 = Lon0(:).';
    Lat0 = Lat0(:).';
    [Lon,Lat]=celestial.healpix.pix2ang(2.^16,In1(:)); 

    Lon=reshape(Lon,size(In1));
    Lat=reshape(Lat,size(In1));
    D=celestial.coo.sphere_dist_fast(Lon,Lat,Lon0,Lat0);
    MinD = min(D.*180./pi.*3600, [], 'all');
    MaxD = max(D.*180./pi.*3600, [],'all');

    if MinD<3 || MaxD>5 || sum(In1-In2 > 0,'all') > 0
        error('Problem with celestial.healpix.findNeighbors');
    end

    %% celestial.healpix.findNeighbors: all pixels on all faces (#1534)
    % compare with the official HEALPix library and check symmetry
    for NSide = [1 4 32]
        NPix  = 12.*NSide.^2;
        Pix   = int64(0:NPix-1);
        Out   = celestial.healpix.findNeighbors(NSide, Pix);
        Ref   = int64(celestial.healpix.mex.neighbors_nested(NSide, Pix));
        Valid = Ref >= 0;
        Bad   = any(Valid & Out ~= Ref, 1);
        % 7-neighbour pixels: the duplicate must be one of the valid neighbours
        for J = find(any(~Valid, 1))
            Bad(J) = Bad(J) | ~all(ismember(Out(~Valid(:,J),J), Ref(Valid(:,J),J)));
        end
        if any(Bad)
            error('Problem with celestial.healpix.findNeighbors: %d pixels differ from HEALPix at NSide=%d', sum(Bad), NSide);
        end

        % if j is a neighbour of i, then i is a neighbour of j
        I   = repmat(Pix, 8, 1);
        Adj = sparse(double(I(:))+1, double(Out(:))+1, 1, NPix, NPix) > 0;
        Adj = Adj & ~speye(NPix);
        if ~isequal(Adj, Adj.')
            error('Problem with celestial.healpix.findNeighbors: neighbour relation not symmetric at NSide=%d', NSide);
        end
    end


    %% celestial.healpix.pixCoversPolygon: every overlapping crop is found (#1557)
    % simulated 1726 pix crops at random positions and rotations around an
    % area: mid-Dec, high Dec near RA=0, two areas with a missing neighbour
    % (Nside 2^6 pixels with 7 neighbours), and near both poles. The old search
    % in a 3x3 block of Nside 2^6 pixels misses crops in all but the first area.
    Stream  = RandStream('mt19937ar', 'Seed',1557);
    HalfRef = 1716.*1.25./3600./sqrt(2);   % centre to corner [deg]
    HalfCr  = 1726.*1.25./3600./sqrt(2);
    Ncrop   = 3000;
    AreaCoo = [202.45 47.38; 358.06 70.47; 0.82 42.13; 179.18 -42.13; 116.26 88.97; 63.74 -88.97];
    for Iarea = 1:size(AreaCoo,1)
        RA0  = AreaCoo(Iarea,1);
        Dec0 = AreaCoo(Iarea,2);
        [LatP, LonP] = reckon(Dec0, RA0, HalfRef, (45:90:315).');
        Upix = celestial.healpix.pixCoversPolygon([mod(LonP,360), LatP], 'RA0',RA0, 'Dec0',Dec0);

        [LatC, LonC] = reckon(Dec0, RA0, 0.5+0.36.*rand(Stream,1,Ncrop), 360.*rand(Stream,1,Ncrop));
        Rot = 360.*rand(Stream,1,Ncrop);
        [LatV, LonV] = reckon(repmat(LatC,4,1), repmat(LonC,4,1), HalfCr, (45:90:315).' + Rot);
        Overlap = celestial.polygon.isSpherePolyIntersect(mod(LonP,360), LatP, mod(LonV,360), LatV);
        UpixC   = celestial.healpix.pix2uniqueId(2^8, celestial.healpix.ang2pix(2^8, mod(LonC,360)./RAD, LatC./RAD));
        Missed  = Overlap(:) & ~ismember(double(UpixC(:)), double(Upix));
        if ~any(Overlap) || any(Missed)
            error('Problem with celestial.healpix.pixCoversPolygon: %d of %d overlapping crops missed at RA %.2f Dec %.2f', ...
                  sum(Missed), sum(Overlap), RA0, Dec0);
        end
    end

    %% nestedNeighbors(NSide, Pix)
    % NSide = 8;
    % Pix   = (0:1:767);
    % PN    = celestial.healpix.nestedNeighbors(NSide, Pix);
    % 
    % [Lon0, Lat0] = celestial.healpix.pix2ang(NSide, Pix);
    % [Lon, Lat] = celestial.healpix.pix2ang(NSide, PN);
    % Lon = reshape(Lon, size(PN));
    % Lat = reshape(Lat, size(PN));
    % 
    % D = celestial.coo.sphere_dist_fast(Lon0.', Lat0.', Lon, Lat);

    %%
    
    % cone search
    RA  = 200.67; % 50.; 
    Dec = 50.4; % 30.;
    Nside = 2^8; % 16;
    Rad   = 10; %deg
    
    R1 = celestial.healpix.coneSearchRecur(Nside,RA,Dec,Rad,'RadiusUnits','deg','CooUnits','deg');
    R2 = celestial.healpix.coneSearch(Nside,RA,Dec,Rad,'RadiusUnits','deg','CooUnits','deg');    
%     R2 = celestial.healpix.coneSearch(Nside,RA/RAD,Dec/RAD,Rad/RAD);
    
    [Lon1, Lat1] = celestial.healpix.pix2ang(Nside, R1, 'CooUnits','deg');
    [Lon2, Lat2] = celestial.healpix.pix2ang(Nside, R2, 'CooUnits','deg');
     
    figure(1); clf; hold off
    plot(RA,Dec,'+','Color','black','LineWidth',3);
    xlabel 'RA'; ylabel 'Dec'
    hold on    
    plot(Lon1,Lat1,'*','Color','red');
    plot(Lon2,Lat2,'o','Color','blue');
    
    try
        Command = sprintf('python3 ~/matlab/AstroPack/matlab/astro/+celestial/+healpix/healpix_cone_search.py %d %.2f %.2f %.2f', Nside, RA, Dec, Rad);
        [Status, R00] = system(Command);    
        R0 = unique(str2num(R00));
        [Lon0, Lat0] = celestial.healpix.pix2ang(Nside, R0, 'CooUnits','deg');
        plot(Lon0,Lat0,'d','Color','cyan','LineWidth',1);
    catch
        fprintf('astropy error: %s \n',Status);
    end
    
    Result = true;
	%io.msgStyle(LogLevel.Test, '@passed', 'test passed');
end
