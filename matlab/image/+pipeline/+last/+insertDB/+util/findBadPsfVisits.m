function [Crops, Visits] = findBadPsfVisits(Args)
    % Find the visits whose coadd PSF was spoiled by a very bright star or a planet (issue #1514)
    %     False sources in the halo of a very bright star or a planet are taken as PSF
    %     stars, and the PSF of the visit coadd of that crop becomes too wide. These
    %     visits are to be processed again (pipelineI selects the PSF stars on Gaia
    %     since 59863f57b) before their catalogs go into the database.
    %     The search uses the coadd image headers in the database (image_visit) only.
    %     A crop is selected if
    %       1. PSF_AF_4 < MaxAF4: too little of the PSF light within 7 pix, and
    %       2. SPATQ95/SPATQ50 > MinSpatQRatio: the sources are concentrated in a part
    %          of the crop, as in a halo, and
    %       3. a star with V < StarMaxV is within StarDist pix of the crop center, or a
    %          planet (Planets) within PlanetDist deg at the time of the visit.
    %     Near a star with V < StarNoSpatQV condition 2 is not required (it misses some
    %     crops near Mizar), except for the cameras NoSpatQCameras, whose crops are often
    %     out of focus.
    %     Condition 1 alone selects mostly out-of-focus crops, and conditions 1 and 2
    %     without 3 select many crops for which no cause was found; they are not listed.
    %     Do not select by PIPEVER: all the versions so far are affected.
    %     On 2026-12-22 this gave 2,098 crops in 1,813 visits (0.4% of the visits).
    % Input  : * ...,key,val,...
    %            'Rows'          - A table of image_visit rows to search instead of the
    %                              database, with the columns of the query (see Cols below).
    %                              Default is [] (query the database).
    %            'Where'         - An additional SQL condition on image_visit, e.g.
    %                              'diryear >= 2025'. Default is '' (all the rows).
    %            'MaxAF4'        - Condition 1, upper limit of PSF_AF_4. Default is 0.8.
    %            'MinSpatQRatio' - Condition 2, lower limit of SPATQ95/SPATQ50. Default is 3.
    %            'StarMaxV'      - Condition 3, faintest star [V mag]. Default is 4.
    %            'StarDist'      - Condition 3, largest distance of the star from the crop
    %                              center [pix]. Default is 1400 (0.49 deg).
    %            'PixScale'      - Pixel scale ["/pix]. Default is 1.25.
    %            'Planets'       - Planets for condition 3. Default is
    %                              ["Venus", "Mars", "Jupiter", "Saturn"].
    %            'PlanetDist'    - Largest distance of the planet from the crop center [deg].
    %                              Default is 0.9 (Jupiter and Saturn spoil crops up to ~0.88 deg).
    %            'StarNoSpatQV'  - Near a star brighter than this [V mag] condition 2 is not
    %                              required. Default is 2.6.
    %            'NoSpatQCameras' - Cameras that always need condition 2.
    %                              Default is ["LAST.01.06.01", "LAST.01.10.02"].
    %            'BasePath'      - Roots of the archive, searched in this order: the visit
    %                              directory is <BasePath>/<camera>/<yyyy>/<mm>/<dd>/proc/<visit>
    %                              under the first root where it exists, else under the
    %                              first root (PathExists false). Default is
    %                              ["/bigdata3/projects/last/data", "/mnt/euclid/last/data"],
    %                              the roots on archimedes: the first has 1752 of the 1832 visits
    %                              of 2026-12-23 (older months are links into /bigdata2), the
    %                              second the remaining ones (2023). Elsewhere give the roots
    %                              of that computer.
    %            'CropFile'      - CSV file for the Crops table. Default is '' (not written).
    %            'VisitFile'     - CSV file for the Visits table. Default is '' (not written).
    %            'Table'         - The coadd header table. Default is 'image_visit'.
    %            'Db*'           - Database parameters, as in pipeline.last.insertDB.dailySummary.
    %                              DbHost default is 'euclid', DbName 'last1'.
    %            'DbPass'        - The DB password. Default is '' (from Passwords.yml, PassKey).
    %            'PassKey'       - Passwords.yml entry of the DB password. Default is 'last'.
    % Output : - Table of the selected crops, one row each: VisitPath, Camera, Date
    %            (yyyy/mm/dd of the directory), Visit, FieldID, CropID, PipeVer, PSF_AF_4,
    %            SpatQRatio, Near (the star, "V=<mag> RA=<deg> Dec=<deg>", or the planet),
    %            NearDist [deg], NeedSpatQ (condition 2 was required), FileName.
    %          - Table of the visits, one row each: VisitPath, Camera, Date, Visit,
    %            FieldID, Ncrops, Crops (crop numbers), MinPSF_AF_4, Near (all the causes),
    %            and PathExists (the directory was found).
    % Author : D. Kovaleva (Dec 2026)
    % Example: [Crops, Visits] = pipeline.last.insertDB.util.findBadPsfVisits('VisitFile','~/i1514_visits.csv');
    %          [Crops, Visits] = pipeline.last.insertDB.util.findBadPsfVisits('Where','diryear = 2026', 'BasePath',"/bigdata3/projects/last/data");

    arguments
        Args.Rows                = [];
        Args.Where               = '';
        Args.MaxAF4              = 0.8;
        Args.MinSpatQRatio       = 3;
        Args.StarMaxV            = 4;
        Args.StarDist            = 1400;
        Args.PixScale            = 1.25;
        Args.Planets             = ["Venus", "Mars", "Jupiter", "Saturn"];
        Args.PlanetDist          = 0.9;
        Args.StarNoSpatQV        = 2.6;
        Args.NoSpatQCameras      = ["LAST.01.06.01", "LAST.01.10.02"];
        Args.BasePath            = ["/bigdata3/projects/last/data", "/mnt/euclid/last/data"];
        Args.CropFile            = '';
        Args.VisitFile           = '';
        Args.Table               = 'image_visit';
        Args.DbHost              = 'euclid';
        Args.DbName              = 'last1';
        Args.DbUser              = 'default';
        Args.DbPort              = 9000;
        Args.DbPass              = '';
        Args.PassKey             = 'last';
        Args.AstroDBPassFile     = '~/.astropack/Passwords.yml';
    end

    % the coadd headers with condition 1, from the database unless they are given
    Cols = ["projname", "diryear", "dirmon", "dirday", "subdir", "fieldid", "cropid", "filename", ...
            "pipever", "ra", "dec", "jd", "psf_af_4", "spatq50", "spatq95"];
    Rows = Args.Rows;
    if isempty(Rows)
        Rows = queryRows(Cols, Args);
    end
    Rows = Rows(Rows.psf_af_4 < Args.MaxAF4, :);
    % one row per crop of a visit, in case a header was inserted twice
    [~, Iu] = unique(Rows(:, ["projname", "diryear", "dirmon", "dirday", "subdir", "cropid"]), 'stable');
    Rows = Rows(Iu, :);

    % condition 2: sources concentrated in a part of the crop
    Ratio = double(Rows.spatq95) ./ double(Rows.spatq50);
    Spat  = Ratio > Args.MinSpatQRatio;

    % condition 3, stars: the brightest catalog star within StarDist of the crop center
    Pos = unitVector(double(Rows.ra), double(Rows.dec));
    [StarDist, StarIdx, Star] = nearestStar(Pos, Args.StarMaxV, Args.StarDist .* Args.PixScale ./ 3600);
    NearStar = isfinite(StarDist);
    % stars bright enough to need no condition 2, except on the listed cameras
    VeryBright = NearStar & Star(max(StarIdx, 1), 3) < Args.StarNoSpatQV;
    VeryBright = VeryBright & ~ismember(string(Rows.projname), Args.NoSpatQCameras);

    % condition 3, planets: the nearest planet at the time of the visit
    [PlanetDist, PlanetName] = nearestPlanet(Pos, visitJD(Rows), Args.Planets);
    NearPlanet = PlanetDist < Args.PlanetDist;

    % the selection: conditions 2 and 3, or a very bright star alone
    Use = (Spat & (NearStar | NearPlanet)) | VeryBright;
    Crops = cropTable(Rows(Use, :), Ratio(Use), Star, StarIdx(Use), StarDist(Use), NearStar(Use), ...
                      PlanetName(Use), PlanetDist(Use), ~VeryBright(Use));
    Visits = visitTable(Crops);

    % the full paths: the visit directories are looked for under the roots of the archive
    [Full, Visits.PathExists] = findDirs(Visits.VisitPath, string(Args.BasePath));
    [~, Loc] = ismember(Crops.VisitPath, Visits.VisitPath);
    Crops.VisitPath  = Full(Loc);
    Visits.VisitPath = Full;

    % the output files
    if ~isempty(Args.CropFile)
        writetable(Crops, Args.CropFile);
    end
    if ~isempty(Args.VisitFile)
        writetable(Visits, Args.VisitFile);
    end
end

% internal functions

function Rows = queryRows(Cols, Args)
    % The image_visit rows with condition 1, as a table
    Pass = Args.DbPass;
    % the password from Passwords.yml, as the other insertDB functions do
    if isempty(Pass)
        Configuration.getSingleton().loadFile(Args.AstroDBPassFile);
        PM   = PasswordsManager;
        Pass = PM.search(Args.PassKey).Pass;
    end
    DB = db.mex.ClickHouseClient(Args.DbHost, Args.DbPort, Args.DbUser, Pass);
    % condition 1 in the query keeps the result small (~55,000 of 11 million rows)
    Where = sprintf('psf_af_4 < %.6g', Args.MaxAF4);
    if strlength(Args.Where) > 0
        Where = sprintf('%s AND (%s)', Where, Args.Where);
    end
    Rows = query(DB, sprintf('SELECT %s FROM %s.%s WHERE %s', strjoin(Cols, ', '), Args.DbName, Args.Table, Where));
end

function U = unitVector(RA, Dec)
    % Unit vectors (N x 3) of equatorial coordinates [deg]
    U = [cosd(Dec).*cosd(RA), cosd(Dec).*sind(RA), sind(Dec)];
end

function [Dist, Idx, Star] = nearestStar(Pos, MaxV, MaxDist)
    % The brightest star with V < MaxV within MaxDist [deg] of every position.
    % Dist [deg] is NaN and Idx 0 where there is none; Star: the catalog [RA Dec rad, V, ...].
    Star = cats.bright.mag6;
    % the stars bright enough, brightest first, so that the first one found is kept
    Star = sortrows(Star(Star(:,3) < MaxV, :), 3);
    Dist = nan(size(Pos, 1), 1);
    Idx  = zeros(size(Pos, 1), 1);
    % one star at a time: a few hundred stars, no N_crop x N_star matrix
    for Is = 1:size(Star, 1)
        D   = acosd(min(1, Pos * unitVector(rad2deg(Star(Is,1)), rad2deg(Star(Is,2))).'));
        New = D < MaxDist & Idx == 0;
        Dist(New) = D(New);
        Idx(New)  = Is;
    end
end

function JD = visitJD(Rows)
    % JD of every visit: the header JD, or the local midnight of the directory date
    JD = double(Rows.jd);
    % ~0.8 day after 0h UT of the evening's date, as in the list of 2026-12-22
    Bad = ~(JD > 2.4e6);
    JD(Bad) = juliandate(datetime(double(Rows.diryear(Bad)), double(Rows.dirmon(Bad)), double(Rows.dirday(Bad)))) + 0.8;
end

function [Dist, Name] = nearestPlanet(Pos, JD, Planets)
    % Distance [deg] of the nearest of Planets from every position, and its name.
    % Low-accuracy ephemeris (~1'), precessed from the equinox of date to J2000.
    Dist = inf(size(Pos, 1), 1);
    Name = strings(size(Pos, 1), 1);
    % one ephemeris per day: the planets move less than 0.25 deg a day
    [Day, ~, Iday] = unique(round(JD));
    for Ip = 1:numel(Planets)
        Eq = celestial.SolarSys.planet_lowephem(Day, char(Planets(Ip)), 'Earth', 'RectEq', 'date');
        % the precession of every day to J2000
        for Id = 1:numel(Day)
            Eq(Id,:) = (celestial.coo.rotm_coo('p', Day(Id)) * Eq(Id,:).').';
        end
        Eq = Eq ./ vecnorm(Eq, 2, 2);
        % the distance from every crop at the day of its visit
        D   = acosd(min(1, sum(Pos .* Eq(Iday,:), 2)));
        New = D < Dist;
        Dist(New) = D(New);
        Name(New) = Planets(Ip);
    end
end

function Crops = cropTable(Rows, Ratio, Star, StarIdx, StarDist, NearStar, PlanetName, PlanetDist, NeedSpatQ)
    % The table of the selected crops, with the visit path relative to the archive root;
    % a star is named rather than a planet if both are near
    Date = compose("%04d/%02d/%02d", double(Rows.diryear), double(Rows.dirmon), double(Rows.dirday));
    Camera = string(Rows.projname);
    Visit  = string(Rows.subdir);
    % the cause: the star, else the planet
    Near     = PlanetName;
    NearDist = PlanetDist;
    Is = find(NearStar);
    Near(Is)     = compose("V=%.2f RA=%.3f Dec=%+.3f", Star(StarIdx(Is),3), rad2deg(Star(StarIdx(Is),1)), rad2deg(Star(StarIdx(Is),2)));
    NearDist(Is) = StarDist(Is);
    % the visit directory under the archive root
    VisitPath = Camera + "/" + Date + "/proc/" + Visit;
    Crops = table(VisitPath, Camera, Date, Visit, string(Rows.fieldid), double(Rows.cropid), string(Rows.pipever), ...
                  double(Rows.psf_af_4), round(Ratio, 2), Near, round(NearDist, 3), NeedSpatQ, string(Rows.filename), ...
                  'VariableNames', ["VisitPath", "Camera", "Date", "Visit", "FieldID", "CropID", "PipeVer", ...
                                    "PSF_AF_4", "SpatQRatio", "Near", "NearDist", "NeedSpatQ", "FileName"]);
    Crops = sortrows(Crops, ["VisitPath", "CropID"]);
end

function Visits = visitTable(Crops)
    % One row per visit, with its listed crops and their causes
    Names = ["VisitPath", "Camera", "Date", "Visit", "FieldID", "Ncrops", "Crops", "MinPSF_AF_4", "Near"];
    % no visit found: an empty table with the same columns
    if isempty(Crops)
        Text   = strings(0, 1);
        Visits = table(Text, Text, Text, Text, Text, zeros(0, 1), Text, zeros(0, 1), Text, 'VariableNames', Names);
        return
    end
    [VisitPath, First, G] = unique(Crops.VisitPath, 'stable');
    Ncrops = accumarray(G, 1);
    % the crops and the causes of each visit as text
    Cropst = splitapply(@(C) strjoin(string(C.'), " "), Crops.CropID, G);
    Near   = splitapply(@(N) strjoin(unique(N, 'stable'), "; "), Crops.Near, G);
    MinAF  = splitapply(@min, Crops.PSF_AF_4, G);
    Visits = table(VisitPath, Crops.Camera(First), Crops.Date(First), Crops.Visit(First), Crops.FieldID(First), ...
                   Ncrops, Cropst, MinAF, Near, ...
                   'VariableNames', Names);
end

function [Full, Found] = findDirs(Rel, Roots)
    % Full path of every visit directory: under the first root where it exists, else under the first root
    Full  = Roots(1) + "/" + Rel;
    Found = false(size(Rel));
    % the roots in their order; a directory found is not looked for further
    for Ir = 1:numel(Roots)
        Try = find(~Found);
        Is  = arrayfun(@(P) isfolder(Roots(Ir) + "/" + P), Rel(Try));
        Full(Try(Is))  = Roots(Ir) + "/" + Rel(Try(Is));
        Found(Try(Is)) = true;
    end
end
