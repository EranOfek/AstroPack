function [AD, Info] = matchKnown(AD, Args)
    % Match the transient candidates of a visit to known galaxies, stars, asteroids and comets.
    %   The candidates are in the CatData of the AstroZOGY pairs (after
    %   AstroDiff.findTransients). As in pipelineII, the following columns
    %   are added to CatData (each matcher can be switched off):
    %   1. Galaxies: imProc.match.match2Galaxies (GAL_N, GAL_DIST, ...).
    %   2. Stars: imProc.match.match2Stars (STAR_N, STAR_DIST, STAR_PROB,
    %      GAIA_BP, GAIA_RP, ...), with a Gaia cone search per pair: the
    %      half diagonal of the image plus 'StarConeMargin', only the
    %      columns used by match2Stars, and the proper motion applied to
    %      the visit epoch (the median of the New epochs).
    %   3. Asteroids: celestial.OrbitalEl.searchMinorPlanetsNearPosition
    %      around the visit center, at the median New epoch and at the
    %      median Ref epoch, and imProc.match.match2solarSystem: positive
    %      candidates (SCORE>0) at the New epoch (N_DistMP, N_MagMP), and
    %      negative candidates at the Ref epoch (R_DistMP, R_MagMP).
    %   4. Comets: the same search with the comet elements; a comet closer
    %      than the matched asteroid replaces it in the same columns.
    %   AstroDiff.measureTransients reads GAIA_BP and GAIA_RP (the color
    %   correction of Scorr), so it must be called after this function.
    %   Moved from pipeline.last.pipes.pipelineII (section 8, the catalog
    %   matching).
    % Input  : - An AstroZOGY object array of the pairs of one visit, with
    %            the candidates in CatData.
    %          * ...,key,val,...
    %            'MatchGalaxies' - Default is true.
    %            'match2GalaxiesArgs' - A cell array of arguments to pass to
    %                   imProc.match.match2Galaxies. Default is {}.
    %            'MatchStars' - Default is true.
    %            'GaiaCatName' - The Gaia catalog name (e.g., from the
    %                   AST_CAT header keyword of the New images).
    %                   Default is 'GAIADR3'.
    %            'GaiaProperMotion' - Apply the Gaia proper motion to the
    %                   visit epoch. Default is true.
    %            'StarConeMargin' - The margin [arcsec] added to the Gaia
    %                   cone; must exceed the match2Stars search radius.
    %                   Default is 300.
    %            'StarCols' - The Gaia columns to read. Default is the
    %                   columns used by applyProperMotion and match2Stars.
    %            'match2StarsArgs' - A cell array of arguments to pass to
    %                   imProc.match.match2Stars. Default is {}.
    %            'PixScale' - Pixel scale [arcsec/pix]. Default is 1.25.
    %            'MatchAsteroids' - Default is true.
    %            'MatchComets' - Default is true (needs 'MatchAsteroids').
    %            'INPOP' - A populated celestial.INPOP object. If empty, one
    %                   is built with populateAll. Default is [].
    %            'OrbEl' - The asteroid orbital elements
    %                   (celestial.OrbitalEl). If empty, the 'merge' set is
    %                   loaded. Default is [].
    %            'GeoPos' - Geodetic position of the observer
    %                   [Lon (deg), Lat (deg), Height (m)]. If empty,
    %                   geocentric. Default is [35.05 30.04 415].
    %            'AsteroidLimMag' - Default is 21.5.
    %            'AsteroidSearchRad' - Default is 10 [arcsec].
    %            'CometSearchRad' - Default is 90 [arcsec].
    % Output : - The AstroZOGY object array (CatData is modified).
    %          - Info: a structure with one element per pair in the fields:
    %            .NCand - Number of candidates.
    %            .NStarCat - Number of Gaia stars read for the pair.
    %            .NGal - Number of candidates with a galaxy match.
    %            .NStar - Number of candidates with a star match.
    %            .NMPNew, .NMPRef - Number of positive (negative)
    %                   candidates matched to an asteroid or a comet.
    %            and the visit level fields:
    %            .VisitJD - The epoch of the Gaia proper motion.
    %            .NAstNew, .NAstRef - Number of asteroids found near the
    %                   visit at the New (Ref) epoch.
    %            .NComNew, .NComRef - The same for comets.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [AD, Info] = pipeline.last.transients.matchKnown(AD, 'GaiaCatName','GAIADR3');

    arguments
        AD AstroZOGY
        Args.MatchGalaxies logical      = true;
        Args.match2GalaxiesArgs cell    = {};
        Args.MatchStars logical         = true;
        Args.GaiaCatName                = 'GAIADR3';
        Args.GaiaProperMotion logical   = true;
        Args.StarConeMargin             = 300;
        Args.StarCols                   = {'RA','Dec','Epoch','Plx','ErrPlx','PMRA','ErrPMRA','PMDec','ErrPMDec', ...
                                           'radial_velocity','astrometric_excess_noise', ...
                                           'phot_bp_mean_mag','phot_rp_mean_mag','in_qso_candidates','in_galaxy_candidates'};
        Args.match2StarsArgs cell       = {};
        Args.PixScale                   = 1.25;
        Args.MatchAsteroids logical     = true;
        Args.MatchComets logical        = true;
        Args.INPOP                      = [];
        Args.OrbEl                      = [];
        Args.GeoPos                     = [35.05 30.04 415];
        Args.AsteroidLimMag             = 21.5;
        Args.AsteroidSearchRad          = 10;
        Args.CometSearchRad             = 90;
    end

    Rad2Arcsec = 3600.*180./pi;
    Arcsec2Rad = 1./Rad2Arcsec;

    Nobj = numel(AD);
    Info.NCand    = zeros(Nobj,1);
    Info.NStarCat = nan(Nobj,1);
    Info.NGal     = nan(Nobj,1);
    Info.NStar    = nan(Nobj,1);
    Info.NMPNew   = nan(Nobj,1);
    Info.NMPRef   = nan(Nobj,1);
    Info.VisitJD  = NaN;
    Info.NAstNew  = NaN;
    Info.NAstRef  = NaN;
    Info.NComNew  = NaN;
    Info.NComRef  = NaN;
    for Iobj=1:1:Nobj
        Info.NCand(Iobj) = AD(Iobj).CatData.sizeCatalog;
    end

    if Nobj>0
        % centers of the sub-images and of the visit (issue #528)
        C_RA  = zeros(Nobj,1);
        C_Dec = zeros(Nobj,1);
        for Iobj=1:1:Nobj
            C_RA(Iobj)  = convert.angular('deg','rad',AD(Iobj).HeaderData.getVal('RA'));
            C_Dec(Iobj) = convert.angular('deg','rad',AD(Iobj).HeaderData.getVal('Dec'));
        end
        [C_RA_med, C_Dec_med] = celestial.polygon.meanCoo(C_RA(:), C_Dec(:), 'CooUnits','rad');

        % 1. galaxies
        if Args.MatchGalaxies
            imProc.match.match2Galaxies(AD, Args.match2GalaxiesArgs{:});
            for Iobj=1:1:Nobj
                Info.NGal(Iobj) = countMatched(AD(Iobj).CatData, 'GAL_N');
            end
        end

        % 2. stars: Gaia per sub-image (issue #1387), proper motion to the
        % visit epoch (issue #1348)
        if Args.MatchStars
            VisitJD = NaN;
            if Args.GaiaProperMotion
                VisitJD = nan(Nobj,1);
                for Iobj=1:1:Nobj
                    ValJD = imProc.cat.gaiaEpoch(AD(Iobj).New, true);
                    if ~isempty(ValJD)
                        VisitJD(Iobj) = ValJD;
                    end
                end
                VisitJD = median(VisitJD, 'omitnan');
            end
            Info.VisitJD = VisitJD;
            for Iobj=1:1:Nobj
                [Ny, Nx] = AD(Iobj).sizeImage;
                StarRadius = (sqrt(Nx.^2 + Ny.^2)./2.*Args.PixScale + Args.StarConeMargin).*Arcsec2Rad;
                StarCat = catsHTM.cone_search(Args.GaiaCatName, C_RA(Iobj), C_Dec(Iobj), ...
                    StarRadius, 'RadiusUnits','rad', 'OutType','AstroCatalog', 'Columns',Args.StarCols);
                if isfinite(VisitJD) && ~isemptyCatalog(StarCat) && any(strcmp(StarCat.ColNames, 'Epoch'))
                    StarCat = imProc.cat.applyProperMotion(StarCat, StarCat.getCol('Epoch'), VisitJD, ...
                                                           'EpochInUnits','j', 'CreateNewObj',false);
                end
                StarCat.sortrows('Dec');
                Info.NStarCat(Iobj) = StarCat.sizeCatalog;
                imProc.match.match2Stars(AD(Iobj), StarCat, Args.match2StarsArgs{:});
                Info.NStar(Iobj) = countMatched(AD(Iobj).CatData, 'STAR_N');
            end
            clear StarCat;
        end

        % 3. asteroids, at the New and Ref epochs
        if Args.MatchAsteroids
            GeoPos = Args.GeoPos;
            if numel(GeoPos)==3
                GeoPos(1:2) = GeoPos(1:2).*pi./180;
            end
            if isempty(Args.INPOP)
                INPOP = celestial.INPOP;
                INPOP.populateAll;
            else
                INPOP = Args.INPOP;
            end
            if isempty(Args.OrbEl)
                OrbElMerge = celestial.OrbitalEl.loadSolarSystem('merge');
            else
                OrbElMerge = Args.OrbEl;   % not modified by the search (it works on a copy)
            end

            % the distance from the visit center to the farthest
            % sub-image, plus the width of a sub-image
            SubImageWidth = AD(1).sizeImage.*Args.PixScale.*Arcsec2Rad;
            MaxDistRad = max(celestial.coo.sphere_dist(C_RA, C_Dec, C_RA_med, C_Dec_med, 'rad'), [], 'all');
            MaxDistRad = MaxDistRad + SubImageWidth;

            NewJulDay = median(arrayfun(@(x) x.New.julday, AD));
            RefJulDay = median(arrayfun(@(x) x.Ref.julday, AD));
            SearchArgs = {'TimeScale','UTC', 'INPOP',INPOP, 'CooUnits','rad', 'SearchRadiusUnits','rad', ...
                          'QuickSearchBuffer',500, 'MagLimit',Args.AsteroidLimMag, ...
                          'RefEllipsoid','WGS84', 'GeoPos',GeoPos, ...
                          'OutUnitsDeg',true, 'Integration',true};
            AstCatNew = OrbElMerge.searchMinorPlanetsNearPosition(NewJulDay, C_RA_med, C_Dec_med, MaxDistRad, SearchArgs{:});
            AstCatRef = OrbElMerge.searchMinorPlanetsNearPosition(RefJulDay, C_RA_med, C_Dec_med, MaxDistRad, SearchArgs{:});
            Info.NAstNew = AstCatNew.sizeCatalog;
            Info.NAstRef = AstCatRef.sizeCatalog;

            % positive candidates at the New epoch, negative ones at the
            % Ref epoch
            for Iobj=Nobj:-1:1
                Scores = AD(Iobj).CatData.getCol('SCORE');
                NumRows = numel(Scores);
                NewSrcsIndx = Scores>0;
                RefSrcsIndx = Scores<0;
                NewSrcs = AD(Iobj).CatData.selectRows(NewSrcsIndx);
                RefSrcs = AD(Iobj).CatData.selectRows(RefSrcsIndx);

                [~,~,NewSrcs] = imProc.match.match2solarSystem(NewSrcs, 'InCooUnits','deg', ...
                                'SourcesColDistName','N_DistMP', 'AstCat',AstCatNew, ...
                                'JD',NewJulDay, 'AddMag2Obj',true, ...
                                'ColMag','Mag', 'ObjColMag','N_MagMP', ...
                                'SearchRadius',Args.AsteroidSearchRad, 'GeoPos',GeoPos);
                [~,~,RefSrcs] = imProc.match.match2solarSystem(RefSrcs, 'InCooUnits','deg', ...
                                'SourcesColDistName','R_DistMP', 'AstCat',AstCatRef, ...
                                'JD',RefJulDay, 'AddMag2Obj',true, ...
                                'ColMag','Mag', 'ObjColMag','R_MagMP', ...
                                'SearchRadius',Args.AsteroidSearchRad, 'GeoPos',GeoPos);

                N_DistMP = colOrNaN(NewSrcs, 'N_DistMP', NewSrcsIndx, NumRows);
                N_MagMP  = colOrNaN(NewSrcs, 'N_MagMP',  NewSrcsIndx, NumRows);
                R_DistMP = colOrNaN(RefSrcs, 'R_DistMP', RefSrcsIndx, NumRows);
                R_MagMP  = colOrNaN(RefSrcs, 'R_MagMP',  RefSrcsIndx, NumRows);
                AD(Iobj).CatData.insertCol([N_DistMP, N_MagMP, R_DistMP, R_MagMP], Inf, ...
                                           {'N_DistMP','N_MagMP','R_DistMP','R_MagMP'}, ...
                                           {'arcsec','mag','arcsec','mag'});
            end
            clear AstCatNew AstCatRef OrbElMerge;

            % 4. comets, at the New and Ref epochs
            if Args.MatchComets
                OrbElComet = celestial.OrbitalEl.loadSolarSystem('comet');
                CometArgs = {'TimeScale','UTC', 'INPOP',INPOP, 'CooUnits','rad', 'SearchRadiusUnits','rad', ...
                             'OutUnitsDeg',true, 'Integration',false, 'GeoPos',GeoPos};
                ComCatNew = OrbElComet.searchMinorPlanetsNearPosition(NewJulDay, C_RA_med, C_Dec_med, MaxDistRad, CometArgs{:});
                ComCatRef = OrbElComet.searchMinorPlanetsNearPosition(RefJulDay, C_RA_med, C_Dec_med, MaxDistRad, CometArgs{:});
                Info.NComNew = size(ComCatNew.Catalog,1);
                Info.NComRef = size(ComCatRef.Catalog,1);
                AD = matchComets(AD, ComCatNew, 1,  'N_DistMP', 'N_MagMP', Args.CometSearchRad.*Arcsec2Rad, Rad2Arcsec);
                AD = matchComets(AD, ComCatRef, -1, 'R_DistMP', 'R_MagMP', Args.CometSearchRad.*Arcsec2Rad, Rad2Arcsec);
            end

            for Iobj=1:1:Nobj
                Info.NMPNew(Iobj) = sum(isfinite(AD(Iobj).CatData.getCol('N_DistMP')));
                Info.NMPRef(Iobj) = sum(isfinite(AD(Iobj).CatData.getCol('R_DistMP')));
            end
        end
    end
end


function N = countMatched(Cat, ColName)
    % number of catalog rows with a positive match count
    N = NaN;
    if Cat.isColumn(ColName)
        N = sum(Cat.getCol(ColName)>0);
    end
end


function Col = colOrNaN(Srcs, ColName, Indx, NumRows)
    % a column of the selected rows, put back in the full catalog length
    Col = nan(NumRows,1);
    if Srcs.isColumn(ColName)
        Col(Indx) = double(Srcs.getCol(ColName));
    end
end


function AD = matchComets(AD, ComCat, Sign, DistCol, MagCol, RadiusRad, Rad2Arcsec)
    % match the positive (Sign=1) or negative (Sign=-1) candidates to the
    % comets; a comet closer than the matched asteroid replaces it
    if size(ComCat.Catalog,1) > 0
        ComCat.sortrows('Dec');
        [CometLon, CometLat] = ComCat.getLonLat('rad');
        ComMags = ComCat.getCol('Mag');
        for Iobj=1:1:numel(AD)
            Scores = AD(Iobj).CatData.getCol('SCORE');
            SrcsIndx = Sign.*Scores > 0;
            Srcs = AD(Iobj).CatData.selectRows(SrcsIndx);
            [RA, Dec] = Srcs.getLonLat('rad');
            ComMatches = VO.search.search_sortedlat_multi([CometLon, CometLat], RA, Dec, -RadiusRad);
            ComMatchsInd = find(vertcat(ComMatches.Nmatch) > 0);
            if ~isempty(ComMatchsInd)
                MPDist = AD(Iobj).CatData.getCol(DistCol);
                MPMag  = AD(Iobj).CatData.getCol(MagCol);
                MPDistOnly = MPDist(SrcsIndx);
                MPMagOnly  = MPMag(SrcsIndx);
                for Im=1:1:numel(ComMatchsInd)
                    I = ComMatchsInd(Im);
                    OldDist = MPDistOnly(I);
                    [NewDist, Imin] = min(ComMatches(I).Dist);
                    NewDist = NewDist.*Rad2Arcsec;
                    if isnan(OldDist) || (NewDist < OldDist)
                        MPDistOnly(I) = NewDist;
                        % the closest comet (pipelineII takes all of Ind1,
                        % which fails if two comets match one candidate)
                        MPMagOnly(I) = ComMags(ComMatches(I).Ind1(Imin));
                    end
                end
                MPDist(SrcsIndx) = MPDistOnly;
                MPMag(SrcsIndx)  = MPMagOnly;
                AD(Iobj).CatData.replaceCol(MPDist, DistCol);
                AD(Iobj).CatData.replaceCol(MPMag,  MagCol);
            end
        end
    end
end
