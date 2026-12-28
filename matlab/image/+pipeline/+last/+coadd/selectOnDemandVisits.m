function Sel = selectOnDemandVisits(Par, DB, Window, Radius, Args)
    % Select the visits of an on-demand coadd: those whose crops cover a circle around the position
    %   The crops (visit coadd crops of last1.image_visit) are searched by
    %   the position and points on the circle, in the JD range and quality
    %   limits of the request, or taken from its list of image IDs. A visit
    %   (crops of one telescope in one visit folder) is used if its crops
    %   together cover the circle; with a list of image IDs, only the
    %   listed crops count. The coverage is tested on sample points: the
    %   center, 'Npoints' points on the circle and half as many at half the
    %   radius, each of which must be inside a crop of the visit (the crops
    %   of a camera overlap, so the circle has no hole between them). Then
    %   the visits are filtered by their FWHM (the median of their crops
    %   that hold a sample point), sorted from the sharpest, and the first
    %   MaxNepoch are kept.
    % Input  : - The request, as read by pipeline.last.queryDB.readOnDemandRequest
    %            (RA, Dec, RangeJD, ImageIds, Constraints). Its Constraints
    %            are applied per crop: give the FWHM limit in 'MaxFWHM'.
    %          - A client of the LAST database (see pipeline.last.queryDB.onDemandDB).
    %          - The pixel grid of the coadd (see pipeline.last.coadd.onDemandWindow):
    %            its WCS and PosXY draw the circle.
    %          - Radius of the circle [arcsec]. 0 for the position only.
    %          * ...,key,val,...
    %            'MaxFWHM' - Maximum FWHM of a visit [arcsec]. Default is Inf.
    %            'MaxNepoch' - Maximum number of visits. Default is 1000.
    %            'Npoints' - Number of points on the circle (search points
    %                   and coverage sample points). Default is 32.
    %            'GroupByFields' - Columns that define a visit.
    %                   Default is ["mountnum","camnum","diryear","dirmon","dirday","subdir"]
    %                   (as buildRefImages for v1 inputs).
    %            'PixScale' - Pixel scale of the window [arcsec]. Default is 1.25.
    % Output : - A structure with the fields:
    %            Visits - A table of the selected visits, sharpest first:
    %                   the GroupByFields, fwhm (median FWHM), midjd
    %                   (median), ncrop (number of crops found).
    %            GroupByFields - The columns that define a visit.
    %            CropIds - With a list of image IDs: the IDs of the crops
    %                   of the selected visits (string); else empty.
    %            NotFound - The requested image IDs not found or not
    %                   passing the quality limits (string).
    %            CropsFound, VisitsFound - Numbers found.
    %            RejectedCoverage, RejectedFWHM, RejectedCap - Numbers of
    %                   visits rejected: circle not covered, FWHM above
    %                   the limit, beyond MaxNepoch.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: W   = pipeline.last.coadd.onDemandWindow(260.5709627, 58.8638455, 1716, 1716);
    %          Sel = pipeline.last.coadd.selectOnDemandVisits(Par, DB, W, 30, 'MaxFWHM',4);

    arguments
        Par struct
        DB
        Window struct
        Radius(1,1) double {mustBeNonnegative}
        Args.MaxFWHM(1,1) double    = Inf;
        Args.MaxNepoch(1,1) double  = 1000;
        Args.Npoints(1,1) double    = 32;
        Args.GroupByFields string   = ["mountnum","camnum","diryear","dirmon","dirday","subdir"];
        Args.PixScale(1,1) double   = 1.25;
    end

    RAD = 180./pi;
    % the circle: points on its edge (drawn in the window pixels), and the sample
    % points of the coverage test: center, edge, half radius (the center only for 0)
    Theta  = (0:Args.Npoints-1).'.*2.*pi./Args.Npoints;
    [CirRA, CirDec] = Window.WCS.xy2sky(Window.PosXY(1) + Radius./Args.PixScale.*cos(Theta), ...
                                        Window.PosXY(2) + Radius./Args.PixScale.*sin(Theta), 'OutUnits','deg');
    Half   = Theta(1:2:end);
    [HalfRA, HalfDec] = Window.WCS.xy2sky(Window.PosXY(1) + 0.5.*Radius./Args.PixScale.*cos(Half), ...
                                          Window.PosXY(2) + 0.5.*Radius./Args.PixScale.*sin(Half), 'OutUnits','deg');
    Sample = [Par.RA, Par.Dec];
    if Radius>0
        Sample = [Sample; CirRA, CirDec; HalfRA, HalfDec];
    end
    Sample = Sample./RAD;

    % the crops: at the position and, for a circle, on its edge
    SearchRA  = Par.RA;
    SearchDec = Par.Dec;
    if Radius>0
        SearchRA  = [SearchRA; CirRA];
        SearchDec = [SearchDec; CirDec];
    end
    Fields = ["id_coadd","filename","midjd","fwhm","ra1","ra2","ra3","ra4","dec1","dec2","dec3","dec4", Args.GroupByFields];
    [Crops, Sel.NotFound] = pipeline.last.queryDB.searchOnDemandImages(Par, DB, 'SelectFields',unique(Fields,'stable'), ...
                                                                      'RA',SearchRA, 'Dec',SearchDec);
    Sel.CropsFound = height(Crops);

    % the visits and, for each, whether its crops cover the circle, and its FWHM
    Nvisit = 0;
    Keys   = table();
    if ~isempty(Crops)
        [Grp, Keys] = findgroups(Crops(:, Args.GroupByFields));
        Nvisit = height(Keys);
    end
    Covered = false(Nvisit,1);
    FWHM    = nan(Nvisit,1);
    MidJD   = nan(Nvisit,1);
    Ncrop   = zeros(Nvisit,1);
    for Iv=1:1:Nvisit
        In = find(Grp==Iv);
        % each sample point inside a crop of the visit; the crops that hold a point
        Inside   = false(size(Sample,1),1);
        OnCircle = false(numel(In),1);
        for Ic=1:1:numel(In)
            Corners = double([Crops.ra1(In(Ic)), Crops.dec1(In(Ic)); Crops.ra2(In(Ic)), Crops.dec2(In(Ic)); ...
                              Crops.ra3(In(Ic)), Crops.dec3(In(Ic)); Crops.ra4(In(Ic)), Crops.dec4(In(Ic))])./RAD;
            Flag         = celestial.htm.in_polysphere(Sample, Corners);
            Inside       = Inside | Flag(:);
            OnCircle(Ic) = any(Flag);
        end
        Covered(Iv) = all(Inside);
        FWHM(Iv)  = median(double(Crops.fwhm(In(OnCircle))), 'omitnan');
        MidJD(Iv) = median(double(Crops.midjd(In)), 'omitnan');
        Ncrop(Iv) = numel(In);
    end
    Keys.fwhm  = FWHM;
    Keys.midjd = MidJD;
    Keys.ncrop = Ncrop;

    % the FWHM limit (a visit without FWHM fails a finite limit), then the sharpest first, capped
    PassFWHM = isinf(Args.MaxFWHM) | FWHM<=Args.MaxFWHM;
    Good     = find(Covered & PassFWHM);
    [~, Order] = sort(FWHM(Good));   % NaN last
    Good     = Good(Order);
    Keep     = Good(1:min(numel(Good), Args.MaxNepoch));
    Sel.Visits = Keys(Keep,:);

    % with a list of images: the listed crops of the selected visits
    Sel.CropIds = strings(0,1);
    if ~isempty(Par.ImageIds) && ~isempty(Keep)
        Sel.CropIds = string(Crops.id_coadd(ismember(Grp, Keep)));
    end

    % counters, and the columns that define a visit
    Sel.GroupByFields    = Args.GroupByFields;
    Sel.VisitsFound      = Nvisit;
    Sel.RejectedCoverage = sum(~Covered);
    Sel.RejectedFWHM     = sum(Covered & ~PassFWHM);
    Sel.RejectedCap      = numel(Good) - numel(Keep);
end
