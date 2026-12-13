function [Cat, Info] = correctAperCorr(Cat, Head, Args)
    % Give the magnitudes of ready epoch catalogs the epoch's own aperture correction
    %     The pipeline now corrects the epoch MAG_APER_1/2/4 and MAG_PSF with the
    %     coadd's position-dependent surface
    %     d(x,y) = APC0 + APCX*xn + APCY*yn + APCXY*xn*yn, whose constant APC0 is
    %     fitted on each epoch (PhotCalibTrans.epochAperCorrConst, issue #1535).
    %     Older pipeline versions did not:
    %       lv1.0.0..lv1.2.7-44 ("scalar")  - one constant per crop, the median of
    %                                        the coadd's aperture correction;
    %       lv1.3.0..lv1.4.0-6  ("surface") - the coadd's surface, with the
    %                                        coadd's constant.
    %     This function gives the epoch catalogs of such versions the correction
    %     of the present pipeline, and writes the epoch constant into their
    %     headers (APC0_<tag>), so the catalogs and the headers can be inserted
    %     (insertArchiveSourceCatalogs2DB, insertArchiveImageHeaders2DB) as if the
    %     present pipeline had made them. All the catalogs are stacked and treated
    %     in one vectorized pass, except the star match and the constant fit,
    %     which are done per epoch.
    %     The surface of each catalog comes from its own header (APC0_<tag>,
    %     APCX_<tag>, APCY_<tag>, APCXY_<tag>, copied there from the coadd, and
    %     CCDSEC), evaluated at the source X, Y as in PhotCalibTrans.evalAperPos.
    %     The epoch constant is fitted as in PhotCalibTrans.epochAperCorrConst:
    %     on the coadd's aperture-correction stars (the coadd catalog of the same
    %     CROPID, selected as by calcAperCorr: S/N in (MinSN, MaxSN), PSF chi2
    %     corrected by S/N below MaxCorrChi2 with the coadd's SNCHI2 clamped to
    %     SysFloorRange as floor, no BadFlags) that are matched by RA/Dec within
    %     MatchRadius to epoch sources passing the same selection, the
    %     correction each star needs, 2.5*log10(FLUX_<x>/FLUX_<ref>), minus the
    %     surface without its constant, is averaged with the coadd fit's sigma
    %     clipping (imUtil.calib.fitPositionalDiff with a constant model). With
    %     fewer than MinStars stars, or without a coadd catalog, the coadd's
    %     constant is kept.
    %     The applied correction is in no header. For the "scalar" versions it is
    %     recovered from the catalog:
    %         r = MAG_<x> - MAG_<ref> + 2.5*log10(FLUX_<x>/FLUX_<ref>)
    %     equals the correction applied to MAG_<x> (zero point, transmission and
    %     exposure time cancel), the same in every row; it is taken from the
    %     first row of the catalog where r is finite. MAG_<x> becomes
    %     MAG_<x> - r + d(X,Y) + Shift, Shift = epoch constant - APC0. For the
    %     "surface" versions the applied correction is d(X,Y) itself, and MAG_<x>
    %     becomes MAG_<x> + Shift. The reference aperture, the errors and the
    %     fluxes are not changed; NaN magnitudes stay NaN.
    %     Whether a catalog is corrected is decided by its pipeline version only,
    %     read from its header (PIPEVER, e.g. ':lv1.2.4' or 'main:lv1.4.0-6-g46e16f2b5';
    %     the number after the tag counts the commits after it on main): other
    %     versions (including a missing or unreadable version) are left as they are.
    % Input  : - AstroCatalog array of epoch catalogs.
    %          - AstroHeader array of their image headers (same number of elements,
    %            same order). The APC0_<tag> values of the corrected catalogs are
    %            replaced (AstroHeader is a handle class: the input objects change).
    %          * ...,key,val,...
    %            'CoaddCat'  - AstroCatalog array of the coadd catalogs of the visit.
    %                          If empty, the epoch constant is not fitted: the
    %                          "scalar" catalogs get the coadd's surface, and the
    %                          "surface" catalogs are left as they are. Default is [].
    %            'CoaddHead' - AstroHeader array of their image headers (CROPID, SNCHI2),
    %                          same order. Default is [].
    %            'CorrectCat'   - If false, only fit the constants and update the
    %                          headers; the catalogs are not changed. Default is true.
    %            'UpdateHeader' - If false, the headers are not changed. Default is true.
    %            'KeyVer'    - Header keyword of the pipeline version. Default is 'PIPEVER'.
    %            'VerScalar' - First and last "scalar" version [major minor patch commits].
    %                          Default is [1 0 0 0; 1 2 7 44].
    %            'VerSurface'- First and last "surface" version. Default is [1 3 0 0; 1 4 0 6].
    %            'Tags'      - Aperture tags of the header keywords. Default is ["A1","A2","A4","PS"].
    %            'MagCols'   - Magnitude column of each tag. Default is
    %                          ["MAG_APER_1","MAG_APER_2","MAG_APER_4","MAG_PSF"].
    %            'FluxCols'  - Flux column of each tag. Default is
    %                          ["FLUX_APER_1","FLUX_APER_2","FLUX_APER_4","FLUX_PSF"].
    %            'RefMag'    - Magnitude column of the reference aperture. Default is 'MAG_APER_3'.
    %            'RefFlux'   - Flux column of the reference aperture. Default is 'FLUX_APER_3'.
    %            'ColX'      - X column (native, CCDSEC frame). Default is 'X'.
    %            'ColY'      - Y column. Default is 'Y'.
    %            'ColRA'     - RA column [deg]. Default is 'RA'.
    %            'ColDec'    - Dec column [deg]. Default is 'Dec'.
    %            'KeyCrop'   - Header keyword pairing an epoch with its coadd. Default is 'CROPID'.
    %            'MinStars'  - Minimum number of matched stars of an epoch. Default is 10.
    %            'MatchRadius' - Match radius [arcsec]. Default is 2.
    %            'SNCol'     - S/N column. Default is 'SN'.
    %            'MinSN'     - Default is 30.
    %            'MaxSN'     - Default is 1000.
    %            'Chi2Col'   - PSF-fit chi2 column. Default is 'PSF_CHI2DOF'.
    %            'MaxCorrChi2' - Ceiling of chi2/(1+(SN*floor/1.086)^2); [] = no cut.
    %                          Default is 3.
    %            'KeySNChi2' - Coadd header keyword of the floor. Default is 'SNCHI2'.
    %            'SysFloorRange' - Clamp of the floor [mag]; without SNCHI2 the floor
    %                          is its first value. Default is [0.01 0.03].
    %            'FlagsCol'  - Default is 'FLAGS'.
    %            'BadFlags'  - Default is {'Saturated','NaN','Negative','NearEdge'}.
    %            'BitDictName' - Default is 'BitMask.Image.Default'.
    %            'SigmaClip' - Default is [3 3].
    %            'MaxIter'   - Default is 3.
    %            The selection and clipping defaults are those of the pipeline
    %            (imProc.calib.fitPhotCalibTrans AperCorr* arguments).
    % Output : - The AstroCatalog array with the corrected magnitude columns (classes
    %            kept; AstroCatalog is a handle class, so the input objects change too).
    %          - Structure with numel(Cat) x numel(Tags) arrays: .Status
    %            ("corrected", "version" (not an affected version), "no version",
    %            "no surface", "no sources" (no row with a finite r), "empty",
    %            "no columns"), .Applied (the recovered constant [mag] of the
    %            "scalar" catalogs, NaN otherwise), .APC0 (the constant now in
    %            the header, NaN if not corrected), .Shift (epoch constant minus
    %            the coadd's, 0 where the coadd's is kept, NaN if not corrected);
    %            numel(Cat) x 1: .Kind ("scalar", "surface", ""), .Nstars (matched
    %            stars), .Fitted (the epoch constant was fitted).
    % Author : D. Kovaleva (Dec 2026)
    % Example: [CatP, HeadP] = pipeline.last.load.loadEpochCatMat(VisitDir);
    %          [CatP, Info] = pipeline.last.insertDB.util.correctAperCorr(CatP(:), HeadP(:), 'CoaddCat',CatV, 'CoaddHead',HeadV);

    arguments
        Cat AstroCatalog
        Head AstroHeader
        Args.CoaddCat      = [];
        Args.CoaddHead     = [];
        Args.CorrectCat logical   = true;
        Args.UpdateHeader logical = true;
        Args.KeyVer        = 'PIPEVER';
        Args.VerScalar     = [1 0 0 0; 1 2 7 44];
        Args.VerSurface    = [1 3 0 0; 1 4 0 6];
        Args.Tags          = ["A1", "A2", "A4", "PS"];
        Args.MagCols       = ["MAG_APER_1", "MAG_APER_2", "MAG_APER_4", "MAG_PSF"];
        Args.FluxCols      = ["FLUX_APER_1", "FLUX_APER_2", "FLUX_APER_4", "FLUX_PSF"];
        Args.RefMag        = 'MAG_APER_3';
        Args.RefFlux       = 'FLUX_APER_3';
        Args.ColX          = 'X';
        Args.ColY          = 'Y';
        Args.ColRA         = 'RA';
        Args.ColDec        = 'Dec';
        Args.KeyCrop       = 'CROPID';
        Args.MinStars      = 10;
        Args.MatchRadius   = 2;
        Args.SNCol         = 'SN';
        Args.MinSN         = 30;
        Args.MaxSN         = 1000;
        Args.Chi2Col       = 'PSF_CHI2DOF';
        Args.MaxCorrChi2   = 3;
        Args.KeySNChi2     = 'SNCHI2';
        Args.SysFloorRange = [0.01 0.03];
        Args.FlagsCol      = 'FLAGS';
        Args.BadFlags      = {'Saturated','NaN','Negative','NearEdge'};
        Args.BitDictName   = 'BitMask.Image.Default';
        Args.SigmaClip     = [3 3];
        Args.MaxIter       = 3;
    end

    Ncat = numel(Cat);
    Ntag = numel(Args.Tags);
    if numel(Head) ~= Ncat
        error('correctAperCorr:size', 'Cat and Head must have the same number of elements (%d vs %d)', Ncat, numel(Head));
    end
    Info = struct('Status', repmat("no columns", Ncat, Ntag), 'Applied', nan(Ncat, Ntag), ...
                  'APC0', nan(Ncat, Ntag), 'Shift', nan(Ncat, Ntag), ...
                  'Kind', repmat("", Ncat, 1), 'Nstars', zeros(Ncat, 1), 'Fitted', false(Ncat, 1));

    % pipeline version of every catalog: only the affected versions are corrected
    Ver = nan(Ncat, 1);
    for Ic = 1:Ncat
        Ver(Ic) = verValue(keyValue(Head(Ic), Args.KeyVer));
    end
    IsScalar  = Ver >= verNum(Args.VerScalar(1,:))  & Ver <= verNum(Args.VerScalar(2,:));
    IsSurface = Ver >= verNum(Args.VerSurface(1,:)) & Ver <= verNum(Args.VerSurface(2,:));
    Affected  = IsScalar | IsSurface;
    Info.Kind(IsScalar)  = "scalar";
    Info.Kind(IsSurface) = "surface";
    Info.Status(~isnan(Ver) & ~Affected, :) = "version";
    Info.Status(isnan(Ver), :) = "no version";
    DoFit = ~isempty(Args.CoaddCat) && ~isempty(Args.CoaddHead);

    % stack the needed columns of all the catalogs that have them: one row per source
    Nc     = 4;                                            % columns before the magnitudes
    Needed = [string({Args.ColX, Args.ColY, Args.RefMag, Args.RefFlux}), Args.MagCols(:).', Args.FluxCols(:).'];
    SelCols = string({Args.ColRA, Args.ColDec, Args.SNCol, Args.Chi2Col, Args.FlagsCol});
    if DoFit
        Needed = [Needed, SelCols];
    end
    Ind  = zeros(Ncat, numel(Needed));
    Nrow = zeros(Ncat, 1);
    Part = cell(Ncat, 1);
    PrevNames = NaN;                                       % no catalog has these column names
    for Ic = find(Affected)'
        if ~isequal(Cat(Ic).ColNames, PrevNames)          % the catalogs of a visit usually share their columns
            PrevNames = Cat(Ic).ColNames;
            [Found, Loc] = ismember(Needed, string(PrevNames));
        end
        if all(Found)
            Ind(Ic,:) = Loc;
            Nrow(Ic)  = size(Cat(Ic).Catalog, 1);
            Part{Ic}  = double(columns(Cat(Ic).Catalog, Loc));
        end
    end
    HasCols = all(Ind > 0, 2);
    Info.Status(HasCols, :) = "empty";
    Info.Status(Affected & ~HasCols, :) = "no columns";
    if ~any(Nrow > 0)
        return
    end
    A  = vertcat(Part{:});
    G  = repelem((1:Ncat)', Nrow);                         % catalog of every row
    X  = A(:,1);  Y = A(:,2);  M3 = A(:,3);  F3 = A(:,4);

    % header values of every catalog: CCDSEC and the 4 coefficients of every tag
    Sec = nan(Ncat, 4);
    Par = nan(Ncat, 4, Ntag);
    Keys = ["APC0_"; "APCX_"; "APCY_"; "APCXY_"];
    KeyNames = [reshape(Keys(:) + Args.Tags(:).', 1, []), "CCDSEC"];   % APC0_A1 APCX_A1 ... APCXY_PS CCDSEC
    KeyCell = cellstr(KeyNames);
    LocC0 = zeros(Ncat, Ntag);                             % row of APC0_<tag> in every header
    for Ic = find(Nrow > 0)'
        % exact keyword names straight from the header cells (getVal's synonym search is slow)
        Names = Head(Ic).Data(:,1);
        Names(~cellfun('isclass', Names, 'char')) = {''};
        [Found, Loc] = ismember(KeyCell, Names);
        Val = nan(1, numel(KeyNames) - 1);
        for Ik = find(Found(1:end-1))
            Val(Ik) = numValue(Head(Ic).Data{Loc(Ik), 2});
        end
        Par(Ic, :, :) = reshape(Val, 1, 4, Ntag);
        LocC0(Ic, :)  = Loc(1:4:end-1);
        if Found(end)
            Sec(Ic, :) = secValue(Head(Ic).Data{Loc(end), 2});
        end
    end
    % normalized positions, as PhotCalibTrans.evalAperPos / imUtil.calib.fitPositionalDiff
    Xn = (X - 0.5 .* (Sec(G,2) + Sec(G,1))) ./ (0.5 .* (Sec(G,2) - Sec(G,1)));
    Yn = (Y - 0.5 .* (Sec(G,4) + Sec(G,3))) ./ (0.5 .* (Sec(G,4) - Sec(G,3)));
    D  = zeros(numel(G), Ntag);                            % the header surface of every row and tag
    for It = 1:Ntag
        P = Par(:,:,It);
        D(:,It) = P(G,1) + P(G,2).*Xn + P(G,3).*Yn + P(G,4).*Xn.*Yn;
    end

    % epoch constants: Shift = epoch constant - coadd constant (0 = keep the coadd's)
    Shift = zeros(Ncat, Ntag);
    if DoFit
        [Shift, Info.Nstars, Info.Fitted] = epochShifts(A, G, D, Par, Nrow, Needed, Head, Args);
    end

    for It = 1:Ntag
        P  = Par(:,:,It);
        HasSurf = all(isfinite(P), 2) & all(isfinite(Sec), 2);
        Mx = A(:, Nc + It);
        Fx = A(:, Nc + Ntag + It);
        % "scalar": the applied constant, the same in every row of a catalog
        R   = Mx - M3 + 2.5 .* log10(Fx ./ F3);
        Use = IsScalar(G) & Fx > 0 & F3 > 0 & isfinite(R);
        Iu  = find(Use);
        [Gf, If] = unique(G(Iu), 'first');                % first finite row of every catalog (rows are grouped by catalog)
        Applied = nan(Ncat, 1);
        Applied(Gf) = R(Iu(If));
        Do = HasCols & HasSurf & ((IsScalar & isfinite(Applied)) | IsSurface);

        St = repmat("no sources", Ncat, 1);
        St(Nrow == 0) = "empty";
        St(~HasCols) = "no columns";
        St(~Affected) = Info.Status(~Affected, It);
        St(Nrow > 0 & ~HasSurf) = "no surface";
        St(Do) = "corrected";
        Info.Status(:, It)  = St;
        Info.Applied(:, It) = Applied;
        Info.Shift(Do, It)  = Shift(Do, It);
        Info.APC0(Do, It)   = P(Do, 1) + Shift(Do, It);
        Info.Do(:, It) = Do;

        if Args.CorrectCat
            Rows = Do(G) & IsScalar(G);
            A(Rows, Nc + It) = Mx(Rows) - Applied(G(Rows)) + D(Rows, It) + Shift(G(Rows), It);
            Rows = Do(G) & IsSurface(G);
            A(Rows, Nc + It) = Mx(Rows) + Shift(G(Rows), It);
        end
    end

    % write the corrected magnitude columns and the epoch constants back, catalog by catalog
    Last = cumsum(Nrow);
    for Ic = find(any(Info.Do, 2))'
        Its = find(Info.Do(Ic, :));
        if Args.CorrectCat
            Rows = Last(Ic) - Nrow(Ic) + (1:Nrow(Ic));
            Cat(Ic).Catalog = setColumns(Cat(Ic).Catalog, Ind(Ic, Nc + Its), A(Rows, Nc + Its));
        end
        Its = Its(Shift(Ic, Its) ~= 0);
        if Args.UpdateHeader && ~isempty(Its)
            Data = Head(Ic).Data;
            Data(LocC0(Ic, Its), 2) = num2cell(Info.APC0(Ic, Its));
            Head(Ic).Data = Data;
        end
    end
    Info = rmfield(Info, 'Do');
end

% internal functions

function [Shift, Nstars, Fitted] = epochShifts(A, G, D, Par, Nrow, Needed, Head, Args)
    % Epoch constant minus the coadd's, per catalog and tag (0 where not fitted),
    % as PhotCalibTrans.epochAperCorrConst. All the epochs of the visit at once:
    % the match is a sorted-key search (no N_coadd x N_epoch distance matrices)
    % and the clipped means are computed for all epochs and tags together.
    Ncat   = numel(Nrow);
    Ntag   = numel(Args.Tags);
    Nc     = 4;
    Shift  = zeros(Ncat, Ntag);
    Nstars = zeros(Ncat, 1);
    Fitted = false(Ncat, 1);
    Col    = @(Name) find(Needed == string(Name), 1);
    SelCols = string({Args.ColRA, Args.ColDec, Args.SNCol, Args.Chi2Col, Args.FlagsCol});
    BadMask = badMask(Args);

    % the coadd catalogs: the aperture-correction stars of every crop
    Ncoadd  = min(numel(Args.CoaddCat), numel(Args.CoaddHead));
    CropC   = nan(Ncoadd, 1);
    Floor   = nan(Ncoadd, 1);
    CosD    = nan(Ncoadd, 1);
    Star    = cell(Ncoadd, 1);                             % [RA Dec] of the selected stars
    for Ik = 1:Ncoadd
        CropC(Ik) = numValue(keyValue(Args.CoaddHead(Ik), Args.KeyCrop));
        Floor(Ik) = min(max(numValue(keyValue(Args.CoaddHead(Ik), Args.KeySNChi2)), Args.SysFloorRange(1)), Args.SysFloorRange(2));
        if isnan(Floor(Ik))
            Floor(Ik) = Args.SysFloorRange(1);
        end
        Star{Ik} = zeros(0, 2);
        [Found, Loc] = ismember(SelCols, string(Args.CoaddCat(Ik).ColNames));
        if all(Found) && ~isempty(Args.CoaddCat(Ik).Catalog)
            V   = double(columns(Args.CoaddCat(Ik).Catalog, Loc));
            Sel = starMask(V(:,3), V(:,4), V(:,5), Floor(Ik), BadMask, Args);
            Star{Ik} = V(Sel, 1:2);
            CosD(Ik) = cosd(median(V(Sel, 2)));
        end
    end
    Nsel = cellfun(@(S) size(S, 1), Star);

    % the coadd of every epoch (same CROPID)
    Icoadd = zeros(Ncat, 1);
    for Ic = find(Nrow > 0)'
        Ik = find(CropC == numValue(keyValue(Head(Ic), Args.KeyCrop)), 1);
        if ~isempty(Ik)
            Icoadd(Ic) = Ik;
        end
    end

    % the epoch sources passing the same selection (with the floor of their coadd)
    HasCoadd = Icoadd(G) > 0;
    FloorRow = nan(numel(G), 1);
    FloorRow(HasCoadd) = Floor(Icoadd(G(HasCoadd)));
    RA  = A(:, Col(Args.ColRA));
    Dec = A(:, Col(Args.ColDec));
    Sel = HasCoadd & isfinite(RA) & isfinite(Dec) & ...
          starMask(A(:, Col(Args.SNCol)), A(:, Col(Args.Chi2Col)), A(:, Col(Args.FlagsCol)), FloorRow, BadMask, Args);
    % an epoch with fewer selected sources, or a coadd with fewer stars, than MinStars is not fitted
    NselEp = accumarray(G(Sel), 1, [Ncat 1]);
    Ok     = Icoadd > 0 & NselEp >= Args.MinStars;
    Ok(Ok) = Nsel(Icoadd(Ok)) >= Args.MinStars;
    Rows   = find(Sel & Ok(G));
    if isempty(Rows)
        return
    end

    % match: for every coadd star, the nearest selected source of every epoch of its
    % crop, kept within MatchRadius. Candidates come from a search on the key
    % crop*1000 + Dec (sorted), within +-MatchRadius in Dec.
    R    = Args.MatchRadius / 3600;
    Ks   = repelem((1:Ncoadd)', Nsel);
    S    = vertcat(Star{:});
    [KeyS, Is] = sort(Ks .* 1000 + S(:,2));
    Ks   = Ks(Is);  S = S(Is, :);
    Ke   = Icoadd(G(Rows));
    KeyE = Ke .* 1000 + Dec(Rows);
    Band = R .* (1 + 1e-6);
    Lo   = countLE(KeyS, KeyE - Band) + 1;               % first candidate
    Hi   = countLE(KeyS, KeyE + Band);                   % last candidate
    Ncand = max(Hi - Lo + 1, 0);
    Ie   = repelem((1:numel(Rows))', Ncand);              % index into Rows
    Js   = repelem(Lo, Ncand) + (1:sum(Ncand))' - repelem(cumsum(Ncand) - Ncand, Ncand) - 1;  % index into S
    Dra  = mod(RA(Rows(Ie)) - S(Js,1) + 180, 360) - 180;
    D2   = (Dra .* CosD(Ks(Js))).^2 + (Dec(Rows(Ie)) - S(Js,2)).^2;
    In   = D2 <= R^2 & Ks(Js) == Ke(Ie);
    % nearest per (coadd star, epoch): the smallest distance, then the first row (as min)
    P    = sortrows([Js(In), G(Rows(Ie(In))), D2(In), Rows(Ie(In))]);
    First = [true; any(diff(P(:, 1:2), 1, 1) ~= 0, 2)];
    Use  = unique(P(First, 4));
    Nstars(:) = accumarray(G(Use), 1, [Ncat 1]);
    Nstars(~Ok) = 0;
    Use  = Use(Nstars(G(Use)) >= Args.MinStars);
    if isempty(Use)
        return
    end

    % the correction each matched star needs, minus the surface without its constant,
    % averaged with the clipping of the coadd fit, per epoch and tag
    Gu  = repmat(G(Use), Ntag, 1);
    Tu  = repelem((1:Ntag)', numel(Use));
    Ratio = A(Use, Nc + Ntag + (1:Ntag)) ./ A(Use, 4);
    Ratio(~(Ratio > 0)) = NaN;
    V   = 2.5 .* log10(Ratio) - (D(Use, :) - reshape(Par(G(Use), 1, :), numel(Use), Ntag));
    V   = V(:);
    Grp = sub2ind([Ncat Ntag], Gu, Tu);
    Fin = isfinite(V);
    Nfin = accumarray(Grp(Fin), 1, [Ncat*Ntag 1]);
    C0  = reshape(Par(:, 1, :), Ncat, Ntag);
    Fit = Nfin(:) >= Args.MinStars & isfinite(C0(:));
    K   = Fin & Fit(Grp);
    M   = groupClippedMean(Grp(K), V(K), Ncat*Ntag, Args.SigmaClip, Args.MaxIter);
    Shift(Fit) = M(Fit) - C0(Fit);
    Fitted = any(reshape(Fit, Ncat, Ntag), 2);
end

function N = countLE(Sorted, X)
    % Number of elements of the sorted vector Sorted that are <= X, for every X
    % (one merge sort; equal values of Sorted are allowed)
    Ns = numel(Sorted);
    [~, O] = sortrows([Sorted(:) zeros(Ns, 1); X(:) ones(numel(X), 1)]);   % at a tie Sorted comes first
    IsS = O <= Ns;
    C   = cumsum(IsS);
    N   = zeros(numel(X), 1);
    N(O(~IsS) - Ns) = C(~IsS);
end

function M = groupClippedMean(Grp, V, Ng, SigmaClip, MaxIter)
    % Constant fitted by imUtil.calib.fitPositionalDiff (Model {1}, unit errors) for
    % every group: the mean, clipped around the median of the residuals by
    % 1.4826*MAD (std if the MAD is 0), MaxIter means at most; a group stops when
    % the clipping changes nothing or would leave no value.
    M      = nan(Ng, 1);
    Use    = true(size(V));
    Active = true(Ng, 1);
    for Iter = 1:MaxIter
        U = Use & Active(Grp);
        Mi = accumarray(Grp(U), V(U), [Ng 1]) ./ accumarray(Grp(U), 1, [Ng 1]);
        M(Active) = Mi(Active);
        if Iter < MaxIter && any(Active)
            Res = V - M(Grp);
            Med = groupMedian(Grp(U), Res(U), Ng);
            Sig = 1.4826 .* groupMedian(Grp(U), abs(Res(U) - Med(Grp(U))), Ng);
            NoSig = ~(Sig > 0);
            if any(NoSig)
                Std = groupStd(Grp(U), Res(U), Ng);
                Sig(NoSig) = Std(NoSig);
            end
            New = U & Res >= Med(Grp) - SigmaClip(1).*Sig(Grp) & Res <= Med(Grp) + SigmaClip(2).*Sig(Grp);
            Nnew    = accumarray(Grp(New), 1, [Ng 1]);
            Changed = accumarray(Grp(New ~= U & Active(Grp)), 1, [Ng 1]) > 0;
            Active  = Active & Sig > 0 & Nnew > 0 & Changed;
            Use(Active(Grp)) = New(Active(Grp));
        else
            Active(:) = false;
        end
    end
end

function Med = groupMedian(Grp, X, Ng)
    % Median of X in every group (NaN for an empty group)
    Med = nan(Ng, 1);
    if isempty(X)
        return
    end
    [~, O] = sortrows([Grp(:) X(:)]);
    Xs  = X(O);
    N   = accumarray(Grp(:), 1, [Ng 1]);
    Off = cumsum(N) - N;
    Has = N > 0;
    I1  = Off(Has) + floor((N(Has) + 1) ./ 2);
    I2  = Off(Has) + floor(N(Has) ./ 2) + 1;
    Med(Has) = 0.5 .* (Xs(I1) + Xs(min(I2, Off(Has) + N(Has))));
    Odd = Has & mod(N, 2) == 1;
    Med(Odd) = Xs(Off(Odd) + (N(Odd) + 1) ./ 2);
end

function Std = groupStd(Grp, X, Ng)
    % Standard deviation (N-1) of X in every group
    N   = accumarray(Grp(:), 1, [Ng 1]);
    Mu  = accumarray(Grp(:), X(:), [Ng 1]) ./ N;
    Std = sqrt(accumarray(Grp(:), (X(:) - Mu(Grp(:))).^2, [Ng 1]) ./ (N - 1));
end

function Mask = starMask(SN, Chi2, Flags, Floor, BadMask, Args)
    % The aperture-correction selection of PhotCalibTrans.aperCorrStarMask
    Mask = SN > Args.MinSN & SN < Args.MaxSN;
    if ~isempty(Args.MaxCorrChi2)
        Mask = Mask & Chi2 ./ (1 + (SN .* Floor ./ 1.086).^2) < Args.MaxCorrChi2;
    end
    if BadMask > 0
        Flags(isnan(Flags)) = 0;
        Mask = Mask & bitand(uint32(Flags), BadMask) == 0;
    end
end

function BadMask = badMask(Args)
    % Bit mask of the bad flags
    BadMask = uint32(0);
    if ~isempty(Args.BadFlags)
        BD = BitDictionary(Args.BitDictName);
        BadInd = double(BD.name2bit(Args.BadFlags));
        BadInd = BadInd(isfinite(BadInd));
        for Ib = 1:numel(BadInd)
            BadMask = bitor(BadMask, bitshift(uint32(1), uint32(BadInd(Ib))));
        end
    end
end

function V = columns(Data, Ind)
    % Columns of a numeric or table catalog, as a numeric matrix
    if istable(Data)
        V = table2array(Data(:, Ind));
    else
        V = Data(:, Ind);
    end
end

function Data = setColumns(Data, Ind, V)
    % Replace columns of a numeric or table catalog, keeping their classes
    if istable(Data)
        for K = 1:numel(Ind)
            Data{:, Ind(K)} = cast(V(:, K), 'like', Data{:, Ind(K)});
        end
    else
        Data(:, Ind) = cast(V, 'like', Data);
    end
end

function Val = keyValue(H, Key)
    % Raw value of a header keyword, by its exact name ([] if missing)
    I = find(strcmp(H.Data(:,1), Key), 1);              % strcmp is false for cells that are not text
    if isempty(I)
        Val = [];
    else
        Val = H.Data{I,2};
    end
end

function N = verNum(V)
    % [major minor patch commits] -> one comparable number
    N = V(:).' * [1e9; 1e6; 1e3; 1];
end

function N = verValue(Val)
    % PIPEVER value ('<branch>:lv1.2.4' or '...:lv1.4.0-6-g46e16f2b5') -> verNum, NaN if not readable
    N = NaN;
    if ischar(Val) || isstring(Val)
        Tok = regexp(char(Val), 'v(\d+)\.(\d+)\.(\d+)(-\d+-g)?', 'tokens', 'once');
        if ~isempty(Tok)
            Num = str2double(Tok(1:3));
            Num(4) = 0;
            if numel(Tok) > 3 && ~isempty(Tok{4})
                Num(4) = str2double(Tok{4}(2:end-2));    % '-6-g' -> 6
            end
            N = verNum(Num);
        end
    end
end

function V = numValue(Val)
    % Header value -> double (NaN if blank or not a number)
    V = NaN;
    if (isnumeric(Val) || islogical(Val)) && ~isempty(Val)
        V = double(Val(1));
    elseif ischar(Val) || isstring(Val)
        V = str2double(Val);
    end
end

function Sec = secValue(Val)
    % CCDSEC header value ('[x1:x2,y1:y2]', '[x1 x2 y1 y2]' or numeric) -> [x1 x2 y1 y2], NaN if not readable
    Sec = nan(1, 4);
    if isnumeric(Val)
        V = double(Val(:).');
    else
        V = str2double(regexp(char(Val), '[-+]?\d+\.?\d*', 'match'));
    end
    if numel(V) >= 4
        Sec = V(1:4);
    end
end
