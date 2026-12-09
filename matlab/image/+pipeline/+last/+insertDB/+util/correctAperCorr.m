function [Cat, Info] = correctAperCorr(Cat, Head, Args)
    % Give the magnitudes of ready epoch catalogs the position-dependent aperture correction
    %     Pipeline versions lv1.0.0..lv1.2.7 corrected the epoch MAG_APER_1/2/4 and
    %     MAG_PSF with one constant per crop (the median of the coadd's aperture
    %     correction), while the coadd got the fitted surface
    %     d(x,y) = APC0 + APCX*xn + APCY*yn + APCXY*xn*yn (issue #1535). This
    %     function replaces the applied correction by the surface at each source
    %     position, as PhotCalibTrans.applyPhotCalibShifts does since 5993bc8d8.
    %     It takes the epoch catalogs of a visit and their headers (e.g. as read by
    %     insertArchiveSourceCatalogs2DB from the visit's *_sci_proc_Cat_1.mat and
    %     *_sci_proc_Head_1.mat) and returns the corrected catalogs, so they can be
    %     merged, inserted or saved again. The columns of all the catalogs are
    %     stacked and corrected in one vectorized pass.
    %     The surface of each catalog comes from its own header (APC0_<tag>,
    %     APCX_<tag>, APCY_<tag>, APCXY_<tag>, copied there from the coadd, and
    %     CCDSEC), evaluated at the source X, Y as in PhotCalibTrans.evalAperPos.
    %     The applied correction is in no header; it is recovered from the catalog:
    %         r = MAG_<x> - MAG_<ref> + 2.5*log10(FLUX_<x>/FLUX_<ref>)
    %     equals the correction applied to MAG_<x> (zero point, transmission and
    %     exposure time cancel). Its median over the sources of a catalog with SN
    %     in SNRange is the applied constant; MAG_<x> becomes MAG_<x> - constant + d(X,Y).
    %     A catalog whose r already follows the surface (written by a fixed
    %     pipeline, or corrected before) is left as it is, so the function can be
    %     run twice. The reference aperture, the errors and the fluxes are not
    %     changed; NaN magnitudes stay NaN.
    %     First, the pipeline version of every catalog is read from its header
    %     (PIPEVER, e.g. ':lv1.2.4'); only catalogs made by an affected version
    %     (VerRange) are corrected. A missing or unreadable version is not corrected.
    % Input  : - AstroCatalog array of epoch catalogs.
    %          - AstroHeader array of their image headers (same number of elements, same order).
    %          * ...,key,val,...
    %            'KeyVer'    - Header keyword of the pipeline version. Default is 'PIPEVER'.
    %            'VerRange'  - First and last affected version [major minor patch; ...].
    %                          Default is [1 0 0; 1 2 7] (lv1.0.0..lv1.2.7).
    %            'Tags'      - Aperture tags of the header keywords. Default is ["A1","A2","A4","PS"].
    %            'MagCols'   - Magnitude column of each tag. Default is
    %                          ["MAG_APER_1","MAG_APER_2","MAG_APER_4","MAG_PSF"].
    %            'FluxCols'  - Flux column of each tag. Default is
    %                          ["FLUX_APER_1","FLUX_APER_2","FLUX_APER_4","FLUX_PSF"].
    %            'RefMag'    - Magnitude column of the reference aperture. Default is 'MAG_APER_3'.
    %            'RefFlux'   - Flux column of the reference aperture. Default is 'FLUX_APER_3'.
    %            'ColX'      - X column (native, CCDSEC frame). Default is 'X'.
    %            'ColY'      - Y column. Default is 'Y'.
    %            'ColSN'     - S/N column selecting the sources that give the applied
    %                          constant. Default is 'SN'.
    %            'SNRange'   - S/N range of those sources. Default is [30 1000].
    %            'MinSources'- Minimum number of such sources; with fewer that aperture
    %                          of that catalog is not corrected. Default is 10.
    %            'Tol'       - [mag] r is taken to follow the surface (already
    %                          corrected) if the robust std of r - d is below Tol
    %                          and below that of r - constant. Default is 1e-3.
    % Output : - The AstroCatalog array with the corrected magnitude columns (classes
    %            kept; AstroCatalog is a handle class, so the input objects change too).
    %          - Structure with numel(Cat) x numel(Tags) arrays: .Status
    %            ("corrected", "already", "version" (not an affected version),
    %            "no version", "no surface", "few sources", "empty",
    %            "no columns"), .Applied (the recovered constant [mag], NaN if not
    %            found), .Nused (sources used).
    % Author : D. Kovaleva (Dec 2026)
    % Example: [CatP, HeadP] = pipeline.last.load.loadEpochCatMat(VisitDir);
    %          [CatP, Info] = pipeline.last.insertDB.util.correctAperCorr(CatP, HeadP);

    arguments
        Cat AstroCatalog
        Head AstroHeader
        Args.KeyVer        = 'PIPEVER';
        Args.VerRange      = [1 0 0; 1 2 7];
        Args.Tags          = ["A1", "A2", "A4", "PS"];
        Args.MagCols       = ["MAG_APER_1", "MAG_APER_2", "MAG_APER_4", "MAG_PSF"];
        Args.FluxCols      = ["FLUX_APER_1", "FLUX_APER_2", "FLUX_APER_4", "FLUX_PSF"];
        Args.RefMag        = 'MAG_APER_3';
        Args.RefFlux       = 'FLUX_APER_3';
        Args.ColX          = 'X';
        Args.ColY          = 'Y';
        Args.ColSN         = 'SN';
        Args.SNRange       = [30 1000];
        Args.MinSources    = 10;
        Args.Tol           = 1e-3;
    end

    Ncat = numel(Cat);
    Ntag = numel(Args.Tags);
    if numel(Head) ~= Ncat
        error('correctAperCorr:size', 'Cat and Head must have the same number of elements (%d vs %d)', Ncat, numel(Head));
    end
    Info = struct('Status', repmat("no columns", Ncat, Ntag), 'Applied', nan(Ncat, Ntag), 'Nused', zeros(Ncat, Ntag));

    % pipeline version of every catalog: only the affected versions are corrected
    VerNum = @(V) V * [1e6; 1e3; 1];
    Ver = nan(Ncat, 1);
    for Ic = 1:Ncat
        Names = Head(Ic).Data(:,1);
        Names(~cellfun(@ischar, Names)) = {''};
        Iv = find(strcmp(Names, Args.KeyVer), 1);
        if ~isempty(Iv) && (ischar(Head(Ic).Data{Iv,2}) || isstring(Head(Ic).Data{Iv,2}))
            Tok = regexp(char(Head(Ic).Data{Iv,2}), 'v(\d+)\.(\d+)\.(\d+)', 'tokens', 'once');
            if ~isempty(Tok)
                Ver(Ic) = VerNum(str2double(Tok));
            end
        end
    end
    Affected = Ver >= VerNum(Args.VerRange(1,:)) & Ver <= VerNum(Args.VerRange(2,:));
    Info.Status(~isnan(Ver) & ~Affected, :) = "version";
    Info.Status(isnan(Ver), :) = "no version";

    % stack the needed columns of all the catalogs that have them: one row per source
    Needed = [string({Args.ColX, Args.ColY, Args.ColSN, Args.RefMag, Args.RefFlux}), Args.MagCols(:).', Args.FluxCols(:).'];
    Ind  = zeros(Ncat, numel(Needed));
    Nrow = zeros(Ncat, 1);
    Part = cell(Ncat, 1);
    for Ic = find(Affected)'
        [Found, Loc] = ismember(Needed, string(Cat(Ic).ColNames));
        if all(Found)
            Ind(Ic,:) = Loc;
            Nrow(Ic)  = size(Cat(Ic).Catalog, 1);
            Part{Ic}  = double(columns(Cat(Ic).Catalog, Loc));
        end
    end
    HasCols = all(Ind > 0, 2);
    Info.Status(HasCols, :) = "empty";
    Info.Status(Affected & ~HasCols, :) = "no columns";
    if any(Nrow > 0)
        A  = vertcat(Part{:});
        G  = repelem((1:Ncat)', Nrow);                     % catalog of every row
        X  = A(:,1);  Y = A(:,2);  SN = A(:,3);  M3 = A(:,4);  F3 = A(:,5);

        % header values of every catalog: CCDSEC and the 4 coefficients of every tag
        Sec = nan(Ncat, 4);
        Par = nan(Ncat, 4, Ntag);
        Keys = ["APC0_"; "APCX_"; "APCY_"; "APCXY_"];
        KeyNames = [reshape(Keys(:) + Args.Tags(:).', 1, []), "CCDSEC"];   % APC0_A1 APCX_A1 ... APCXY_PS CCDSEC
        for Ic = 1:Ncat
            % exact keyword names straight from the header cells (getVal's synonym search is slow)
            Names = Head(Ic).Data(:,1);
            Names(~cellfun(@ischar, Names)) = {''};
            [Found, Loc] = ismember(cellstr(KeyNames), Names);
            Val = nan(1, numel(KeyNames) - 1);
            for Ik = find(Found(1:end-1))
                Val(Ik) = numValue(Head(Ic).Data{Loc(Ik), 2});
            end
            Par(Ic, :, :) = reshape(Val, 1, 4, Ntag);
            if Found(end)
                Sec(Ic, :) = secValue(Head(Ic).Data{Loc(end), 2});
            end
        end
        % normalized positions, as PhotCalibTrans.evalAperPos / imUtil.calib.fitPositionalDiff
        Xn = (X - 0.5 .* (Sec(G,2) + Sec(G,1))) ./ (0.5 .* (Sec(G,2) - Sec(G,1)));
        Yn = (Y - 0.5 .* (Sec(G,4) + Sec(G,3))) ./ (0.5 .* (Sec(G,4) - Sec(G,3)));
        Sel = SN >= Args.SNRange(1) & SN <= Args.SNRange(2) & F3 > 0;
        rs  = @(V) 1.4826 .* median(abs(V - median(V)));

        for It = 1:Ntag
            P  = Par(:,:,It);
            HasSurf = all(isfinite(P), 2) & all(isfinite(Sec), 2);
            D  = P(G,1) + P(G,2).*Xn + P(G,3).*Yn + P(G,4).*Xn.*Yn;
            Mx = A(:, 5 + It);
            Fx = A(:, 5 + Ntag + It);
            R  = Mx - M3 + 2.5 .* log10(Fx ./ F3);         % applied correction of every row
            Use = Sel & Fx > 0 & isfinite(R) & isfinite(D);
            Gu  = G(Use);
            Nused   = accumarray(Gu, 1, [Ncat 1]);
            Applied = accumarray(Gu, R(Use), [Ncat 1], @median, NaN);
            SpreadSurf  = accumarray(Gu, R(Use) - D(Use), [Ncat 1], rs, NaN);
            SpreadConst = accumarray(Gu, R(Use) - Applied(Gu), [Ncat 1], rs, NaN);
            Enough  = Nused >= Args.MinSources;
            Already = Enough & SpreadSurf < Args.Tol & SpreadSurf < SpreadConst;
            Do      = HasSurf & Enough & ~Already;

            St = repmat("few sources", Ncat, 1);
            St(Nrow == 0) = "empty";
            St(~HasCols) = "no columns";
            St(~Affected) = Info.Status(~Affected, It);
            St(Nrow > 0 & ~HasSurf) = "no surface";
            St(HasSurf & Already) = "already";
            St(Do) = "corrected";
            Info.Status(:, It)  = St;
            Info.Applied(:, It) = Applied;
            Info.Nused(:, It)   = Nused;

            Rows = Do(G);
            A(Rows, 5 + It) = Mx(Rows) - Applied(G(Rows)) + D(Rows);
            Info.Do(:, It) = Do;
        end

        % write the corrected magnitude columns back, catalog by catalog
        Last = cumsum(Nrow);
        for Ic = find(any(Info.Do, 2))'
            Rows = Last(Ic) - Nrow(Ic) + (1:Nrow(Ic));
            Its  = find(Info.Do(Ic, :));
            Cat(Ic).Catalog = setColumns(Cat(Ic).Catalog, Ind(Ic, 5 + Its), A(Rows, 5 + Its));
        end
        Info = rmfield(Info, 'Do');
    end
end

% internal functions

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
