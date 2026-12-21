function [Cat, Head, Info] = correctEpochPhot(VisitDir, Args)
    % Correct the epoch photometry of a LAST visit written by an older pipeline version
    %     For the insertion of archived visits into the database, and to correct
    %     their files. It makes the epoch catalogs and the epoch image headers of a
    %     visit what the corrected pipeline would give:
    %     - Aperture correction (issues #1535, #1552; lv1.0.0..lv1.4.0-52, and lv1.4.1, lv1.4.2):
    %       MAG_APER_1/2/4 and MAG_PSF get the surface
    %       d(x,y) = APC0 + APCX*xn + APCY*yn + APCXY*xn*yn with all four coefficients
    %       fitted on the epoch, as PhotCalibTrans.epochAperCorr does: on the
    %       aperture-correction stars of the coadd of the same CROPID. The coefficients
    %       go to APC0/APCX/APCY/APCXY_<tag> of the epoch header. With fewer than 10
    %       matched stars the coadd's are kept. Up to lv1.2.7-44 ("scalar") the pipeline
    %       had applied one constant per crop, which is recovered from the catalog,
    %       MAG_<x> - MAG_APER_3 + 2.5*log10(FLUX_<x>/FLUX_APER_3); from lv1.3.0 the
    %       coadd's surface, with the coadd's constant up to lv1.4.0-6 and with the
    %       epoch's own constant from lv1.4.0-7. An epoch whose APCX/APCY/APCXY differ
    %       from its coadd's has its own coefficients already and is not changed.
    %     - Relative zero point of the epoch (issue #1561; lv1.0.0..lv1.4.0-19, and lv1.4.1, lv1.4.2):
    %       DeltaZP (median of MAG_epoch - MAG_ref) was added instead of subtracted.
    %       All the calibrated magnitudes and AB_ZP change by -2*DeltaZP, the Norm
    %       PT_1_V1 by a factor 10^(-0.8*DeltaZP).
    %     - Zero point in the header (issue #1562; versions before its fix): PT_ZP of
    %       the epoch was the coadd's. PT_ZP, and BACKMAG which follows from it,
    %       change by -DeltaZP.
    %     - Epochs of a crop without photometric calibration (issue #1563; no coadd, or no
    %       calibrators found for it; versions before its fix): their
    %       magnitudes came from the starting parameters of the transmission model, which
    %       were never fitted. They are recognized by a finite PT_1_V1 with blank PT_DOF
    %       and PT_ZP. MAG_*, MAGERR_* and AB_ZP become NaN, and the model parameters
    %       (PT_<i>_V*, PT_<i>_F*, PT_P_*), PT_FNORM, BACKMAG, LIMMAG and LIMMAGER blank.
    %     - Epochs without a relative zero point in a calibrated crop (issue #1565; versions
    %       before its fix): their magnitudes are NaN, but they had MAGERR_* and the
    %       coadd's PT_1_V1 and PT_FNORM. They are recognized by the Norm of the coadd and
    %       no finite magnitude. MAGERR_* become NaN, and PT_1_V1, PT_FNORM, PT_ZP and
    %       BACKMAG blank.
    %     - PT_FNORM of the other epochs (issue #1565; versions before its fix) was the
    %       coadd's. It becomes the coadd's times the ratio of the epoch's and the coadd's
    %       PT_1_V1.
    %     - Offset between the epochs and the coadd (versions before its fix): the DeltaZP of
    %       a crop had zero mean over the visit, which is the mean magnitude level of the
    %       epochs and not the level of the coadd (a weighted mean flux). With changing
    %       transparency all the epochs are fainter than the coadd. The offset is the
    %       median MAG_APER_3 difference of the same stars (PhotCalibTrans.magOffset), one
    %       value per crop: the calibrated magnitudes, AB_ZP, PT_ZP, BACKMAG and LIMMAG
    %       change by -Offset, PT_1_V1 by a factor 10^(-0.4*Offset). Crops whose DeltaZP do
    %       not have zero mean were corrected before. Needs the coadd catalogs; with
    %       fewer than 10 common stars nothing is changed.
    %     LIMMAG and LIMMAGER of the epoch follow MAG_PSF, as in the pipeline
    %     (imProc.calib.limmag). Fluxes, errors and all other values do not change.
    %     DeltaZP needs no fit: the pipeline multiplied the coadd's Norm by
    %     10^(+-0.4*DeltaZP), so it follows from PT_1_V1 of the epoch and of the coadd.
    %     A visit is corrected once: in a corrected visit the epochs have their own
    %     PT_ZP, so a visit with any PT_ZP different from the coadd's is left as it is,
    %     except for the epochs without calibration or relative zero point, PT_FNORM,
    %     the x, y and xy terms of the aperture correction, which are recognized by the
    %     coefficients of the coadd in the epoch header, and the offset to the coadd,
    %     which is recognized by the mean DeltaZP.
    %     An epoch header whose PIPEVER is not readable (the git error text written on
    %     some reprocessing computers, issue #1489) has the version of the coadd of the same
    %     CROPID, whose FITS header was repaired (issue #1491); in a crop without a coadd, that
    %     of the other coadds if they all have the same. Epochs whose version is not found
    %     this way either (with a warning), and epochs that were not calibrated, are left as
    %     they are.
    %     A release made without these fixes, and not yet in the lists of affected versions
    %     (parameters, below), is an error and nothing is changed: its epochs still have the
    %     coadd's PT_ZP, although their PT_1_V1 differs from the coadd's.
    % Input  : - Visit directory, with the *_sci_proc_Cat_1.mat and
    %            *_sci_proc_Head_1.mat files of the epochs and the coadd_Cat FITS files.
    %          * ...,key,val,...
    %            'Rewrite'   - If true, the corrected data replace the two epoch MAT files.
    %                          The new files are read back and compared before that; if
    %                          the replacement fails, the old files are put back.
    %                          Every rewrite touches the empty file .photcorr in the visit
    %                          directory: it marks a visit with rewritten files, and its time is
    %                          that of the last rewrite. It is a mark only: what to correct is
    %                          decided from the data.
    %                          Default is false.
    %            'RemoteUser' - User with write permission to VisitDir (the files are
    %                          replaced with su - RemoteUser). If empty, write directly.
    %                          Default is ''.
    %            Data of the visit that were already read, to not read them again:
    %            'Head'      - AstroHeader array of all the epoch image headers, ordered by
    %                          epoch, then crop. Default is [].
    %            'Cat'       - AstroCatalog array of the epoch catalogs, same order; only
    %                          together with 'Head'. If 'Head' is given alone, the catalogs
    %                          are read only if they are needed, and Cat may be returned
    %                          empty. Default is [].
    %            'CoaddHead' - AstroHeader array of the coadd image headers. Default is [].
    %            'CoaddCat'  - AstroCatalog array of the coadd catalogs, same order as
    %                          'CoaddHead'. Default is [].
    % Output : - AstroCatalog array (1 x Ncat, ordered by epoch, then crop) of the
    %            corrected epoch catalogs. AstroCatalog and AstroHeader are handle
    %            classes: the objects given in 'Cat' and 'Head' change too.
    %          - AstroHeader array of their corrected image headers.
    %          - Structure: .Status ("corrected", "corrected before" or "not affected"),
    %            .Rewritten (names of the replaced files), and per epoch catalog:
    %            .DeltaZP [mag] (NaN if not known), .AperCorr, .EpochZP, .HeadZP,
    %            .NoCalib, .NoDeltaZP, .FNorm (true where this correction was made),
    %            .AperShift (Ncat x 4 x 4: the epoch's APC0, APCX, APCY, APCXY minus those
    %            in its header before the correction, for A1, A2, A4, PS [mag]),
    %            .Offset (epochs minus coadd, as subtracted [mag]; 0 where it was not corrected),
    %            .VerFromCoadd (the version was taken from the coadd), .NoVersion (no
    %            version found: not corrected).
    % Author : D. Kovaleva (Dec 2026)
    % Example: [Cat, Head] = pipeline.last.insertDB.util.correctEpochPhot(VisitDir);   % in memory only
    %          pipeline.last.insertDB.util.correctEpochPhot(VisitDir, 'Rewrite',true);  % also the files

    arguments
        VisitDir
        Args.Rewrite logical = false;
        Args.RemoteUser      = '';
        Args.Head            = [];
        Args.Cat             = [];
        Args.CoaddHead       = [];
        Args.CoaddCat        = [];
    end

    Par      = parameters;
    VisitDir = char(VisitDir);
    if ~isempty(Args.Cat) && numel(Args.Cat) ~= numel(Args.Head)
        error('correctEpochPhot:input', 'Cat needs Head with the same number of elements');
    end
    if ~isempty(dir(fullfile(VisitDir, ['*', Par.OldSuffix])))
        error('correctEpochPhot:interrupted', ['A rewrite of %s was interrupted: its epoch catalogs and headers may not match. ', ...
              'Rename every *%s file back to its name without this suffix, and run again'], VisitDir, Par.OldSuffix);
    end

    Cat  = reshape(Args.Cat,  1, []);
    Head = reshape(Args.Head, 1, []);
    if isempty(Head)
        [Cat, Head] = readEpochs(VisitDir);
    end
    CoaddHead = Args.CoaddHead;
    CoaddCat  = Args.CoaddCat;
    if isempty(CoaddHead)
        [CoaddCat, CoaddHead] = readCoadds(VisitDir, Par);
    end

    % which epochs are affected, from the data as the pipeline wrote them
    Ver = arrayfun(@(H) verValue(keyValue(H, 'PIPEVER'), Par.VerWeight), Head(:));
    % an epoch whose PIPEVER is not readable (the git error text of issue #1489) has the version of
    % the coadd of its crop (PIPEVER of the coadd FITS files, repaired by issue #1491)
    [Ver, VerFromCoadd] = coaddVersion(Ver, Head, CoaddHead, Par);
    NoVersion = isnan(Ver);
    if any(NoVersion)
        warning('correctEpochPhot:noVersion', '%d epoch catalogs of %s have no readable PIPEVER, also not in their coadd: they are not corrected', ...
                sum(NoVersion), VisitDir);
    end
    In  = @(Range) any(Ver >= (Range(1:2:end,:)*Par.VerWeight).' & Ver <= (Range(2:2:end,:)*Par.VerWeight).', 2);
    IsScalar  = In(Par.VerScalar);
    IsSurface = In(Par.VerSurface);
    IsConst   = In(Par.VerConst);
    WrongSign = In(Par.VerWrongSign);
    EpochZP = arrayfun(@(H) numValue(keyValue(H, 'PT_ZP')), Head(:));
    DoBlank = Ver >= Par.VerScalar(1,:)*Par.VerWeight & noCalib(Head, EpochZP);
    IsScalar(DoBlank)  = false;
    IsSurface(DoBlank) = false;
    IsConst(DoBlank)   = false;
    [DeltaZP, CoaddZP, CoaddNorm, CoaddFNorm] = relativeZP(Head, CoaddHead, WrongSign, DoBlank, VisitDir);

    % a version that should have the fixes, but does not
    Unknown = Ver >= Par.VerOwnZP*Par.VerWeight & ~IsScalar & ~IsSurface & ~WrongSign & ...
              abs(DeltaZP) > 10.*Par.TolZP & abs(EpochZP - CoaddZP) <= Par.TolZP;
    if any(Unknown)
        error('correctEpochPhot:version', ['%d epoch catalogs of %s, PIPEVER %s, have the zero point of the coadd: this version was made ', ...
              'without the fixes of the epoch photometry. Add it to the affected versions in correctEpochPhot (parameters)'], ...
              sum(Unknown), VisitDir, keyText(Head(find(Unknown, 1)), 'PIPEVER'));
    end

    % epochs without a relative zero point: the coadd's Norm, and no magnitudes (a
    % relative zero point of 0 is possible: the only epoch of its crop that has one)
    NoDelta = Ver >= Par.VerScalar(1,:)*Par.VerWeight & abs(DeltaZP) < Par.TolNorm;
    if any(NoDelta)
        if isempty(Cat)
            [Cat, Head] = readEpochs(VisitDir);
        end
        NoDelta(NoDelta) = arrayfun(@(C) noMagnitudes(C, Par), Cat(NoDelta));
        DeltaZP(NoDelta) = NaN;
    end

    % crops without the offset to the coadd: it is measured on the coadd and epoch catalogs
    DoOffset = Ver >= Par.VerScalar(1,:)*Par.VerWeight & zeroMeanCrops(Head, DeltaZP, Par);
    if any(DoOffset) && isempty(CoaddCat)
        [NewCat, NewHead] = readCoadds(VisitDir, Par);
        if isempty(NewCat)
            DoOffset(:) = false;
        else
            CoaddCat  = NewCat;
            CoaddHead = NewHead;
        end
    end
    if any(DoOffset) && isempty(Cat)
        [Cat, Head] = readEpochs(VisitDir);
    end

    Ncat = numel(Head);
    Info = struct('Status',"not affected", 'Rewritten',strings(1,0), 'DeltaZP',DeltaZP, 'AperCorr',false(Ncat,1), ...
                  'EpochZP',false(Ncat,1), 'HeadZP',false(Ncat,1), 'NoCalib',DoBlank, ...
                  'NoDeltaZP',NoDelta, 'FNorm',false(Ncat,1), 'AperShift',nan(Ncat, 4, numel(Par.Tags)), 'Offset',zeros(Ncat,1), ...
                  'VerFromCoadd',VerFromCoadd, 'NoVersion',NoVersion);
    DoHead = isfinite(DeltaZP) & isfinite(EpochZP) & Ver >= Par.VerScalar(1,:)*Par.VerWeight;
    DoZP   = isfinite(DeltaZP) & WrongSign;
    % the aperture correction: epochs with a relative zero point whose x, y and xy terms
    % are still the coadd's
    DoAper = (IsScalar | IsSurface | IsConst) & isfinite(DeltaZP) & ~ownCoefficients(Head, CoaddHead, Par);
    if any(abs(EpochZP - CoaddZP) > Par.TolZP)
        Info.Status = "corrected before";
        DoHead(:) = false;
        DoZP(:)   = false;
        % the catalogs have the surface with the epoch's constant: only the x, y and
        % xy terms of the epoch may be missing (correctAperture)
        IsScalar(:) = false;
    end
    if any(DoHead | DoZP | DoAper | DoBlank | NoDelta)
        % the catalogs may not be read yet
        if isempty(Cat) && (any(DoAper) || (Args.Rewrite && any(DoZP | DoBlank)))
            [Cat, Head] = readEpochs(VisitDir);
        end
        if any(DoAper)
            if isempty(CoaddCat)
                [CoaddCat, CoaddHead] = readCoadds(VisitDir, Par);
            end
            [Info.AperCorr, Info.AperShift] = correctAperture(Cat, Head, CoaddCat, CoaddHead, DoAper & IsScalar, DoAper & ~IsScalar, Par);
        end
        for Ih = find(DoBlank)'
            blankHeader(Head(Ih), Par.BlankKeys);
            if ~isempty(Cat)
                blankMagnitudes(Cat(Ih), Par);
            end
        end
        for Ih = find(NoDelta)'
            blankHeader(Head(Ih), Par.NoDeltaKeys);
            blankMagnitudes(Cat(Ih), Par);
        end
        for Ih = find(DoZP)'
            shiftKey(Head(Ih), 'LIMMAG', -2.*DeltaZP(Ih));
            setKey(Head(Ih), 'PT_1_V1', numValue(keyValue(Head(Ih), 'PT_1_V1')) .* 10.^(-0.8.*DeltaZP(Ih)));
            if ~isempty(Cat)
                shiftMagnitudes(Cat(Ih), -2.*DeltaZP(Ih), Par);
            end
        end
        for Ih = find(DoHead)'
            shiftKey(Head(Ih), 'PT_ZP',   -DeltaZP(Ih));
            shiftKey(Head(Ih), 'BACKMAG', -DeltaZP(Ih));
        end
        if any(Info.AperCorr)
            % MAG_PSF did not change by a constant: fit the limiting magnitude again
            refitLimMag(Cat(Info.AperCorr), Head(Info.AperCorr));
        end
        Info.EpochZP = DoZP;
        Info.HeadZP  = DoHead;
    end

    % the offset of the epochs from the coadd, on the corrected magnitudes
    if any(DoOffset)
        Info.Offset = coaddOffset(Cat, Head, CoaddCat, CoaddHead, DoOffset, Par);
        for Ih = find(Info.Offset)'
            shiftMagnitudes(Cat(Ih), -Info.Offset(Ih), Par);
            setKey(Head(Ih), 'PT_1_V1', numValue(keyValue(Head(Ih), 'PT_1_V1')) .* 10.^(-0.4.*Info.Offset(Ih)));
            for Key = ["PT_ZP", "BACKMAG", "LIMMAG"]
                shiftKey(Head(Ih), char(Key), -Info.Offset(Ih));
            end
        end
    end
    % after the Norm was corrected
    Info.FNorm = correctFNorm(Head, CoaddNorm, CoaddFNorm, isfinite(DeltaZP) & Ver >= Par.VerScalar(1,:)*Par.VerWeight, Par);

    DoCat = Info.AperCorr | DoZP | DoBlank | NoDelta | Info.Offset ~= 0;
    if any(DoCat | DoHead | Info.FNorm)
        Info.Status = "corrected";
        if Args.Rewrite
            Info.Rewritten = rewriteFiles(VisitDir, Cat, Head, any(DoCat), Args.RemoteUser, Par);
        end
    end
end

% internal functions

function Par = parameters
    % Affected versions [major minor patch commits-after-the-tag], one pair of rows (first; last)
    % per range, and the values of the pipeline's aperture correction (imProc.calib.fitPhotCalibTrans
    % AperCorr* arguments). lv1.4.1 and lv1.4.2 are release branches (lv1.4.0 + transient-search fixes;
    % lv1.4.2 adds forced-photometry fixes) without the photometry fixes of main, so they are affected
    % although they rank above lv1.4.0-19.
    Par.VerScalar     = [1 0 0 0; 1 2 7 44];               % one constant of the aperture correction per crop
    Par.VerSurface    = [1 3 0 0; 1 4 0 6; ...             % the coadd's surface and constant
                         1 4 1 0; 1 4 2 999];
    Par.VerConst      = [1 4 0 7; 1 4 0 52];               % the coadd's x, y and xy terms with the epoch's constant
    Par.VerWrongSign  = [1 0 0 0; 1 4 0 19; ...            % DeltaZP added instead of subtracted
                         1 4 1 0; 1 4 2 999];
    Par.VerOwnZP      = [1 4 0 23];                        % from here the epochs have their own PT_ZP, except in the ranges above
    Par.VerWeight     = [1e9; 1e6; 1e3; 1];
    Par.TolZP         = 1e-6;                              % PT_ZP is the coadd's within this [mag]
    Par.TolNorm       = 1e-9;                              % PT_1_V1 or PT_FNORM as expected within this [mag, relative]
    Par.TolCoef       = 1e-9;                              % APCX/APCY/APCXY of an epoch are its coadd's within this [mag]
    Par.OldSuffix     = '.photcorr_old';                   % the old catalog file, while the files are replaced
    Par.RecordFile    = '.photcorr';                       % empty file in the visit directory, touched by every rewrite
    Par.CoaddTemplate = 'LAST*coadd_Cat_1.fits';
    Par.CoaddHDU      = 3;

    Par.Tags          = ["A1", "A2", "A4", "PS"];
    Par.MagCols       = ["MAG_APER_1", "MAG_APER_2", "MAG_APER_4", "MAG_PSF"];
    Par.FluxCols      = ["FLUX_APER_1", "FLUX_APER_2", "FLUX_APER_4", "FLUX_PSF"];
    Par.RefMag        = "MAG_APER_3";
    Par.RefFlux       = "FLUX_APER_3";
    Par.ZPCol         = "AB_ZP";
    Par.OffsetMinSN   = 100;                               % S/N in the coadd of the stars for the offset to the coadd
    Par.BlankCols     = '^(MAG|MAGERR)_(APER_\d+|PSF)$|^AB_ZP$';             % of epochs without calibration
    Par.BlankKeys     = '^PT_(\d+|P)_[VF]\d+$|^PT_P_N[XY][12]$|^(PT_FNORM|BACKMAG|LIMMAG|LIMMAGER)$';
    Par.NoDeltaKeys   = '^(PT_1_V1|PT_FNORM|PT_ZP|BACKMAG|LIMMAG|LIMMAGER)$';  % of epochs without a relative zero point
    Par.SelCols       = ["RA", "Dec", "SN", "PSF_CHI2DOF", "FLAGS"];
    Par.MinStars      = 10;
    Par.MatchRadius   = 2;                                 % [arcsec]
    Par.MinSN         = 30;
    Par.MaxSN         = 1000;
    Par.MaxCorrChi2   = 3;                                 % of chi2/(1+(SN*floor/1.086)^2)
    Par.SysFloorRange = [0.01 0.03];                       % floor = SNCHI2 of the coadd, in this range [mag]
    Par.BadFlags      = {'Saturated','NaN','Negative','NearEdge'};
    Par.BitDictName   = 'BitMask.Image.Default';
    Par.SigmaClip     = [3 3];
    Par.MaxIter       = 3;
end

function [Cat, Head] = readEpochs(VisitDir)
    % The epoch catalogs and headers of a visit, ordered by epoch, then crop
    [Cat, Head] = pipeline.last.load.loadEpochCatMat(VisitDir, 'Read',"both");
    Cat  = reshape(Cat.',  1, []);
    Head = reshape(Head.', 1, []);
end

function [Cat, Head] = readCoadds(VisitDir, Par)
    % The coadd catalogs of a visit and their image headers (empty if there are none)
    List = dir(fullfile(VisitDir, Par.CoaddTemplate));
    Cat  = [];
    Head = [];
    if ~isempty(List)
        Files = fullfile(VisitDir, {List.name});
        Cat   = AstroCatalog(Files);
        Head  = AstroHeader(Files, Par.CoaddHDU);
    end
end

function N = verValue(Val, Weight)
    % PIPEVER ('<branch>:lv1.2.4' or '<branch>:lv1.4.0-6-g46e16f2b5') -> one comparable number, NaN if not readable
    N = NaN;
    if ischar(Val) || isstring(Val)
        Tok = regexp(char(Val), 'v(\d+)\.(\d+)\.(\d+)(-\d+-g)?', 'tokens', 'once');
        if ~isempty(Tok)
            Num = [str2double(Tok(1:3)), 0];
            if numel(Tok) > 3 && ~isempty(Tok{4})
                Num(4) = str2double(Tok{4}(2:end-2));    % '-6-g' -> 6
            end
            N = Num * Weight;
        end
    end
end

function [Ver, FromCoadd] = coaddVersion(Ver, Head, CoaddHead, Par)
    % Version of the coadd of the same CROPID for the epochs whose own PIPEVER is not readable;
    % for an epoch of a crop without a coadd, the version of the other coadds if they all have
    % the same. FromCoadd: the epochs that got it.
    FromCoadd = false(numel(Head), 1);
    NoVer     = isnan(Ver);
    if ~any(NoVer) || isempty(CoaddHead)
        return
    end
    VerC  = arrayfun(@(H) verValue(keyValue(H, 'PIPEVER'), Par.VerWeight), CoaddHead(:));
    CropC = arrayfun(@(H) numValue(keyValue(H, 'CROPID')), CoaddHead(:));
    CropE = arrayfun(@(H) numValue(keyValue(H, 'CROPID')), Head(:));
    [Has, Loc] = ismember(CropE, CropC);
    Has(Has)   = isfinite(VerC(Loc(Has)));
    Get        = NoVer & Has;
    Ver(Get)   = VerC(Loc(Get));
    FromCoadd(Get) = true;
    Single = unique(VerC(isfinite(VerC)));
    if isscalar(Single)
        Get = NoVer & ~Has;
        Ver(Get) = Single;
        FromCoadd(Get) = true;
    end
end

function Flag = noCalib(Head, EpochZP)
    % Epochs whose Norm is the starting value of a model that was not fitted: there is a
    % Norm, but no number of degrees of freedom and no zero point
    Norm = arrayfun(@(H) numValue(keyValue(H, 'PT_1_V1')), Head(:));
    DOF  = arrayfun(@(H) numValue(keyValue(H, 'PT_DOF')),  Head(:));
    Flag = isfinite(Norm) & ~isfinite(DOF) & ~isfinite(EpochZP);
end

function Flag = noMagnitudes(Cat, Par)
    % True if a catalog has no finite calibrated magnitude (also if it has no sources)
    Cols = find(ismember(string(Cat.ColNames), [Par.MagCols, Par.RefMag]));
    Flag = isempty(Cat.Catalog) || (~isempty(Cols) && ~any(isfinite(columns(Cat.Catalog, Cols)), 'all'));
end

function Done = correctFNorm(Head, CoaddNorm, CoaddFNorm, Use, Par)
    % PT_FNORM of the epochs Use = the coadd's times the ratio of their PT_1_V1 (issue #1565).
    % Done: the headers where it was different.
    FNorm = arrayfun(@(H) numValue(keyValue(H, 'PT_FNORM')), Head(:));
    Right = CoaddFNorm .* arrayfun(@(H) numValue(keyValue(H, 'PT_1_V1')), Head(:)) ./ CoaddNorm;
    Done  = Use & abs(FNorm ./ Right - 1) > Par.TolNorm;   % false if there is no PT_FNORM
    for Ih = find(Done)'
        setKey(Head(Ih), 'PT_FNORM', Right(Ih));
    end
end

function blankHeader(Head, BlankKeys)
    % Blank the keywords of an epoch that match the regular expression BlankKeys
    Data  = Head.Data;
    Names = Data(:,1);
    Names(~cellfun('isclass', Names, 'char')) = {''};
    Data(~cellfun(@isempty, regexp(Names, BlankKeys, 'once')), 2) = {NaN};
    Head.Data = Data;
end

function blankMagnitudes(Cat, Par)
    % NaN in the calibrated magnitudes, their errors and AB_ZP of a catalog
    Cols = find(~cellfun(@isempty, regexp(cellstr(Cat.ColNames), Par.BlankCols, 'once')));
    if ~isempty(Cols) && ~isempty(Cat.Catalog)
        Cat.Catalog = setColumns(Cat.Catalog, Cols, nan(size(Cat.Catalog, 1), numel(Cols)));
    end
end

function [DeltaZP, CoaddZP, CoaddNorm, CoaddFNorm] = relativeZP(Head, CoaddHead, WrongSign, NoCalib, VisitDir)
    % DeltaZP of every epoch from its Norm and that of the coadd of its crop, and the coadd's
    % PT_ZP, PT_1_V1 and PT_FNORM.
    % NaN for the epochs without calibration (NoCalib), which may have no coadd.
    % Error if the coadd of a calibrated epoch is missing: the epoch could be corrected only in part.
    Val     = @(H, Key) reshape(arrayfun(@(X) numValue(keyValue(X, Key)), H), [], 1);
    Ratio   = nan(numel(Head), 1);
    CoaddZP = nan(numel(Head), 1);
    CoaddNorm  = nan(numel(Head), 1);
    CoaddFNorm = nan(numel(Head), 1);
    NormE   = Val(Head, 'PT_1_V1');
    NormE(NoCalib) = NaN;
    Has     = false(numel(Head), 1);
    if ~isempty(CoaddHead)
        [Has, Loc]   = ismember(Val(Head, 'CROPID'), Val(CoaddHead, 'CROPID'));
        NormC        = Val(CoaddHead, 'PT_1_V1');
        FNormC       = Val(CoaddHead, 'PT_FNORM');
        ZPC          = Val(CoaddHead, 'PT_ZP');
        Ratio(Has)   = NormE(Has) ./ NormC(Loc(Has));
        CoaddZP(Has) = ZPC(Loc(Has));
        CoaddNorm(Has)  = NormC(Loc(Has));
        CoaddFNorm(Has) = FNormC(Loc(Has));
    end
    if any(isfinite(NormE) & ~Has)
        error('correctEpochPhot:noCoadd', 'No coadd of %d calibrated epoch catalogs in "%s"', sum(isfinite(NormE) & ~Has), VisitDir);
    end
    Ratio(~(Ratio > 0 & isfinite(Ratio))) = NaN;           % not calibrated
    Sign    = 2 .* WrongSign - 1;                          % Norm ~ 10^(+0.4*DeltaZP) with the wrong sign
    DeltaZP = Sign .* 2.5 .* log10(Ratio);
end

function Flag = zeroMeanCrops(Head, DeltaZP, Par)
    % The epochs of the crops whose DeltaZP have zero mean, as written before the offset to
    % the coadd was taken into account. A single epoch is its own reference.
    Flag = false(numel(Head), 1);
    Crop = arrayfun(@(H) numValue(keyValue(H, 'CROPID')), Head(:));
    for Icrop = unique(Crop(isfinite(Crop) & isfinite(DeltaZP)))'
        In = Crop == Icrop & isfinite(DeltaZP);
        Flag(In) = sum(In) > 1 && abs(mean(DeltaZP(In))) < Par.TolNorm;
    end
end

function Offset = coaddOffset(Cat, Head, CoaddCat, CoaddHead, Use, Par)
    % Offset of the epochs Use from the coadd of their crop [mag], one value per crop, on the
    % aperture-correction stars of the coadd, as PhotCalibTrans.epochOffset; 0 if not measured
    Offset  = zeros(numel(Cat), 1);
    Crop    = arrayfun(@(H) numValue(keyValue(H, 'CROPID')), Head(:));
    Cols    = ["RA", "Dec", Par.RefMag];
    BadMask = badMask(Par);
    for Ik = 1:min(numel(CoaddCat), numel(CoaddHead))
        In = find(Use & Crop == numValue(keyValue(CoaddHead(Ik), 'CROPID')));
        [Found, Loc] = ismember([Par.SelCols, Par.RefMag], string(CoaddCat(Ik).ColNames));
        if ~isempty(In) && all(Found) && ~isempty(CoaddCat(Ik).Catalog)
            V    = double(columns(CoaddCat(Ik).Catalog, Loc));
            Sel  = V(:,3) > Par.OffsetMinSN & starMask(V(:,3), V(:,4), V(:,5), chi2Floor(CoaddHead(Ik), Par), BadMask, Par);
            Star = cell(numel(In), 1);
            for Ii = 1:numel(In)
                Star{Ii} = zeros(0, 3);
                [Found, Loc] = ismember(Cols, string(Cat(In(Ii)).ColNames));
                if all(Found) && ~isempty(Cat(In(Ii)).Catalog)
                    Star{Ii} = double(columns(Cat(In(Ii)).Catalog, Loc));
                end
            end
            Off = PhotCalibTrans.magOffset(V(Sel, [1 2 6]), Star);
            if abs(Off) > Par.TolZP
                Offset(In) = Off;
            end
        end
    end
end

function Floor = chi2Floor(CoaddHead, Par)
    % Systematic floor of the chi2 selection: SNCHI2 of the coadd, in the range allowed [mag]
    Floor = min(max(numValue(keyValue(CoaddHead, 'SNCHI2')), Par.SysFloorRange(1)), Par.SysFloorRange(2));
    if isnan(Floor)
        Floor = Par.SysFloorRange(1);
    end
end

function shiftMagnitudes(Cat, Shift, Par)
    % Add Shift to the calibrated magnitudes and to AB_ZP
    Cols = find(ismember(string(Cat.ColNames), [Par.MagCols, Par.RefMag, Par.ZPCol]));
    if ~isempty(Cols) && ~isempty(Cat.Catalog)
        Cat.Catalog = setColumns(Cat.Catalog, Cols, columns(Cat.Catalog, Cols) + Shift);
    end
end

function refitLimMag(Cat, Head)
    % LIMMAG and LIMMAGER of epochs, as the pipeline computes them from the catalogs
    AI = AstroImage(size(Cat));
    for Ia = 1:numel(AI)
        AI(Ia).CatData    = Cat(Ia);
        AI(Ia).HeaderData = Head(Ia);
    end
    imProc.calib.limmag(AI);                               % writes into the header objects
end

function Own = ownCoefficients(Head, CoaddHead, Par)
    % Epochs whose x, y or xy term of the aperture correction differs from the one of
    % their coadd (same CROPID): they have their own coefficients (from lv1.4.0-53, or
    % corrected before)
    Own   = false(numel(Head), 1);
    Keys  = cellstr(reshape(["APCX_"; "APCY_"; "APCXY_"] + Par.Tags, 1, []));
    CropC = arrayfun(@(H) numValue(keyValue(H, 'CROPID')), CoaddHead(:));
    CoefC = nan(numel(CropC), numel(Keys));
    for Ik = 1:numel(CropC)
        CoefC(Ik, :) = cellfun(@(K) numValue(keyValue(CoaddHead(Ik), K)), Keys);
    end
    for Ic = 1:numel(Head)
        Ik = find(CropC == numValue(keyValue(Head(Ic), 'CROPID')), 1);
        if ~isempty(Ik)
            Coef    = cellfun(@(K) numValue(keyValue(Head(Ic), K)), Keys);
            Own(Ic) = any(abs(Coef - CoefC(Ik, :)) > Par.TolCoef);
        end
    end
end

function [Done, ShiftOut] = correctAperture(Cat, Head, CoaddCat, CoaddHead, IsScalar, IsSurface, Par)
    % Aperture correction of the epoch catalogs and APC0/APCX/APCY/APCXY_<tag> of their
    % headers (#1535, #1552). All the catalogs are stacked and treated in one vectorized
    % pass. Done: the catalogs that were corrected; ShiftOut: the epoch coefficients
    % minus those of its header before (Ncat x 4 x Ntag).
    Ncat = numel(Cat);
    Ntag = numel(Par.Tags);
    Done     = false(Ncat, 1);
    ShiftOut = nan(Ncat, 4, Ntag);

    % header values of every catalog: CCDSEC and the 4 coefficients of every tag
    Sec  = nan(Ncat, 4);
    Coef = nan(Ncat, 4, Ntag);
    Keys = ["APC0_"; "APCX_"; "APCY_"; "APCXY_"];
    KeyNames = [reshape(Keys(:) + Par.Tags, 1, []), "CCDSEC"];   % APC0_A1 APCX_A1 ... APCXY_PS CCDSEC
    KeyCell = cellstr(KeyNames);
    LocKey = zeros(Ncat, 4, Ntag);                         % row of every coefficient in every header
    for Ic = find(IsScalar | IsSurface)'
        % exact keyword names straight from the header cells (getVal's synonym search is slow)
        Names = Head(Ic).Data(:,1);
        Names(~cellfun('isclass', Names, 'char')) = {''};
        [Found, Loc] = ismember(KeyCell, Names);
        Val = nan(1, numel(KeyNames) - 1);
        for Ik = find(Found(1:end-1))
            Val(Ik) = numValue(Head(Ic).Data{Loc(Ik), 2});
        end
        Coef(Ic, :, :)   = reshape(Val, 1, 4, Ntag);
        LocKey(Ic, :, :) = reshape(Loc(1:end-1), 1, 4, Ntag);
        if Found(end)
            Sec(Ic, :) = secValue(Head(Ic).Data{Loc(end), 2});
        end
    end

    % stack the needed columns of all the catalogs that have them: one row per source
    Nc     = 4;                                            % columns before the magnitudes
    Needed = ["X", "Y", Par.RefMag, Par.RefFlux, Par.MagCols, Par.FluxCols, Par.SelCols];
    Ind  = zeros(Ncat, numel(Needed));
    Nrow = zeros(Ncat, 1);
    Part = cell(Ncat, 1);
    PrevNames = NaN;                                       % no catalog has these column names
    for Ic = find(IsScalar | IsSurface)'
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
    if ~any(Nrow > 0)
        return
    end
    A  = vertcat(Part{:});
    G  = repelem((1:Ncat)', Nrow);                         % catalog of every row
    X  = A(:,1);  Y = A(:,2);  M3 = A(:,3);  F3 = A(:,4);

    % normalized positions, as PhotCalibTrans.evalAperPos / imUtil.calib.fitPositionalDiff
    Xn = (X - 0.5 .* (Sec(G,2) + Sec(G,1))) ./ (0.5 .* (Sec(G,2) - Sec(G,1)));
    Yn = (Y - 0.5 .* (Sec(G,4) + Sec(G,3))) ./ (0.5 .* (Sec(G,4) - Sec(G,3)));
    Hm = [ones(size(Xn)), Xn, Yn, Xn.*Yn];                 % the bilinear model of every row

    % epoch coefficients: Shift = epoch coefficients - header coefficients (0 = keep them)
    Shift = zeros(Ncat, 4, Ntag);
    if ~isempty(CoaddCat)
        Shift = epochShifts(A, G, Hm, Coef, Nrow, Needed, Head, CoaddCat, CoaddHead, Par);
    end
    DoTag = false(Ncat, Ntag);                             % the corrected catalogs and tags
    for It = 1:Ntag
        P  = Coef(:,:,It);
        S  = Shift(:,:,It);
        HasSurf = all(isfinite(P), 2) & all(isfinite(Sec), 2);
        Mx = A(:, Nc + It);
        Fx = A(:, Nc + Ntag + It);
        D  = sum(Hm .* P(G,:), 2);                         % the header surface of every row
        dS = sum(Hm .* S(G,:), 2);                         % its change
        % "scalar": the applied constant, the same in every row of a catalog
        R   = Mx - M3 + 2.5 .* log10(Fx ./ F3);
        Use = IsScalar(G) & Fx > 0 & F3 > 0 & isfinite(R);
        Iu  = find(Use);
        [Gf, If] = unique(G(Iu), 'first');                % first finite row of every catalog (rows are grouped by catalog)
        Applied = nan(Ncat, 1);
        Applied(Gf) = R(Iu(If));
        Do = HasCols & HasSurf & ((IsScalar & isfinite(Applied)) | (IsSurface & any(S ~= 0, 2)));
        DoTag(:, It) = Do;
        Rows = Do(G) & IsScalar(G);
        A(Rows, Nc + It) = Mx(Rows) - Applied(G(Rows)) + D(Rows) + dS(Rows);
        Rows = Do(G) & IsSurface(G);
        A(Rows, Nc + It) = Mx(Rows) + dS(Rows);
    end

    % write the corrected magnitude columns and the epoch coefficients back, catalog by catalog
    Done = any(DoTag, 2);
    Last = cumsum(Nrow);
    for Ic = find(Done)'
        Its  = find(DoTag(Ic, :));
        ShiftOut(Ic, :, Its) = Shift(Ic, :, Its);
        Rows = Last(Ic) - Nrow(Ic) + (1:Nrow(Ic));
        Cat(Ic).Catalog = setColumns(Cat(Ic).Catalog, Ind(Ic, Nc + Its), A(Rows, Nc + Its));
        Its  = Its(any(Shift(Ic, :, Its) ~= 0, 2));
        if ~isempty(Its)
            Data = Head(Ic).Data;
            Data(reshape(LocKey(Ic, :, Its), 1, []), 2) = num2cell(reshape(Coef(Ic, :, Its) + Shift(Ic, :, Its), 1, []));
            Head(Ic).Data = Data;
        end
    end
end

function Shift = epochShifts(A, G, Hm, Coef, Nrow, Needed, Head, CoaddCat, CoaddHead, Par)
    % Epoch coefficients minus those of the header, per catalog, coefficient and tag
    % (Ncat x 4 x Ntag, 0 where not fitted), as PhotCalibTrans.epochAperCorr. All the
    % epochs of the visit at once: the match is a sorted-key search (no N_coadd x N_epoch
    % distance matrices) and the clipped fits are computed for all epochs and tags together.
    Ncat   = numel(Nrow);
    Ntag   = numel(Par.Tags);
    Nc     = 4;
    Shift  = zeros(Ncat, 4, Ntag);
    Nstars = zeros(Ncat, 1);
    Col    = @(Name) find(Needed == string(Name), 1);
    BadMask = badMask(Par);
    % the coadd catalogs: the aperture-correction stars of every crop
    Ncoadd  = min(numel(CoaddCat), numel(CoaddHead));
    CropC   = nan(Ncoadd, 1);
    Floor   = nan(Ncoadd, 1);
    CosD    = nan(Ncoadd, 1);
    Star    = cell(Ncoadd, 1);                             % [RA Dec] of the selected stars
    for Ik = 1:Ncoadd
        CropC(Ik) = numValue(keyValue(CoaddHead(Ik), 'CROPID'));
        Floor(Ik) = chi2Floor(CoaddHead(Ik), Par);
        Star{Ik} = zeros(0, 2);
        [Found, Loc] = ismember(Par.SelCols, string(CoaddCat(Ik).ColNames));
        if all(Found) && ~isempty(CoaddCat(Ik).Catalog)
            V   = double(columns(CoaddCat(Ik).Catalog, Loc));
            Sel = starMask(V(:,3), V(:,4), V(:,5), Floor(Ik), BadMask, Par);
            Star{Ik} = V(Sel, 1:2);
            CosD(Ik) = cosd(median(V(Sel, 2)));
        end
    end
    Nsel = cellfun(@(S) size(S, 1), Star);

    % the coadd of every epoch (same CROPID)
    Icoadd = zeros(Ncat, 1);
    for Ic = find(Nrow > 0)'
        Ik = find(CropC == numValue(keyValue(Head(Ic), 'CROPID')), 1);
        if ~isempty(Ik)
            Icoadd(Ic) = Ik;
        end
    end

    % the epoch sources passing the same selection (with the floor of their coadd)
    HasCoadd = Icoadd(G) > 0;
    FloorRow = nan(numel(G), 1);
    FloorRow(HasCoadd) = Floor(Icoadd(G(HasCoadd)));
    RA  = A(:, Col("RA"));
    Dec = A(:, Col("Dec"));
    Sel = HasCoadd & isfinite(RA) & isfinite(Dec) & ...
          starMask(A(:, Col("SN")), A(:, Col("PSF_CHI2DOF")), A(:, Col("FLAGS")), FloorRow, BadMask, Par);
    % an epoch with fewer selected sources, or a coadd with fewer stars, than MinStars is not fitted
    NselEp = accumarray(G(Sel), 1, [Ncat 1]);
    Ok     = Icoadd > 0 & NselEp >= Par.MinStars;
    Ok(Ok) = Nsel(Icoadd(Ok)) >= Par.MinStars;
    Rows   = find(Sel & Ok(G));
    if isempty(Rows)
        return
    end

    % match: for every coadd star, the nearest selected source of every epoch of its
    % crop, kept within MatchRadius. Candidates come from a search on the key
    % crop*1000 + Dec (sorted), within +-MatchRadius in Dec.
    R    = Par.MatchRadius / 3600;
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
    Use  = Use(Nstars(G(Use)) >= Par.MinStars);
    if isempty(Use)
        return
    end

    % the correction each matched star needs, fitted with the bilinear model and the
    % clipping of the coadd fit, per epoch and tag
    Gu  = repmat(G(Use), Ntag, 1);
    Tu  = repelem((1:Ntag)', numel(Use));
    Ratio = A(Use, Nc + Ntag + (1:Ntag)) ./ A(Use, 4);
    Ratio(~(Ratio > 0)) = NaN;
    V   = 2.5 .* log10(Ratio);
    V   = V(:);
    H   = repmat(Hm(Use, :), Ntag, 1);
    Grp = sub2ind([Ncat Ntag], Gu, Tu);
    Fin = isfinite(V) & all(isfinite(H), 2);
    Nfin = accumarray(Grp(Fin), 1, [Ncat*Ntag 1]);
    C   = reshape(permute(Coef, [1 3 2]), Ncat*Ntag, 4);  % header coefficients of every (catalog, tag)
    Fit = Nfin(:) >= Par.MinStars & all(isfinite(C), 2);
    K   = Fin & Fit(Grp);
    Pf  = groupClippedFit(Grp(K), H(K, :), V(K), Ncat*Ntag, Par.SigmaClip, Par.MaxIter);
    Fit = Fit & all(isfinite(Pf), 2);
    S   = zeros(Ncat*Ntag, 4);
    S(Fit, :) = Pf(Fit, :) - C(Fit, :);
    Shift = permute(reshape(S, Ncat, Ntag, 4), [1 3 2]);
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

function P = groupClippedFit(Grp, H, V, Ng, SigmaClip, MaxIter)
    % Linear model V = H*P fitted by imUtil.calib.fitPositionalDiff (unit errors) for
    % every group: least squares, clipped around the median of the residuals by
    % 1.4826*MAD (std if the MAD is 0), MaxIter fits at most; a group stops when the
    % clipping changes nothing or would leave fewer values than parameters.
    % P: Ng x Npar, NaN for a group that cannot be fitted.
    Np     = size(H, 2);
    P      = nan(Ng, Np);
    Use    = true(size(V));
    Active = true(Ng, 1);
    for Iter = 1:MaxIter
        U  = Use & Active(Grp);
        Pi = groupLS(Grp(U), H(U, :), V(U), Ng);
        P(Active, :) = Pi(Active, :);
        if Iter < MaxIter && any(Active)
            Res = V - sum(H .* P(Grp, :), 2);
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
            Active  = Active & Sig > 0 & Nnew >= Np & Changed;
            Use(Active(Grp)) = New(Active(Grp));
        else
            Active(:) = false;
        end
    end
end

function P = groupLS(Grp, H, V, Ng)
    % Least-squares solution of V = H*P in every group, from the normal equations
    % (NaN for a group with fewer values than parameters or a singular matrix)
    Np = size(H, 2);
    HH = zeros(Ng, Np, Np);
    HV = zeros(Ng, Np);
    for I = 1:Np
        HV(:, I) = accumarray(Grp, H(:, I) .* V, [Ng 1]);
        for J = I:Np
            HH(:, I, J) = accumarray(Grp, H(:, I) .* H(:, J), [Ng 1]);
            HH(:, J, I) = HH(:, I, J);
        end
    end
    P = nan(Ng, Np);
    for Ig = find(accumarray(Grp, 1, [Ng 1]) >= Np)'
        M = reshape(HH(Ig, :, :), Np, Np);
        if rcond(M) > 1e-12
            P(Ig, :) = (M \ HV(Ig, :).').';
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

function Mask = starMask(SN, Chi2, Flags, Floor, BadMask, Par)
    % The aperture-correction selection of PhotCalibTrans.aperCorrStarMask
    Flags(isnan(Flags)) = 0;
    Mask = SN > Par.MinSN & SN < Par.MaxSN & ...
           Chi2 ./ (1 + (SN .* Floor ./ 1.086).^2) < Par.MaxCorrChi2 & ...
           bitand(uint32(Flags), BadMask) == 0;
end

function BadMask = badMask(Par)
    % Bit mask of the bad flags
    BD      = BitDictionary(Par.BitDictName);
    BadInd  = double(BD.name2bit(Par.BadFlags));
    BadMask = uint32(sum(2.^BadInd(isfinite(BadInd))));
end

function Text = keyText(H, Key)
    % Header value as text, "none" if it is missing or blank
    Text = keyValue(H, Key);
    if ~(ischar(Text) || isstring(Text)) || strlength(Text) == 0
        Text = 'none';
    end
end

function Files = rewriteFiles(VisitDir, Cat, Head, DoCat, RemoteUser, Par)
    % Replace the epoch MAT files of a visit by the corrected data; returns the names of the files.
    % The new files are written to a local directory, read back and compared, copied
    % next to the old ones, and only then take their names. The old files are kept under
    % another name until all the new ones are in place and the record file is touched.
    Ncrop = numel(unique(arrayfun(@(H) numValue(keyValue(H, 'CROPID')), Head)));
    if mod(numel(Head), Ncrop) ~= 0
        error('correctEpochPhot:grid', 'The epoch catalogs of %s do not form an epoch x crop grid', VisitDir);
    end
    Grid = @(A) reshape(A, Ncrop, []).';                   % epoch x crop, as in the files

    Tmp = tempname;
    mkdir(Tmp);
    Clean = onCleanup(@() rmdir(Tmp, 's'));

    Files = oneFile(VisitDir, '*_sci_proc_Head_1.mat');
    saveLike(fullfile(Tmp, 'Head.mat'), Files, 'ProcHead', Grid(Head));
    New   = string(fullfile(Tmp, 'Head.mat'));
    if DoCat
        Files(2) = oneFile(VisitDir, '*_sci_proc_Cat_1.mat');
        saveLike(fullfile(Tmp, 'Cat.mat'), Files(2), 'ProcCat', Grid(Cat));
        New(2)   = fullfile(Tmp, 'Cat.mat');
    end

    RecFile = string(fullfile(fileparts(Files(1)), Par.RecordFile));
    [~, Id] = fileparts(Tmp);
    Staged = Files + ".photcorr_new_" + Id;                % not the names of another process
    Copy   = compose("cp '%s' '%s' && cmp -s '%s' '%s'", New(:), Staged(:), New(:), Staged(:));
    runShell(sprintf('{ %s; } || { rm -f %s; exit 1; }', strjoin(Copy, ' && '), quoted(Staged)), RemoteUser);

    % keep the old files; if one of these names exists (another process replaces the
    % files now), stop without touching anything that belongs to it
    Old  = Files + Par.OldSuffix;
    Keep = strings(1, numel(Files));
    for If = 1:numel(Files)
        Keep(If) = sprintf("ln '%s' '%s' || { rm -f %s; exit 1; }; ", Files(If), Old(If), quoted([Staged, Old(1:If-1)]));
    end
    Move = [compose("mv -fT '%s' '%s'", Staged(:), Files(:)); "touch '" + RecFile + "'"];
    Back = compose("mv -f '%s' '%s'", Old(:), Files(:));
    runShell(sprintf('%s{ %s || { %s; rm -f %s; exit 1; }; } && rm -f %s', strjoin(Keep, ''), strjoin(Move, ' && '), ...
                     strjoin(Back, '; '), quoted(Staged), quoted(Old)), RemoteUser);
end

function Text = quoted(Names)
    % File names for a shell command
    Text = char(strjoin("'" + Names(:) + "'", ' '));
end

function File = oneFile(VisitDir, Template)
    % Full name of the single file that matches a template
    List = dir(fullfile(VisitDir, Template));
    if ~isscalar(List)
        error('correctEpochPhot:file', 'Found %d files %s in %s', numel(List), Template, VisitDir);
    end
    File = string(fullfile(List.folder, List.name));
end

function saveLike(File, OldFile, VarName, Obj)
    % Save catalogs or headers as variable VarName, in the form they have in OldFile, and check the file
    Old = whos('-file', OldFile, VarName);
    S.(VarName) = Obj;
    if strcmp(VarName, 'ProcCat') && strcmp(Old.class, 'struct')
        S.(VarName) = reshape(struct('Catalog',{Obj.Catalog}, 'ColNames',{Obj.ColNames}, 'ColUnits',{Obj.ColUnits}), size(Obj));
    elseif strcmp(VarName, 'ProcHead') && strcmp(Old.class, 'cell')
        S.(VarName) = reshape({Obj.Data}, size(Obj));
    end
    save(File, '-struct', 'S', '-v7');

    WarnState = warning('off', 'MATLAB:load:classNotFound');
    Restore   = onCleanup(@() warning(WarnState));
    Back = load(File, VarName);
    Same = isequal(size(Back.(VarName)), size(Obj));
    if Same
        for Io = 1:numel(Obj)
            Same = Same && isequaln(content(Back.(VarName), Io), content(S.(VarName), Io));
        end
    end
    if ~Same
        error('correctEpochPhot:verify', 'The new file for %s does not read back as written; the old file is not changed', OldFile);
    end
end

function C = content(A, I)
    % Data of one element of a ProcCat or ProcHead variable, in any of its forms
    if iscell(A)
        C = A(I);
    elseif isa(A, 'AstroHeader')
        C = {A(I).Data};
    else
        C = {A(I).Catalog, A(I).ColNames};
    end
end

function runShell(Cmd, RemoteUser)
    % Run a shell command, as RemoteUser if given; error if it fails
    if ~isempty(char(RemoteUser))
        Cmd = sprintf('su - %s -c "%s"', RemoteUser, Cmd);
    end
    [Status, Out] = system(char(Cmd));
    if Status ~= 0
        error('correctEpochPhot:write', 'Replacing the epoch files failed, the old files are kept: %s', strtrim(Out));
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
    I = find(strcmp(H.Data(:,1), Key), 1);
    if isempty(I)
        Val = [];
    else
        Val = H.Data{I,2};
    end
end

function setKey(H, Key, Val)
    % Replace the value of an existing header keyword
    I = find(strcmp(H.Data(:,1), Key), 1);
    if ~isempty(I)
        H.Data{I,2} = Val;
    end
end

function shiftKey(H, Key, Shift)
    % Add Shift to the value of a header keyword, if it has a finite one
    Val = numValue(keyValue(H, Key));
    if isfinite(Val)
        setKey(H, Key, Val + Shift);
    end
end

function V = numValue(Val)
    % Header value -> double (NaN if blank or not a number)
    V = NaN;
    if (isnumeric(Val) || islogical(Val)) && ~isempty(Val)
        V = double(Val(1));
    elseif ischar(Val) || (isstring(Val) && isscalar(Val))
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
