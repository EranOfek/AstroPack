function [DeltaMag, Info] = bandTransfer(SourceBand, TargetBand, Args)
    % Magnitude transfer between two photometric bands: DeltaMag = m_target - m_source per source
    %   m_target = m_source + DeltaMag. Each band is a transmission curve plus
    %   a magnitude definition (imUtil.calib.resolveBandCurve), so the same
    %   function covers
    %     - instrument -> standard band   (PhotCalibTrans -> {'SDSS','g'}),
    %     - instrument -> other instrument (PhotCalibTrans -> PhotCalibTrans
    %       or any [lambda T] transmission table),
    %     - one filter -> another filter of the same telescope (pass a
    %       [lambda T] / {Family,Band} target with the reference atmosphere
    %       and optics folded in, or a second PhotCalibTrans).
    %   A PhotCalibTrans source is defined against its own reference spectrum
    %   AB*(lambda/RefSpecPivot)^RefSpecSlope, i.e. it transfers the catalog
    %   magnitudes as written (without imProc.calib.applyColorTerm). For
    %   magnitudes that were color-corrected pass
    %   'SourceArgs',{'MagSystem','AB'} instead.
    %   Norm and Tran2D are gray and cancel, so DeltaMag does not depend on
    %   the position in the field.
    %
    %   The spectral energy distribution of each source is taken from one of
    %     'colorlaw' - DeltaMag = P(BP-RP), a polynomial fitted by synthetic
    %                  photometry of a library (Pickles by default), see
    %                  imUtil.calib.fitBandTransferColorLaw.
    %     'powerlaw' - F_nu ~ lambda^alpha, alpha chosen so that the power
    %                  law reproduces the source's Gaia BP-RP; exact integrals.
    %     'template' - a Pickles template per source from BP-RP, G and
    %                  parallax (astro.stars.gaia2picklesClass), reddened by
    %                  its E(B-V); exact integrals.
    %     'spectrum' - the source's own spectrum (e.g. Gaia XP sampled);
    %                  exact integrals, NaN if it covers too little of a band.
    %     'hybrid'   - 'spectrum' where available and covering both bands,
    %                  'colorlaw' otherwise.
    %
    %   The function only computes; writing columns or header keywords is
    %   left to the caller.
    % Input  : - Source band: PhotCalibTrans object, {Family,Band},
    %            [lambda T] matrix [Angstrom], AstroTransmission, or a curve
    %            from imUtil.calib.resolveBandCurve.
    %          - Target band (same forms).
    %          * ...,key,val,...
    %            'Method'     - 'colorlaw' (default) | 'powerlaw' |
    %                           'template' | 'spectrum' | 'hybrid'.
    %            'Color'      - [N x 1] observed Gaia BP-RP [mag]. Needed by
    %                           'colorlaw', 'powerlaw', 'template' and
    %                           (as the fallback) 'hybrid'. Default [].
    %            'Spec'       - [N_wave x N] source spectra for
    %                           'spectrum'/'hybrid'; NaN columns or values =
    %                           no spectrum. Default [].
    %            'SpecWave'   - [N_wave x 1] wavelength of Spec [Angstrom].
    %            'SpecUnits'  - 'flambda' (default) or 'fnu'. Absolute scale
    %                           is irrelevant.
    %            'MinCoverage'- Minimum covered fraction of each band for a
    %                           spectrum (and for the color-law library).
    %                           Default 0.99.
    %            'G', 'Plx', 'PlxErr', 'Ebv', 'GalLat' - for 'template',
    %                           passed to astro.stars.gaia2picklesClass.
    %            'TemplateArgs'- Cell of extra key,val for
    %                           astro.stars.gaia2picklesClass. Default {}.
    %            'ColorLaw'   - A precomputed structure from
    %                           imUtil.calib.fitBandTransferColorLaw (for the
    %                           same bands); reused, not refitted. Default [].
    %            'ColorLawArgs'- Cell of key,val for
    %                           imUtil.calib.fitBandTransferColorLaw (e.g.
    %                           {'PolyOrder',4,'EbvGrid',0:0.1:0.3}). Default {}.
    %            'ColorRange' - [min max] BP-RP accepted by 'colorlaw' and
    %                           'powerlaw'; outside it DeltaMag is NaN.
    %                           Default [] = the color law's fitted range
    %                           ('colorlaw') or no limit ('powerlaw').
    %            'AlphaGrid'  - alpha grid for 'powerlaw'. Default (-6:0.01:12)'.
    %            'Lambda'     - Integration grid [Angstrom]. Default
    %                           (1150:5:25000)'.
    %            'SourceArgs', 'TargetArgs' - Cells of key,val for
    %                           imUtil.calib.resolveBandCurve, e.g.
    %                           {'Atmosphere',struct('ZenithAngle_deg',30)}
    %                           or {'MagSystem','Vega'}. Default {}.
    % Output : - DeltaMag [N x 1] = m_target - m_source; NaN where it cannot
    %            be computed.
    %          - Info structure:
    %            .MethodUsed - [N x 1] string per source ('colorlaw',
    %                          'powerlaw', 'template', 'spectrum' or "" when NaN).
    %            .Coverage   - [N x 2] covered fraction of [source target]
    %                          band by the source spectrum (NaN if unused).
    %            .Alpha      - [N x 1] power-law slope ('powerlaw').
    %            .Template   - [N x 1] Pickles template ('template').
    %            .ColorLaw   - the color-law structure (if used).
    %            .Source, .Target - the resolved band curves.
    % Author : D. Kovaleva (Dec 2026)
    % Example: % catalog magnitudes of an image -> SDSS g (AB)
    %          DM = imUtil.calib.bandTransfer(PC, {'SDSS','g'}, 'Color', BP_RP);
    %          % to any filter given as a table, Vega, through 1.2 airmass
    %          DM = imUtil.calib.bandTransfer(PC, [Wave Tran], 'Color', BP_RP, ...
    %                  'TargetArgs', {'MagSystem','Vega','Atmosphere',struct('ZenithAngle_deg',33.6)});
    %          % exact per-star with Gaia XP spectra, color law where missing
    %          [DM, I] = imUtil.calib.bandTransfer(PC, {'SDSS','r'}, 'Method','hybrid', ...
    %                  'Spec', XPFlux, 'SpecWave', XPWave, 'Color', BP_RP);

    arguments
        SourceBand
        TargetBand
        Args.Method (1,:) char {mustBeMember(Args.Method, {'colorlaw','powerlaw','template','spectrum','hybrid'})} = 'colorlaw'
        Args.Color                 = []
        Args.Spec                  = []
        Args.SpecWave              = []
        Args.SpecUnits (1,:) char {mustBeMember(Args.SpecUnits, {'flambda','fnu'})} = 'flambda'
        Args.MinCoverage           = 0.99
        Args.G                     = []
        Args.Plx                   = []
        Args.PlxErr                = []
        Args.Ebv                   = 0
        Args.GalLat                = []
        Args.TemplateArgs cell     = {}
        Args.ColorLaw              = []
        Args.ColorLawArgs cell     = {}
        Args.ColorRange            = []
        Args.AlphaGrid             = (-6:0.01:12)'
        Args.Lambda                = (1150:5:25000)'
        Args.SourceArgs cell       = {}
        Args.TargetArgs cell       = {}
    end

    Lambda = Args.Lambda(:);
    Src = imUtil.calib.resolveBandCurve(SourceBand, 'Lambda', Lambda, Args.SourceArgs{:});
    Tgt = imUtil.calib.resolveBandCurve(TargetBand, 'Lambda', Lambda, Args.TargetArgs{:});

    % ---- number of sources -------------------------------------------
    Color = Args.Color(:);
    if any(strcmp(Args.Method, {'spectrum','hybrid'}))
        if isempty(Args.Spec) || isempty(Args.SpecWave)
            error('imUtil:calib:bandTransfer:NoSpec', ...
                  'Method ''%s'' needs ''Spec'' and ''SpecWave''.', Args.Method);
        end
        N = size(Args.Spec, 2);
        if ~isempty(Color) && numel(Color) ~= N
            error('imUtil:calib:bandTransfer:SizeMismatch', ...
                  'Color has %d elements but Spec has %d columns.', numel(Color), N);
        end
    else
        if isempty(Color)
            error('imUtil:calib:bandTransfer:NoColor', ...
                  'Method ''%s'' needs ''Color'' (Gaia BP-RP).', Args.Method);
        end
        N = numel(Color);
    end

    DeltaMag = NaN(N, 1);
    Info = struct('MethodUsed', strings(N, 1), 'Coverage', NaN(N, 2), ...
                  'Alpha', NaN(N, 1), 'Template', strings(N, 1), ...
                  'ColorLaw', [], 'Source', Src, 'Target', Tgt);

    switch Args.Method
        case 'colorlaw'
            [DeltaMag, Info.ColorLaw] = viaColorLaw(Src, Tgt, Color, Args);
            Info.MethodUsed(isfinite(DeltaMag)) = "colorlaw";

        case 'powerlaw'
            [DeltaMag, Info.Alpha] = viaPowerLaw(Src, Tgt, Color, Args);
            Info.MethodUsed(isfinite(DeltaMag)) = "powerlaw";

        case 'template'
            [DeltaMag, Info.Template] = viaTemplate(Src, Tgt, Color, Args);
            Info.MethodUsed(isfinite(DeltaMag)) = "template";

        case {'spectrum','hybrid'}
            [DeltaMag, Info.Coverage] = viaSpectrum(Src, Tgt, Args);
            Info.MethodUsed(isfinite(DeltaMag)) = "spectrum";
            if strcmp(Args.Method, 'hybrid') && ~isempty(Color)
                Fill = ~isfinite(DeltaMag) & isfinite(Color);
                if any(Fill)
                    [DMcl, Info.ColorLaw] = viaColorLaw(Src, Tgt, Color(Fill), Args);
                    DeltaMag(Fill) = DMcl;
                    Idx = find(Fill);
                    Info.MethodUsed(Idx(isfinite(DMcl))) = "colorlaw";
                end
            end
    end
end

% =====================================================================
function [DM, CL] = viaColorLaw(Src, Tgt, Color, Args)
    if isempty(Args.ColorLaw)
        CL = imUtil.calib.fitBandTransferColorLaw(Src, Tgt, 'Lambda', Src.Lambda, ...
                 'MinCoverage', Args.MinCoverage, Args.ColorLawArgs{:});
    else
        CL = Args.ColorLaw;
    end
    Range = Args.ColorRange;
    if isempty(Range)
        Range = CL.ColorRange;
    end
    DM = polyval(CL.Coef, Color(:));
    DM(~(Color(:) >= Range(1) & Color(:) <= Range(2))) = NaN;
end

function [DM, Alpha] = viaPowerLaw(Src, Tgt, Color, Args)
    % alpha(BP-RP) by inverting the synthetic BP-RP of F_nu ~ lambda^alpha.
    L  = Src.Lambda;
    BP = imUtil.calib.resolveBandCurve({'GAIA','BP'}, 'Lambda', L, 'MagSystem', 'Vega');
    RP = imUtil.calib.resolveBandCurve({'GAIA','RP'}, 'Lambda', L, 'MagSystem', 'Vega');
    AG = Args.AlphaGrid(:).';
    F  = (L ./ 5500) .^ AG;                                   % [N_lambda x N_alpha]
    CG = imUtil.calib.bandSynMag(F, BP) - imUtil.calib.bandSynMag(F, RP);
    DG = imUtil.calib.bandSynMag(F, Tgt) - imUtil.calib.bandSynMag(F, Src);
    [CGs, Is] = unique(CG);                                   % BP-RP rises with alpha
    Alpha = interp1(CGs, AG(Is).', Color(:), 'linear', NaN);
    DM    = interp1(AG.', DG, Alpha, 'linear', NaN);
    if ~isempty(Args.ColorRange)
        DM(~(Color(:) >= Args.ColorRange(1) & Color(:) <= Args.ColorRange(2))) = NaN;
    end
end

function [DM, Name] = viaTemplate(Src, Tgt, Color, Args)
    N  = numel(Color);
    DM = NaN(N, 1);
    [Name, Res] = astro.stars.gaia2picklesClass(Color(:), 'G', Args.G, 'Plx', Args.Plx, ...
                      'PlxErr', Args.PlxErr, 'Ebv', Args.Ebv, 'GalLat', Args.GalLat, Args.TemplateArgs{:});
    Name = string(Name(:));
    Ok   = Name ~= "";
    if any(Ok)
        Ebv = Res.Ebv(:);
        if isscalar(Ebv)
            Ebv = repmat(Ebv, N, 1);
        end
        Ebv(~isfinite(Ebv)) = 0;
        Lib = imUtil.calib.picklesLibraryFnu(Src.Lambda, 'Names', Name(Ok), ...
                  'Ebv', Ebv(Ok), 'EbvPerName', true);
        [Ms, Cs] = imUtil.calib.bandSynMag(Lib.Fnu, Src);
        [Mt, Ct] = imUtil.calib.bandSynMag(Lib.Fnu, Tgt);
        D = Mt - Ms;
        D(min(Cs, Ct) < Args.MinCoverage) = NaN;
        DM(Ok) = D;
    end
end

function [DM, Cov] = viaSpectrum(Src, Tgt, Args)
    W = Args.SpecWave(:);
    S = Args.Spec;
    if size(S, 1) ~= numel(W)
        error('imUtil:calib:bandTransfer:SpecSize', ...
              'Spec must have numel(SpecWave)=%d rows; it has %d.', numel(W), size(S, 1));
    end
    if strcmp(Args.SpecUnits, 'flambda')
        S = S .* W.^2;                                         % F_nu up to a constant
    end
    L  = Src.Lambda;
    Si = interp1(W, S, L, 'linear', NaN);                      % NaN outside the spectrum
    if isvector(Si) && size(S, 2) == 1
        Si = Si(:);
    end
    [Ms, Cs] = imUtil.calib.bandSynMag(Si, Src);
    [Mt, Ct] = imUtil.calib.bandSynMag(Si, Tgt);
    DM  = Mt - Ms;
    Cov = [Cs, Ct];
    DM(min(Cov, [], 2) < Args.MinCoverage) = NaN;
end
