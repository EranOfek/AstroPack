function CL = fitBandTransferColorLaw(SourceBand, TargetBand, Args)
    % Fit the band-transfer color law DeltaMag(BP-RP) by synthetic photometry of a library
    %   For every library spectrum the synthetic magnitudes in the source
    %   band, the target band and Gaia BP and RP (Vega) are computed; then
    %     DeltaMag = m_target - m_source
    %   is fitted by a polynomial in the synthetic Gaia BP-RP. Applying it to
    %   a star with an observed BP-RP gives m_target = m_source + DeltaMag.
    %   Each band carries its own magnitude system (see
    %   imUtil.calib.resolveBandCurve), so DeltaMag includes e.g. the
    %   reference-spectrum convention of PhotCalibTrans magnitudes and any
    %   AB/Vega offset.
    % Input  : - Source band: any specification accepted by
    %            imUtil.calib.resolveBandCurve (PhotCalibTrans, {Family,Band},
    %            [lambda T], AstroTransmission) or a resolved curve.
    %          - Target band (same forms).
    %          * ...,key,val,...
    %            'Library'    - 'Pickles' (default), or a structure with
    %                           .Fnu [N_lambda x N] and .Lambda [Angstrom]
    %                           (F_nu, arbitrary scale, NaN = not covered),
    %                           optional .Name. Other names ('Phoenix',
    %                           'GaiaXP') are placeholders, not implemented.
    %            'LibraryArgs'- Cell of extra key,val for
    %                           imUtil.calib.picklesLibraryFnu (e.g.
    %                           {'LumClass',{'v','iii'}}). Default {}.
    %            'EbvGrid'    - E(B-V) values each template is reddened by,
    %                           so the law also covers reddened stars.
    %                           Default is 0.
    %            'PolyOrder'  - Polynomial order. Default is 3.
    %            'ColorRange' - [min max] BP-RP fitted (and later accepted).
    %                           Default is [] = the library range.
    %            'MinCoverage'- Library spectra covering less than this
    %                           fraction of any band are dropped. Default 0.99.
    %            'Lambda'     - Wavelength grid [Angstrom] for bands given as
    %                           specifications. Default is (1150:5:25000)'.
    %            'SourceArgs', 'TargetArgs' - Cells of key,val for
    %                           imUtil.calib.resolveBandCurve. Default {}.
    %            'GaiaFamily' - Filter family of Gaia BP/RP. Default 'GAIA'.
    % Output : - CL structure:
    %            .Coef       - polynomial coefficients (polyval order).
    %            .PolyOrder, .ColorRange
    %            .RMS, .MaxAbsResid - fit residuals [mag].
    %            .Color      - [N x 1] library synthetic BP-RP (Vega).
    %            .DeltaMag   - [N x 1] library DeltaMag.
    %            .Resid      - [N x 1] DeltaMag - fit.
    %            .Name, .Ebv - library spectrum names and reddening.
    %            .Library    - library label.
    %            .Source, .Target - the resolved band curves.
    % Author : D. Kovaleva (Dec 2026)
    % Example: CL = imUtil.calib.fitBandTransferColorLaw({'SDSS','r'}, {'SDSS','g'});
    %          CL = imUtil.calib.fitBandTransferColorLaw(PC, {'Johnson','V'}, ...
    %                   'TargetArgs', {'MagSystem','Vega'}, 'EbvGrid', 0:0.1:0.4);
    %          CL = imUtil.calib.fitBandTransferColorLaw(PC, [Wave, Tran]);

    arguments
        SourceBand
        TargetBand
        Args.Library               = 'Pickles'
        Args.LibraryArgs cell      = {}
        Args.EbvGrid               = 0
        Args.PolyOrder             = 3
        Args.ColorRange            = []
        Args.MinCoverage           = 0.99
        Args.Lambda                = (1150:5:25000)'
        Args.SourceArgs cell       = {}
        Args.TargetArgs cell       = {}
        Args.GaiaFamily (1,:) char = 'GAIA'
    end

    % ---- library -----------------------------------------------------
    if isstruct(Args.Library)
        Lib = Args.Library;
        if ~isfield(Lib, 'Name')
            Lib.Name = "spec" + string(1:size(Lib.Fnu, 2));
        end
        if ~isfield(Lib, 'Ebv')
            Lib.Ebv = zeros(1, size(Lib.Fnu, 2));
        end
        Lambda = Lib.Lambda(:);
        LibName = 'user';
    else
        LibName = char(Args.Library);
        switch lower(LibName)
            case 'pickles'
                Lambda = Args.Lambda(:);
                Lib = imUtil.calib.picklesLibraryFnu(Lambda, 'Ebv', Args.EbvGrid, Args.LibraryArgs{:});
            case {'phoenix','gaiaxp'}
                error('imUtil:calib:fitBandTransferColorLaw:NotImplemented', ...
                      'Library ''%s'' is a placeholder and is not implemented yet; use ''Pickles'' or pass a structure.', LibName);
            otherwise
                error('imUtil:calib:fitBandTransferColorLaw:UnknownLibrary', ...
                      'Unknown library ''%s''.', LibName);
        end
    end

    % ---- bands on the library grid -----------------------------------
    Src = imUtil.calib.resolveBandCurve(SourceBand, 'Lambda', Lambda, Args.SourceArgs{:});
    Tgt = imUtil.calib.resolveBandCurve(TargetBand, 'Lambda', Lambda, Args.TargetArgs{:});
    BP  = imUtil.calib.resolveBandCurve({Args.GaiaFamily, 'BP'}, 'Lambda', Lambda, 'MagSystem', 'Vega');
    RP  = imUtil.calib.resolveBandCurve({Args.GaiaFamily, 'RP'}, 'Lambda', Lambda, 'MagSystem', 'Vega');

    [Ms, Cs] = imUtil.calib.bandSynMag(Lib.Fnu, Src);
    [Mt, Ct] = imUtil.calib.bandSynMag(Lib.Fnu, Tgt);
    [Mb, Cb] = imUtil.calib.bandSynMag(Lib.Fnu, BP);
    [Mr, Cr] = imUtil.calib.bandSynMag(Lib.Fnu, RP);

    Color = Mb - Mr;
    DMag  = Mt - Ms;
    Good  = min([Cs Ct Cb Cr], [], 2) >= Args.MinCoverage & isfinite(Color) & isfinite(DMag);

    if isempty(Args.ColorRange)
        ColorRange = [min(Color(Good)), max(Color(Good))];
    else
        ColorRange = Args.ColorRange(:).';
        Good = Good & Color >= ColorRange(1) & Color <= ColorRange(2);
    end
    if sum(Good) <= Args.PolyOrder
        error('imUtil:calib:fitBandTransferColorLaw:TooFewSpectra', ...
              'Only %d usable library spectra for a polynomial of order %d (check band coverage).', ...
              sum(Good), Args.PolyOrder);
    end

    Coef  = polyfit(Color(Good), DMag(Good), Args.PolyOrder);
    Resid = DMag - polyval(Coef, Color);
    Resid(~Good) = NaN;

    CL = struct('Coef', Coef, 'PolyOrder', Args.PolyOrder, 'ColorRange', ColorRange, ...
                'RMS', sqrt(mean(Resid(Good).^2)), 'MaxAbsResid', max(abs(Resid(Good))), ...
                'Color', Color, 'DeltaMag', DMag, 'Resid', Resid, 'Good', Good, ...
                'Name', Lib.Name(:), 'Ebv', Lib.Ebv(:), 'Library', LibName, ...
                'Source', Src, 'Target', Tgt);
end
