function [Mag, Coverage] = bandSynMag(SpecFnu, Curve)
    % Synthetic magnitude of spectra in a band resolved by imUtil.calib.resolveBandCurve
    %   m = -2.5*log10( int F_nu*T/lambda dlambda / int RefFnu*T/lambda dlambda )
    %   (photon counting). Wavelengths where a spectrum is NaN are left out of
    %   BOTH integrals, so a partly covered band still gives a magnitude; the
    %   fraction of the band that was covered is returned so the caller can
    %   reject it.
    % Input  : - SpecFnu - [N_lambda x N_spec] F_nu on Curve.Lambda, any
    %                      units (only ratios between bands are meaningful
    %                      unless the units are W/m^2/Hz). NaN = not covered.
    %          - Curve   - band structure from imUtil.calib.resolveBandCurve.
    % Output : - Mag      - [N_spec x 1] synthetic magnitudes.
    %          - Coverage - [N_spec x 1] covered fraction of the band's photon
    %                       weight int T/lambda (1 = full coverage).
    % Author : D. Kovaleva (Dec 2026)
    % Example: C = imUtil.calib.resolveBandCurve({'SDSS','g'});
    %          M = imUtil.calib.bandSynMag(C.RefFnu, C);   % = 0

    arguments
        SpecFnu
        Curve struct
    end

    L = Curve.Lambda(:);
    if size(SpecFnu, 1) ~= numel(L)
        error('imUtil:calib:bandSynMag:SizeMismatch', ...
              'SpecFnu must have %d rows (the curve''s wavelength grid); it has %d.', ...
              numel(L), size(SpecFnu, 1));
    end

    W      = Curve.T(:) ./ L;                    % photon weight
    Mask   = ~isnan(SpecFnu);
    S0     = SpecFnu;
    S0(~Mask) = 0;

    Num    = trapz(L, S0 .* W, 1);
    Den    = trapz(L, Mask .* (Curve.RefFnu(:) .* W), 1);
    Full   = trapz(L, W);
    Cov    = trapz(L, Mask .* W, 1) ./ Full;

    Mag      = -2.5 .* log10(Num ./ Den);
    Mag(~(Num > 0) | ~(Den > 0)) = NaN;
    Mag      = Mag(:);
    Coverage = Cov(:);
end
