function [Coadd, Source, Warning] = onDemandZeroPoint(Coadd, Method, Args)
    % The zero point of an on-demand coadd: its own calibration, else that of the input scaling for wrobust
    %   buildRefImages scales the visits by their PT_ZP to a common zero
    %   point of 25 (imProc.stack.getFluxMatch) and then calibrates the
    %   coadd from its own catalog (PT_ZP). If that calibration failed (no
    %   PT_ZP), then for 'wrobust', whose weighted mean keeps the scale of
    %   its inputs, the zero point of the scaling is set, and the catalog
    %   magnitudes and LIMMAG are computed from it; for 'rproper', whose
    %   scale depends on the number and noise of the inputs, the coadd is
    %   left without zero point and magnitudes.
    % Input  : - An AstroImage of the coadd (one element).
    %          - The stacking method: 'wrobust' | 'rproper'.
    %          * ...,key,val,...
    %            'InputZP' - The zero point of the input scaling (the ZP0
    %                   of imProc.stack.getFluxMatch). Default is 25.
    % Output : - The coadd, with PT_ZP, MAG_* and LIMMAG set if needed.
    %          - Source of the zero point: "calib" (own calibration),
    %            "input" (input scaling) or "none".
    %          - A cell array with a warning text (empty for "calib").
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [Coadd, Source, W] = pipeline.last.coadd.onDemandZeroPoint(Coadd, "wrobust");

    arguments
        Coadd(1,1) AstroImage
        Method string
        Args.InputZP(1,1) double = 25;
    end

    Warning = {};
    if isfinite(double(Coadd.HeaderData.getVal('PT_ZP')))
        % the own calibration
        Source = "calib";
    elseif Method=="wrobust"
        % the zero point of the input scaling
        Source  = "input";
        Coadd   = setZeroPoint(Coadd, Args.InputZP);
        Warning = {sprintf('The calibration of the coadd failed: PT_ZP = %g from the scaling of the visits', Args.InputZP)};
    else
        % no zero point
        Source  = "none";
        Coadd   = setZeroPoint(Coadd, NaN);
        Warning = {'The calibration of the coadd failed: no zero point and no magnitudes'};
    end
end

%% Local functions

function Coadd = setZeroPoint(Coadd, ZP)
    % Set PT_ZP, and compute the catalog magnitudes and LIMMAG from it (NaN for ZP = NaN)
    %   Each MAG_<x> column with a FLUX_<x> column gets ZP - 2.5*log10(FLUX_<x>),
    %   NaN for a flux that is not positive.

    Coadd.HeaderData = replaceVal(Coadd.HeaderData, 'PT_ZP', ZP);
    % catalog magnitudes from the fluxes
    Names = string(Coadd.CatData.ColNames);
    for Mag = Names(startsWith(Names, "MAG_"))
        Flux = "FLUX_" + extractAfter(Mag, "MAG_");
        if ismember(Flux, Names)
            F = Coadd.CatData.getCol(char(Flux));
            M = ZP - 2.5.*log10(F);
            M(~(F>0)) = NaN;
            Coadd.CatData.replaceCol(M, {char(Mag)});
        end
    end
    % limiting magnitude from the new magnitudes (NaN without a zero point)
    if isfinite(ZP)
        Coadd = imProc.calib.limmag(Coadd);
    else
        Coadd.HeaderData = replaceVal(Coadd.HeaderData, 'LIMMAG', NaN);
    end
end
