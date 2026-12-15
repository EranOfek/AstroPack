function [T, Nupix, Nra] = wrapRaUpix(T)
    % Bring RA into [0, 360) and recompute the healpix indices where they are wrong or missing
    %     For the columns of old visits (issues #528, #1564): up to pipeline version lv1.2.5
    %     RA could be outside [0, 360), and up to lv1.2.3 the healpix indices of rows with
    %     RA < 0 could be wrong. The indices are recomputed only in the rows with RA outside
    %     [0, 360), and in those where all three are 0 (not in the file). The other rows
    %     are not changed.
    % Input  : - Structure of column arrays with the fields ra and dec [deg], and optionally
    %            ra1..ra4, rau1..rau4 (image corners, [deg]) and upix_par, upix_low, upix_hig.
    % Output : - The same structure, corrected.
    %          - Number of rows with recomputed healpix indices.
    %          - Number of rows where an RA (centre or corner) was outside [0, 360).
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % Example: T = struct('ra',-0.5636, 'dec',69.9119, 'upix_par',uint64(1), 'upix_low',uint64(322475), 'upix_hig',uint64(1));
    %          T = pipeline.last.insertDB.util.wrapRaUpix(T);   % T.ra = 359.4364, T.upix_low = 513887
    UpixCol   = ["upix_par", "upix_low", "upix_hig"];
    UpixNside = 2.^[3, 8, 16];   % as in imProc.header.addAirMass and imProc.cat.addAirMass
    RaCol     = ["ra", "ra"+(1:4), "rau"+(1:4)];
    RaCol     = RaCol(isfield(T, RaCol));

    IsUpix = isfield(T, 'ra') && isfield(T, 'dec') && all(isfield(T, UpixCol));
    if IsUpix
        Redo = T.ra < 0 | T.ra >= 360 | (T.upix_par == 0 & T.upix_low == 0 & T.upix_hig == 0);
        Redo = Redo & isfinite(T.ra) & isfinite(T.dec);
    else
        Redo = false;
    end

    IsOut = false;
    for Icol = 1:numel(RaCol)
        Col = RaCol(Icol);
        Out = T.(Col) < 0 | T.(Col) >= 360;   % false for NaN
        if any(Out)
            RA = mod(T.(Col)(Out), 360);
            RA(RA >= 360) = 0;                % mod(-1e-15, 360) is 360
            T.(Col)(Out)  = RA;
            IsOut = IsOut | Out;
        end
    end

    if any(Redo)
        RAD = 180./pi;
        for Icol = 1:numel(UpixCol)
            Col = UpixCol(Icol);
            T.(Col)(Redo) = celestial.healpix.ang2pix(UpixNside(Icol), double(T.ra(Redo))./RAD, double(T.dec(Redo))./RAD, 'UniqueID',true);
        end
    end
    Nupix = nnz(Redo);
    Nra   = nnz(IsOut);
end
