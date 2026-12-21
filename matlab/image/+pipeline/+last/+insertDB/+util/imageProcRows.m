function T = imageProcRows(HP, HC, Spec, JDnow)
    % The image_proc rows of the epoch image headers of one visit
    %     Converts the headers to the columns of Spec (util.headers2columns), wraps RA
    %     and recomputes upix for old visits (util.wrapRaUpix, issue #1564), and adds the
    %     computed columns ingestion_time_jd and id_coadd: the ID_COADD of the coadd
    %     with the same CROPID whose ID_PROCF..ID_PROCL range contains the epoch
    %     ID_PROC, 0 if there is none (a visit or crop without a coadd).
    %     Used by insertArchiveImageHeaders2DB and insertArchiveSourceCatalogs2DB, so that
    %     both write the same rows.
    % Input  : - AstroHeader array of the epoch image headers.
    %          - AstroHeader array of the coadd image headers (HDU 1 of the
    %            *coadd_Image_1.fits files); may be empty.
    %          - Column specification of image_proc (util.loadColumnSpec).
    %          - Julian day of the ingestion (UTC).
    % Output : - Structure of column arrays, one row per epoch header.
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % Example: T = pipeline.last.insertDB.util.imageProcRows(HP, HC, SpecProc, JDnow);

    arguments
        HP
        HC
        Spec
        JDnow (1,1) double
    end

    T = pipeline.last.insertDB.util.headers2columns(HP, Spec);
    T = pipeline.last.insertDB.util.wrapRaUpix(T);
    T.ingestion_time_jd(:) = JDnow;
    T.id_coadd = matchCoaddID(HP, HC);
end

% internal functions

function ID = matchCoaddID(HP, HC)
    % id_coadd of every epoch header: the coadd with the same CROPID whose
    % ID_PROCF..ID_PROCL range contains the epoch ID_PROC (0 if none)
    Nc = numel(HC);
    CropC = zeros(Nc,1); First = zeros(Nc,1,'uint64'); Last = zeros(Nc,1,'uint64'); IDC = zeros(Nc,1,'uint64');
    for Ic = 1:Nc
        CropC(Ic) = numValue(keyValue(HC(Ic), 'CROPID'));
        First(Ic) = idValue(keyValue(HC(Ic), 'ID_PROCF'));
        Last(Ic)  = idValue(keyValue(HC(Ic), 'ID_PROCL'));
        IDC(Ic)   = idValue(keyValue(HC(Ic), 'ID_COADD'));
    end
    Np = numel(HP);
    ID = zeros(Np, 1, 'uint64');
    for Ip = 1:Np
        Crop = numValue(keyValue(HP(Ip), 'CROPID'));
        IDP  = idValue(keyValue(HP(Ip), 'ID_PROC'));
        Ic   = find(CropC == Crop & First <= IDP & IDP <= Last & IDP > 0, 1);
        if ~isempty(Ic)
            ID(Ip) = IDC(Ic);
        end
    end
end

function V = numValue(Val)
    % Header value -> double (NaN if blank, not a number, or complex: the
    % pipeline writes e.g. PSF_ERR = sqrt(negative), and the ClickHouse mex
    % cannot insert complex values)
    if isnumeric(Val) || islogical(Val)
        if isempty(Val)
            V = NaN;
        else
            V = double(Val(1));
        end
    elseif ischar(Val) || isstring(Val)
        V = str2double(Val);
    else
        V = NaN;
    end
    if ~isreal(V)
        V = NaN;
    end
end

function Val = keyValue(H, Key)
    % Raw value of a header keyword ([] if missing)
    I = find(strcmp(H.Data(:,1), Key), 1);
    if isempty(I)
        Val = [];
    else
        Val = H.Data{I,2};
    end
end

function V = idValue(Val)
    % ID header value (text) -> uint64, 0 if missing
    V = uint64(0);
    if ischar(Val) || isstring(Val)
        T = sscanf(char(Val), '%lu');
        if ~isempty(T)
            V = T;
        end
    elseif isnumeric(Val) && ~isempty(Val) && ~isnan(Val)
        V = uint64(Val);
    end
end
