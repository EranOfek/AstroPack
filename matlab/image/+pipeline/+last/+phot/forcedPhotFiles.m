function Result = forcedPhotFiles(Files, RA, Dec, Args)
    % Forced photometry at a sky position in a list of LAST image files, reading only image cutouts
    %   From each Image and Mask file only a small section around the
    %   position is read (the header is read in full, the PSF file too).
    %   The photometry is done by imProc.sources.forcedPhotNew.
    %   A file which cannot be processed does not stop the run: its line in
    %   the output contains NaNs and the reason is given in Status.
    %   For many positions in the same images it is better to read the full
    %   images once, and give all the positions to forcedPhotNew.
    % Input  : - A cell array (or string array) of names of Image files
    %            (e.g., '..._sci_coadd_Image_1.fits'), not compressed.
    %            The Mask and PSF files are expected in the same folder.
    %          - J2000.0 RA [deg]. Either a scalar, or a value per file
    %            (e.g., for a moving object).
    %          - J2000.0 Dec [deg]. Like RA.
    %          * ...,key,val,...
    %            'FixedPos' - If true, then the PSF is fitted exactly at the
    %                   given position. If false, then the fit may move by a
    %                   fraction of a pixel (the default behaviour of
    %                   forcedPhotNew). Default is true.
    %            'Nworkers' - Maximum number of parallel workers. If 0, then
    %                   the files are processed one by one, without a
    %                   parallel pool. Default is 0.
    %            'HalfSize' - Half size of the cutout [pix]. Increased if
    %                   needed for the requested apertures.
    %                   Default is 25 (i.e., 51 by 51 pix).
    %            'AperRadius' - Vector of aperture radii [pix].
    %                   Default is [3 5 6 7].
    %            'Annulus' - Inner and outer radii of the background annulus
    %                   of the aperture photometry [pix].
    %                   Default is [10 12].
    %            'KeyZP' - Cell array of header keywords of the photometric
    %                   zero point. The first one with a finite value is used.
    %                   Default is {'PT_ZP','PH_ZP'}.
    %            'OutZP' - Zero point of FLUX_CAL and FLUXERR_CAL.
    %                   Default is 25.
    %            'PhotArgs' - A cell array of additional arguments to pass to
    %                   forcedPhotNew. Default is {}.
    % Output : - A table with a line per file, in the order of the input:
    %            X, Y - Fitted position in the full image [pix].
    %            FLUX_PSF, FLUXERR_PSF, SN, PSF_CHI2DOF - PSF photometry.
    %            FLUX_APER_n - Flux in the n-th aperture.
    %            BACK_ANNULUS, STD_ANNULUS - Local background and its std.
    %                   Like FLUX_APER_n, NaN if the annulus does not fit in
    %                   the image.
    %            FLAGS - Mask bits around the position.
    %            JD - Middle of the observation: MIDJD, or JD+EXPTIME/2 if
    %                   there is no MIDJD.
    %            EXPTIME, LIMMAG, ZP - From the header.
    %            FLUX_CAL, FLUXERR_CAL - PSF flux scaled from ZP to OutZP.
    %                   No color term is applied.
    %            EdgeDist - Distance from the nearest image edge [pix].
    %            Status - 'ok', 'outside' (the position is not in the image),
    %                   or an error message.
    %            File - File name.
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % Example: T = pipeline.last.phot.forcedPhotFiles(Files, 254.05, 78.2);
    %          T = pipeline.last.phot.forcedPhotFiles(Files, 254.05, 78.2, 'Nworkers',8);
    %          T = sortrows(T(strcmp(T.Status,'ok'),:), 'JD');
    %          errorbar(T.JD, T.FLUX_CAL, T.FLUXERR_CAL, '.')

    arguments
        Files
        RA
        Dec
        Args.FixedPos logical  = true;
        Args.Nworkers          = 0;
        Args.HalfSize          = 25;
        Args.AperRadius        = [3 5 6 7];
        Args.Annulus           = [10 12];
        Args.KeyZP             = {'PT_ZP','PH_ZP'};
        Args.OutZP             = 25;
        Args.PhotArgs cell     = {};
    end

    Files = cellstr(Files);
    Nfile = numel(Files);
    if ~ismember(numel(RA), [1 Nfile]) || ~ismember(numel(Dec), [1 Nfile])
        error('pipeline:last:phot:forcedPhotFiles:coo', 'RA and Dec must be scalars or have one value per file');
    end
    RA    = RA(:).*ones(Nfile,1);
    Dec   = Dec(:).*ones(Nfile,1);

    ColAper  = arrayfun(@(I) sprintf('FLUX_APER_%d',I), 1:numel(Args.AperRadius), 'UniformOutput',false);
    ColPhot  = [{'X','Y','FLUX_PSF','FLUXERR_PSF','SN','PSF_CHI2DOF','FLAGS'}, ColAper, {'BACK_ANNULUS','STD_ANNULUS'}];
    ColHead  = {'JD','EXPTIME','LIMMAG','ZP','EdgeDist'};

    PhotArgs = {'ColCell',ColPhot, 'OutputType','AstroCatalog', 'AddRefStarsDist',0, 'PopulateWCS',false, ...
                'AperRadius',Args.AperRadius, 'Annulus',Args.Annulus};
    if Args.FixedPos
        % MaxStep does not limit the shift of the default '2DGN' method
        PhotArgs = [PhotArgs, {'PsfPhotMethod','2D', 'MaxStep',1e-6}];
    end
    PhotArgs = [PhotArgs, Args.PhotArgs];

    % radius needed around the position for the aperture photometry
    Par.ApRad    = ceil(max([8, Args.Annulus(:).', Args.AperRadius(:).']));  % 8 - the moments radius in moment2
    Par.HalfSize = max(Args.HalfSize, Par.ApRad+1);
    Par.KeyZP    = cellstr(Args.KeyZP);
    Par.IsAper   = ismember(ColPhot, [ColAper, {'BACK_ANNULUS','STD_ANNULUS'}]);
    Par.Ncol     = numel(ColPhot) + numel(ColHead);

    Data   = nan(Nfile, Par.Ncol);
    Status = repmat({''}, Nfile, 1);
    parfor (Ifile=1:Nfile, Args.Nworkers)
        try
            [Data(Ifile,:), Status{Ifile}] = photOneFile(Files{Ifile}, RA(Ifile), Dec(Ifile), Par, PhotArgs);
        catch ME
            Status{Ifile} = ME.message;
        end
    end

    Result = array2table(Data, 'VariableNames',[ColPhot, ColHead]);
    Factor = 10.^(0.4.*(Args.OutZP - Result.ZP));
    Result.FLUX_CAL    = Result.FLUX_PSF.*Factor;
    Result.FLUXERR_CAL = Result.FLUXERR_PSF.*Factor;
    Result.Status      = Status;
    Result.File        = Files(:);
end

function [Row, Status] = photOneFile(File, RA, Dec, Par, PhotArgs)
    % Forced photometry on a cutout of a single image
    % Output : - Line of values: photometry and header columns.
    %          - Status: 'ok' or 'outside'.

    Row    = nan(1, Par.Ncol);
    Status = 'outside';

    Head      = AstroHeader;
    Head.Data = FITS.readHeader1(File, 1);
    WCS       = AstroWCS.header2wcs(Head);
    [X, Y]    = WCS.sky2xy(RA, Dec, 'InUnits','deg');
    Nx        = Head.getVal('NAXIS1');
    Ny        = Head.getVal('NAXIS2');
    EdgeDist  = min([X-0.5, Nx+0.5-X, Y-0.5, Ny+0.5-Y]);

    if EdgeDist>0
        RoundX = min(max(round(X),1), Nx);
        RoundY = min(max(round(Y),1), Ny);
        CCDSEC = [max(1,RoundX-Par.HalfSize), min(Nx,RoundX+Par.HalfSize), ...
                  max(1,RoundY-Par.HalfSize), min(Ny,RoundY+Par.HalfSize)];

        % the cutout, with its own WCS
        AI               = AstroImage;
        AI.Image         = FITS.read1(File, 1, 'CCDSEC',CCDSEC);
        AI.Mask          = cast(FITS.read1(productName(File,'Mask'), 1, 'CCDSEC',CCDSEC), 'uint32');
        AI.MaskData.Dict = BitDictionary('BitMask.Image.Default');
        AI.PSFData.Data  = FITS.read1(productName(File,'PSF'), 1);
        AI.HeaderData    = Head;
        WCS.CRPIX        = WCS.CRPIX - CCDSEC([1 3]) + 1;
        AI.WCS           = WCS;

        Cat       = imProc.sources.forcedPhotNew(AI, 'Coo',[RA Dec], 'CooUnits','deg', PhotArgs{:});
        Phot      = Cat.Catalog;
        Phot(1:2) = Phot(1:2) + CCDSEC([1 3]) - 1;    % position in the full image

        % the aperture photometry is 0 if its stamp is not fully in the image
        if min([RoundX-1, Nx-RoundX, RoundY-1, Ny-RoundY])<Par.ApRad
            Phot(Par.IsAper) = NaN;
        end

        ExpTime = numVal(Head, 'EXPTIME');
        JD      = numVal(Head, 'MIDJD');
        if isnan(JD)
            JD  = numVal(Head, 'JD') + 0.5.*ExpTime./86400;   % JD is the start of the exposure
        end
        ZP      = cellfun(@(Key) numVal(Head, Key), Par.KeyZP);
        ZP      = [ZP(isfinite(ZP)), NaN];

        Row     = [Phot, JD, ExpTime, numVal(Head,'LIMMAG'), ZP(1), EdgeDist];
        Status  = 'ok';
    end
end

function Name = productName(File, Product)
    % Name of another product of the same image
    [Path, Base, Ext] = fileparts(File);
    Name = fullfile(Path, [strrep(Base, '_Image_', ['_' Product '_']), Ext]);
end

function Val = numVal(Head, Key)
    % Numeric value of a header keyword, NaN if missing or not a number
    Val = Head.getVal(Key, 'UseDict',false);
    if ~isnumeric(Val) || ~isscalar(Val)
        Val = NaN;
    end
end
