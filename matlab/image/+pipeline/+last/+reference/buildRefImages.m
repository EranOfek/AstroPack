function [Result,Info] = buildRefImages(RefID, Args)
    % given a grid of reference images, build them from proc/coadd images
    %     employs proc/coadd image DB     
    %
    % Input  : - Reference image ID or a vector of IDs, i.e. the row index
    %            (indices) in the reference grid table, which is the REFID
    %            of the grid built by buildRefGrid.
    %            Default is 213787 (M51, Ref202.451+47.383).
    %            If empty, all the rows of the grid are processed (only the
    %            rows with use=true, when the grid has a 'use' column).
    %            Ignored when the ad hoc 'RA'/'Dec' arguments are given.
    %          * ...,key,val,...
    %            'RefTable' - A table with the grid of reference images: coordinates of image
    %                   centers and corners (RA, Dec, RA1-RA4, Dec1-Dec4), and
    %                   optionally the image rotation PA [deg] (see buildRefGrid);
    %                   without PA the reference image is North-oriented.
    %                   If empty, then load file in 'RefTableName' arg.
    %            'RefTableName'    - File containing the reference image grid table.
    %                   Default is 'LAST_RefIm_Grid_v3.mat'.
    %                   When the grid has REFID, OBJECT, FIELDID and UPIX_PAR,
    %                   UPIX_LOW, UPIX_HIG columns (see buildRefGrid), they are written to the header
    %                   keywords of the same names, and REFID is the field
    %                   part of the file names.
    %         'RefWCS'               - if not empty, use an array of pre-built WCS, e.g., from the RefGrid object (def. empty)
    %         'RA'                   - [deg] optional array of sky point RA for building ad hoc, North-oriented
    %                   reference image(s), instead of using the RefID/RefTable grid (def. empty)
    %         'Dec'                  - [deg] array of sky point Dec, matching 'RA' element-by-element (def. empty)
    %         'RefName'              - optional string/cellstr array, matching 'RA'/'Dec' element-by-element,
    %                   used as the output filename tag for ad hoc sky points instead of the grid index.
    %                   Default (if 'RA' is given but 'RefName' is not) is a sequential "1","2",... (def. empty)
    %         'Naxis1'               - the pixel size of a reference image, X axis (def. 1716)
    %         'Naxis2'               - the pixel size of a reference image, Y axis (def. 1716)
    %         'CropSize'             - the pixel size of the input crops. The crops are searched in a cone around the
    %                   reference centre, of the radius: distance to the reference corners + half the diagonal
    %                   of a crop + 0.05 deg, see celestial.healpix.pixCoversPolygon (issue #1557) (def. 1716)
    %         'NsideLow'             - the healpix Nside of the image DB table (def. 2^8)
    %         'DB'                   - a DB object; auto-generated from the connection args below if not supplied (def. empty)
    %         'InputVersion'         - which visit coadds the reference is built from; it sets the defaults of
    %                   'SearchTable', 'Fields', 'GroupByFields', 'BasePath', 'QueryFilter' and 'GainFrom'
    %                   (those given explicitly are kept):
    %                   'v0' - the coadds of the old pipeline, table last.visit_images;
    %                   'v1' - the reprocessed coadds, table last1.image_visit. The file names are taken
    %                          from its 'filename' column, the epochs are grouped by the night and visit
    %                          folders (its jd_start is the start of a series of visits, empty before
    %                          2024-07-14), and the epochs are selected by their FWHM in arcsec (see
    %                          'MaxEpochFWHM') instead of a per-crop FWHM limit in the query (def.).
    %                   The default of 'MaxEpochFWHM' also depends on it.
    %         'SearchTable'          - name of the DB table containing image data
    %                   (def. 'last.visit_images' for v0, 'last1.image_visit' for v1)
    %         'Fields'               - comma-separated list of DB table columns to be retrieved for overlap checks,
    %                   filtering, and control; with a 'filename' column the files are found by it
    %         'GroupByFields'        - table fields used to group images that will be stitched separately, e.g., same
    %                   epoch + telescope (def. {'mountnum','camnum','jd_start'} for v0,
    %                   {'mountnum','camnum','diryear','dirmon','dirday','subdir'} for v1)
    %         'BasePath'             - base path(s) for retrieving the input crop images; each file is looked for in
    %                   all the existing ones (def. 'BasePath_v0' or 'BasePath_v1' of the configuration, see below)
    %         'QueryFilter'          - a user-supplied quality filter injected directly into the SQL query; "1" for no
    %                   filter (def. "fwhm < 4" for v0, where the FWHM is in pixels; "1" for v1)
    %         'MaxEpochFWHM'         - an epoch is used only if the median FWHM of its crops that cover the reference
    %                   is below this value, in the units of the table's 'fwhm' column. Unlike a per-crop limit
    %                   in 'QueryFilter', a single crop with a wider PSF (e.g., in a camera corner) does not
    %                   drop the epoch. If no epoch passes and 'MinEpochAction' is 'best', the reference is
    %                   made from the sharpest of the rejected epochs. Inf for no limit
    %                   (def. Inf for v0, 5 [arcsec] for v1)
    %         'MaxNepoch'            - maximum number of epochs to stack. If finite, the epochs are tried from
    %                   the smallest median FWHM of their crops in the DB, and the search stops when
    %                   this number of epochs is accepted; this limits the memory and run time of
    %                   very deep fields. Inf for no limit (def. Inf)
    %         'RasterResolution'     - polygon rasterization step, in arcsec (def. 3)
    %         'MinCoverage'          - minimum fractional coverage of the reference field required to accept a group (def. 0.999)
    %         'FullCoverage'         - the epochs which pass the cuts with a coverage from 'MinCoverage' to below this
    %                   value are used, but counted in Info.CounterNearFull: most accepted epochs cover the
    %                   reference completely, so many such epochs may mean that crops are missing
    %                   (issue #1557) (def. 0.99999)
    %         'CoverageAlgo'         - algorithm used to check whether the crops of a group cover the reference field:
    %                   'raster' - rasterize the reference polygon and the union of the overlapping crops,
    %                          and compare the two rasters (def.).
    %                   'area'   - sum the exact spherical intersection area of each crop's unique region
    %                          (rau1-4/decu1-4) with the reference polygon, and compare the sum to the
    %                          reference polygon's area.
    %         'MinEpoch'             - minimum number of accepted epochs (groups of images, see 'GroupByFields')
    %                   needed to stack a reference; robust stacking of fewer epochs rejects good pixels
    %                   (issue #1404) (def. 8)
    %         'MinEpochAction'       - what to do with a field below 'MinEpoch':
    %                   'best'  - build the reference from the accepted epoch with the smallest FWHM, through
    %                          the same procCoadd path (background subtraction, warping to the reference
    %                          grid, catalog, PSF) with no pixel rejection; COADDOP is set to 'best';
    %                          a field with no accepted epoch is skipped (def.).
    %                   'skip'  - print a message, return an empty AstroImage for it and go on to the next field;
    %                   'error' - throw buildRefImages:TooFewEpochs.
    %         'StopOnError'          - if false, an error while building one field is recorded in Info
    %                   (RefMode "failed", ErrorId, ErrorMessage), the field gets an empty AstroImage and
    %                   the run goes on with the next field; if true, the error stops the run (for
    %                   debugging). A failed DB write (buildRefImages:Write2DB) and MinEpochAction
    %                   'error' stop the run in any case (issue #1556) (def. false)
    %         'SubBack'              - subtract the background in the coaddition step (def. true)
    %         'StackMethod'          - stacking method passed to the coadd function (def. 'wrobust').
    %                   A string array or cellstr, e.g. ["wrobust","proper"], builds one reference per
    %                   method from the same stitched epochs; the products of each method are then
    %                   written to OutputDir/<method>/, and 'Write2DB' must be false
    %         'StackMethodArgs'      - extra arguments controlling the stacking method
    %         'CoaddFunctionArgs'    - extra arguments passed to the coadd function (def. {})
    %         'ClearInputBits'       - mask bits cleared in the input epochs before the coaddition: the coadd
    %                   mask is the OR of the input masks, so coverage bits of the input visit coadds would
    %                   pile up; the coadd sets them again from its own count of images per pixel.
    %                   HighRN and FlatHighStd are cleared as well: OR-ed over all epochs they
    %                   are set on almost every pixel of a reference and carry no information
    %                   (issue #1463) (def. {'CoaddLessImages','NaN','HighRN','FlatHighStd'})
    %         'ClearCoaddBits'       - mask bits cleared in the reference mask after the coaddition (the
    %                   ClearMaskBits argument of the coadd function). Unlike ClearInputBits they are
    %                   still seen by the coadd, i.e. by LowWeightBits. With many epochs the OR of the
    %                   epoch masks sets Negative on most stars, and the photometric calibration then
    %                   rejects them as calibrators (issue #1495) (def. {'Negative'})
    %         'LowWeightBits'        - for 'rproper' only: epoch pixels with one of these bits get the
    %                   per-pixel weight LowWeight in the robust solver, so the epochs without the bit
    %                   dominate there (issue #1495) (def. {'Negative','CR_DeltaHT'})
    %         'LowWeight'            - weight of the LowWeightBits pixels (def. 0.1)
    %         'VarMethod'            - for 'rproper' only: how the noise of each input image is estimated, see
    %                   imProc.stack.coadd_Proper. 'pixdiff' - from pixel differences; 'map' - the mean of the
    %                   variance map, which near a very bright star takes the halo for noise, so that most
    %                   faint sources of the reference are lost (issue #1579) (def. 'pixdiff')
    %                   These four are merged into the coadd_WRobustArgs/coadd_ProperArgs given
    %                   in StackMethodArgs or CoaddFunctionArgs, and override the same keys there.
    %         'backVarArgs'          - arguments of imProc.background.backVar for the background and variance of the
    %                   coadded reference (def. {'Method','backBertinLowerRMS', 'MethodArgs',{}})
    %         'backVarIndivArgs'     - arguments of imProc.background.backVar for the background and variance of
    %                   the single epochs, where they are not populated yet; block size in pix
    %                   (def. {'Method',@imUtil.background.modeVar_LogHist, 'Block',[512 512], 'MethodArgs',{{},{}}})
    %         'multiIterExtractorArgs' - extra arguments of imProc.sources.multiIterExtractor, which finds and
    %                   measures the sources of the reference (def. {})
    %         'psfFitPhotArgs'       - arguments of imProc.sources.psfFitPhot for the PSF fit of the sources. As in
    %                   pipelineI, the fit takes its background from the ring of the aperture photometry and its
    %                   noise from the variance image (issues #1442, #1578). A 'psfFitPhotArgs' in multiIterExtractorArgs
    %                   overrides it; {} - background from the background image
    %                   (def. {'BackFromAnnulus',true, 'BackAnnulus',[10 12]})
    %         'BS_ReMeasureBack'     - do not count the halos of bright stars twice in the background of the
    %                   reference: the smooth halo light, which the background already contains, is subtracted
    %                   from it when the halo model is added, so that the faint stars are not lost (issue #1578).
    %                   The background is measured with backVarArgs. It lets in also noise peaks, so use it
    %                   together with CleanSNRealNoise. A 'BS_ReMeasureBack' in multiIterExtractorArgs
    %                   overrides it (def. true)
    %         'CleanSNRealNoise'     - keep only the sources with S/N > 4 in units of the real noise of a PSF flux.
    %                   The noise of a reference is correlated between the pixels, so that the S/N in the catalog
    %                   is too high and noise peaks pass a limit of 4 (issue #1578). The limit in units of the
    %                   catalog S/N is written to the header (SNLIMIT); the S/N values are not changed.
    %                   A 'CleanSNRealNoise' in multiIterExtractorArgs overrides it (def. true)
    %         'LimMagArgs'           - arguments of imProc.calib.limmag. By default LIMMAG is the magnitude at
    %                   S/N = 5 of the catalog, which is deeper than the real limit, as the noise is correlated.
    %                   {'KeySNFactor','SNFACTOR'} - at a real S/N of 5, using the noise ratio measured with
    %                   CleanSNRealNoise (header SNFACTOR) (issue #1578) (def. {})
    %         'Threshold'            - detection thresholds of the source extraction iterations, in units of
    %                   sigma, from the brightest to the faintest sources (def. [500 100 50 20 4])
    %         'FlagCR'               - flag cosmic rays in the source extraction (def. true)
    %         'EdgeDist'             - distance from the edges of the reference image, in pix, within which the
    %                   pixels get the NearEdge mask bit (def. 13)
    %         'PixScale'             - pixel scale of the reference image, in arcsec/pix (def. 1.25)
    %         'Write2Disk'           - whether to write the products to disk (def. true)
    %         'OutputDir'            - directory where the reference image products are written (def. 'OutputDir'
    %                   of the configuration, see below)
    %         'WriteProp'            - list of AstroImage properties to write to disk (def. ["Image","Cat","Mask","PSF"])
    %         'Write2DB'             - whether to write the header of each reference image into the
    %                   reference image table 'OutputRefTable' (pipeline.last.insertDB.insertRefImages2DB,
    %                   discussion #1500) (def. false)
    %         'RefSet'               - name of the reference set, written into the refset column; mandatory
    %                   with 'Write2DB' (def. "")
    %         'OutputRefTable'       - name of the DB table to be populated with reference-image metadata (def. 'image_ref')
    %         'DbHost'               - DB server host address (def. 'DbHost' of the configuration, see below)
    %         'DbPort'               - DB server port (def. 'DbPort' of the configuration, see below)
    %         'DbUser'               - DB user name for reading the input images (def. 'last_user')
    %         'DbName'               - name of the DB of 'OutputRefTable' on the ClickHouse server (def. 'last1')
    %         'PassToken'            - PasswordsManager token of 'DbUser', used when 'DB' is not given (def. 'LASTDB_User')
    %         'PassTokenRW'          - PasswordsManager token of the write access ('default' user) for
    %                   'Write2DB' (def. 'LASTDB_Root')
    %         'Verbose'              - verbosity level: 0 (mute), 1, 2 (maximal) (def. 0)
    %         'AstrometricCatRad'    - cone radius [deg] for pre-fetching astrometric/photometric
    %                    reference catalogs once per field (def. 1)
    %         'AstrometricCatMagRange' - [min max] magnitude range for the astrometric catalog (def. [12 19.5])
    %         'AstrometricCatPlxRange' - [min max] parallax range [mas] for the astrometric catalog (def. [-Inf 50])
    %         'PhotCatMagRange'       - [min max] magnitude range for the photometric catalog (def. [13 21.5])
    %         'PhotCatPlxRange'       - [min max] parallax range [mas] for the photometric catalog (def. [0.1 100])
    %         'MinFracIsolated'      - minimum fraction of the reference sources that must survive the
    %                   neighboors rejection. In a crowded field a deep reference catalog is left with
    %                   almost no isolated sources; when the fraction is not met the faint limit of the
    %                   magnitude range is brightened automatically. Set to [] to disable.
    %                   The step in which the faint limit is brightened, and
    %                   the brightest limit which may be selected, are
    %                   'AdaptMagStep' (0.5 mag) and 'AdaptMaxDeltaMag' (5 mag) of
    %                   imProc.cat.getAstrometricCatalog; together they also
    %                   bound the number of trials. The faint limit is only
    %                   ever brightened and the bright limit is never
    %                   touched, so a field which already satisfies the
    %                   fraction is unaffected.
    %                   See imProc.cat.getAstrometricCatalog (def. 0.5)
    %         'PSFMethod'            - how imProc.stack.stitchCrops propagates the PSF of the crops
    %                   to the stitched image: 'none', 'central', 'wmean' or 'wmeanclip': as 'wmean', but
    %                   without the crops with a too wide PSF, which leave squares around the stars of a
    %                   proper coadd (issue #1514). (def. 'wmeanclip')
    %         'PSFMaxEdgeRatio'      - for 'wmeanclip': a crop is left out if the fraction of its PSF light at
    %                   the edge of the stamp is above this number times the smallest one of the crops,
    %                   see imProc.stack.stitchCrops. Below 3 also the crops in an
    %                   out-of-focus corner are left out, whose wide PSF is real. (def. 3)
    %         'PhotZPMethod'         - how imProc.stack.stitchCrops finds the zero point of an epoch, by which
    %                   the epochs are brought to a common flux scale before stacking:
    %                   'header'        - the mean over the crops of the first of 'KeyZP' found in their
    %                                     headers (def.);
    %                   'photometricZP' - fit the catalog of the stitched epoch; the catalogs of the visit
    %                                     coadds are already calibrated, so this gives ~25 for every epoch
    %                                     and the epochs are not matched (issue #1121)
    %         'KeyZP'                - header keywords of the zero point, in order of preference
    %                   (def. {'PT_ZP','PH_ZP'})
    %         'KeyPSFNstars'         - header keyword of the number of stars of the epoch PSF; older PSF
    %                   files have no header, so the count is restored from the image header on reading
    %                   (def. 'PSF_NST')
    %         'GainFrom'             - source of the input gain of an epoch; the mean over the stacked epochs
    %                   is passed to procCoadd as its 'Gain' (issue #1558):
    %                   'gain'   - header keyword 'KeyGain': the effective gain of a v1 visit coadd;
    %                   'ncoadd' - header keyword 'KeyNcoadd': the gain of an unweighted mean of
    %                              unit-gain images (the v0 coadds have GAIN = 1).
    %                   The value of an epoch is the harmonic mean over its crops, as the Poisson
    %                   variance goes as 1/gain. (def. 'ncoadd' for v0, 'gain' for v1)
    %         'KeyGain'              - header keyword of the gain (def. 'GAIN')
    %         'KeyNcoadd'            - header keyword of the number of coadded images (def. 'NCOADD')
    %
    %          The configuration file config/LAST.Reference.yml holds the defaults of 'DbHost', 'DbPort',
    %          'OutputDir' and 'BasePath'. They are used when the argument is not given (or is empty).
    %          A setting missing from the configuration gets the value set in getRefConfig below (issue #1560).
    %
    %          The reference header has, besides the keywords of procCoadd: the fixed
    %          NODENUMB, MOUNTNUM, CAMNUM, CROPID, COUNTER = 0, CCDID = 1, FILTER = 'clear',
    %          SUBDIR = '' and LEVEL = 'ref' of the file name; DIRYEAR, DIRMON, DIRDAY = 0
    %          (a reference has no night folder; issue #1498); PIPEVER (tools.git.getVersion,
    %          once per call); UPIX_PAR, UPIX_LOW, UPIX_HIG from the grid columns of the same
    %          names (see buildRefGrid); DATE-OBS (UTC of MIDJD); NEPOCH (number
    %          of stacked epochs, 1 for a 'best' reference); MAXEFWHM and MAXNEPOC (the
    %          'MaxEpochFWHM' and 'MaxNepoch' used, 0 for no limit); REFGRID (the name
    %          of 'RefTableName', blank for a 'RefTable' or an ad hoc sky point) (issue #1499);
    %          NAXIS1, NAXIS2, already in the header in memory, from which the DB row is
    %          written (issue #1498);
    %          ID_REF, the unique ID of the reference: REFID and the build time (see
    %          generateRefImageID; issue #1555).
    %
    % Output : - an AstroImage array of the reference images, one row per field and one column
    %            per stack method (an empty AstroImage for a skipped field)
    %          - Info structure array, one element per field, with the counters CounterFWHM (epochs
    %            above 'MaxEpochFWHM'), CounterMissing (epochs with an input file - Image, Mask, PSF
    %            or Cat - not found), CounterCoverage (epochs below 'MinCoverage'), CounterNearFull
    %            (epochs that pass the cuts with a coverage below 'FullCoverage'), CounterNoZP
    %            (stitched epochs without a PT_ZP), CounterBadWCS, CounterGoodWCS,
    %            CounterBadStitch, NimagesFootprint, and
    %            BestCoverage - the highest coverage of the field reached by an epoch (NaN if none
    %                       was checked);
    %            RefMode  - "stack", "best" (see 'MinEpochAction'), "skipped" or "failed" (see 'StopOnError');
    %            Nepoch   - number of epochs found in the DB (skipped there) or accepted;
    %            BestFWHM - DB FWHM of the epoch used by RefMode "best" (NaN otherwise);
    %            ErrorId, ErrorMessage - of the error of a "failed" field ("" otherwise)
    %          - reference image files (Image, Mask, PSF, Cat) written to disk and image_ref table filled in the DB
    % Author : A.M. Krassilchtchikov (2026 Apr) 
    % Example: G = io.files.load2('LAST_RefIm_Grid_v3.mat'); RefGrid = G.LAST_RefIm_Grid;
    %          D = db.Db.connectLASTdb('Pass','*');
    %          pipeline.last.reference.buildRefImages([],'RefTable',RefGrid,'DB',D); % a most general usage
    %          R=pipeline.last.reference.buildRefImages([145441 145442],'RefTable',RefGrid,'DB',D); % a short test
    %          R=pipeline.last.reference.buildRefImages([],'DB',D,'RA',210.8,'Dec',54.3,'RefName',"myField"); % ad hoc sky point
    %          R=pipeline.last.reference.buildRefImages(171081,'DB',D,'StackMethod',["wrobust","proper"]); % two methods, one stitching
    %          R=pipeline.last.reference.buildRefImages(185468,'RefTable',RefGrid,'DB',D,'InputVersion','v0'); % from the old coadds
    arguments
        RefID                  = 213787;
        Args.RefTable          = [];
        Args.RefTableName      = 'LAST_RefIm_Grid_v3.mat';
        %Args.RefID             = []; % e.g., [120000 120001] or [120000:120020]; input range of ref. image numbers  
        
        Args.RefWCS            = [];    % use an array of pre-built WCS (e.g., from the RefGrid object)
        Args.RA                = [];    % [deg] optional ad hoc sky point(s), instead of the RefID/RefTable grid
        Args.Dec               = [];    % [deg] matching Dec for each Args.RA
        Args.RefName           = [];    % output filename tag(s) for the ad hoc sky point(s); default is sequential numbering
        Args.Naxis1            = 1716;  % the pixel size of a reference image
        Args.Naxis2            = 1716;  % the v3 grid is built for 1716 x 1716

        Args.CropSize          = 1716;  % [pix] the size of the input crops, sets the radius of their search (issue #1557)
        Args.NsideLow          = 2^8; 
        
        Args.DB                = []; % a DB object (auto-generated, if not supplied)
        Args.InputVersion      = 'v1';  % 'v0' | 'v1': sets the defaults of the 'by InputVersion' arguments
        Args.SearchTable       = [];    % [] - by InputVersion
        Args.Fields            = [];    % [] - by InputVersion: the table columns needed to check the overlaps + filtering + control
        Args.GroupByFields     = [];    % [] - by InputVersion: fields employed for grouping images to be stitched separately
        Args.BasePath          = [];    % [] - by InputVersion, from the configuration: base path(s) for image retrieval
        Args.QueryFilter       = [];    % [] - by InputVersion: a user-supplied filter (to be included directly into the SQL query)
        Args.MaxEpochFWHM      = [];    % [] - by InputVersion: limit on the median FWHM of the crops of an epoch
        Args.MaxNepoch         = Inf;   % maximum number of stacked epochs, the sharpest first (Inf - no limit)
                       
        Args.RasterResolution   = 3;     % arcsec
        Args.MinCoverage        = 0.999; % 0.995; % allowed inaccuracy in the required reference field coverage
        Args.FullCoverage       = 0.99999; % accepted epochs below this coverage are counted in Info.CounterNearFull
        Args.CoverageAlgo       = 'raster'; % 'raster' | 'area', see checkPolygonCoverage
                               
        %Args.backVarArgs        = {'Method',@imUtil.background.modeVar_Hist, 'Block',[128 128], 'MethodArgs',{{'Range',[-50 50]}}}
        %Args.backVarArgs        = {'Method',{@imUtil.background.modeVar_Hist, @imUtil.background.rvar} 'Block',[256 256], 'MethodArgs',{{'Range',[-20 20], 'ApplyCeil',false, 'NinBin',100}, {}} };
        %Args.backVarArgs        = {'Method',{@imUtil.background.modeVar_Hist, @imUtil.background.rvar} 'Block',[512 512], 'MethodArgs',{{'Range',[-20 20], 'ApplyCeil',false, 'NinBin',50}, {}} };
        Args.backVarArgs        = {'Method','backBertinLowerRMS', 'MethodArgs',{} };
        %Args.backVarArgs        = {'Method',{@imUtil.background.modeVar_Hist, @imUtil.background.rvar} 'Block',[], 'MethodArgs',{{'Range',[-20 20], 'ApplyCeil',false, 'NinBin',50}, {}} };
        %Args.backVarArgs        = {'Method',@imUtil.background.modeVar_Hist, 'Block',[256 256], 'MethodArgs',{{'Range',[-20 20], 'ApplyCeil',false, 'NinBin',100}, {}} };
        Args.backVarIndivArgs   =  {'Method',@imUtil.background.modeVar_LogHist, 'Block',[512 512], 'MethodArgs',{{},{}}};

        Args.multiIterExtractorArgs = {};
        % the background image is above the local sky, as it includes the halos of the bright stars, so that
        % the PSF fit takes the background from the ring of the aperture photometry, as in pipelineI (issues #1442, #1578)
        Args.psfFitPhotArgs cell    = {'BackFromAnnulus',true, 'BackAnnulus',[10 12]};
        Args.BS_ReMeasureBack logical = true;   % the halos of bright stars are counted once in the background (issue #1578)
        Args.LimMagArgs cell          = {};     % {'KeySNFactor','SNFACTOR'} - LIMMAG at a real S/N of 5 (issue #1578)
        Args.CleanSNRealNoise logical = true;   % S/N limit of the catalog in units of the real, correlated noise (issue #1578)
        Args.FlagCR                 = true;

        Args.GainFrom           = [];   % [] - by InputVersion: 'ncoadd' for v0, 'gain' for v1 (issue #1558)
        Args.KeyGain            = 'GAIN';
        Args.KeyNcoadd          = 'NCOADD';
        Args.KeyPSFNstars       = 'PSF_NST';


        Args.Threshold          = [500 100 50 20 4];

        Args.MinEpoch           = 8;       % minimum number of epochs (accepted groups) to build a reference (issue #1404)
        Args.MinEpochAction     = 'best';  % 'best' | 'skip' | 'error'
        Args.StopOnError logical = false;  % false - record a failed field in Info and go on (issue #1556)
        Args.SubBack            = true;  % don't change unless you understand what you are doing
        Args.StackMethod        = 'wrobust';
        Args.StackMethodArgs    = {}; %{'coadd_WRobustArgs',{'backVarArgs',{'Method',@imUtil.background.modeVar_Hist}}};     
        Args.CoaddFunctionArgs  = {}; % additional arguments to be passed to the coadd function 
        Args.ClearInputBits     = {'CoaddLessImages','NaN','HighRN','FlatHighStd'}; % input mask bits not carried into the reference (issue #1463)
        Args.ClearCoaddBits     = {'Negative'};                % bits OR-ed from the epochs but cleared in the reference mask (issue #1495)
        Args.LowWeightBits      = {'Negative','CR_DeltaHT'};   % rproper: epoch pixels with these bits get the weight LowWeight (issue #1495)
        Args.LowWeight          = 0.1;
        Args.VarMethod          = 'pixdiff';                   % rproper: noise of the input images, 'pixdiff' | 'map' (issue #1579)
        
        Args.PixScale           = 1.25;
        Args.EdgeDist           = 13;  % [pix] distance from the frame edge to flag with the NearEdge mask bit
        
        Args.Write2Disk         = true;
        Args.OutputDir          = [];      % [] - from the configuration
        Args.WriteProp          = ["Image","Cat","Mask","PSF"];
        
        Args.Write2DB           = false;
        Args.RefSet             = "";
        Args.OutputRefTable     = 'image_ref';   % the output DB table name (discussion #1500)
        
        Args.DbHost             = [];      % [] - from the configuration
        Args.DbPort             = [];      % [] - from the configuration
        Args.DbName             = 'last1'
        Args.DbUser             = 'last_user'
        Args.PassToken          = 'LASTDB_User'
        
        Args.PassTokenRW         = 'LASTDB_Root'
        
        Args.AstrometricCatRad     = 1;           % [deg] cone radius for pre-fetching reference catalogs
        Args.AstrometricCatMagRange = [12 19.5];  % magnitude range for the astrometric catalog
        Args.AstrometricCatPlxRange = [-Inf 50];  % parallax range [mas] for the astrometric catalog
        Args.PhotCatMagRange        = [13 21.5];  % magnitude range for the photometric catalog
        Args.PhotCatPlxRange        = [0.1 100];  % parallax range [mas] for the photometric catalog
        Args.MinFracIsolated        = 0.5;        % minimum fraction of isolated reference sources - see imProc.cat.getAstrometricCatalog
        
        Args.Verbose                = 0; % from 0 (mute) to 2 (chatty)


        Args.PhotZPMethod            = 'header';  % 'header'|'photometricZP' (issue #1121)
        Args.KeyZP                   = {'PT_ZP','PH_ZP'};
        Args.PSFMethod               = 'wmeanclip';  % 'none'|'central'|'wmean'|'wmeanclip' (issue #1514)
        Args.PSFMaxEdgeRatio         = 3;            % 'wmeanclip' only
    end
    % 
    RAD = 180/pi;

    % the DB server and the output directory, if not given (issue #1560)
    Config = getRefConfig;
    for Key = ["DbHost","DbPort","OutputDir"]
        if isempty(Args.(Key))
            Args.(Key) = Config.(Key);
        end
    end

    % one or several stack methods, each coadding the same stitched epochs
    StackMethods = string(Args.StackMethod);   % a char vector becomes one method
    StackMethods = StackMethods(:).';
    Nmethod      = numel(StackMethods);
    if Nmethod > 1
        if numel(unique(StackMethods)) < Nmethod
            error('buildRefImages:StackMethod', 'StackMethod must not repeat a method');
        end
        if Args.Write2DB
            error('buildRefImages:StackMethod', 'Write2DB is not supported with several stack methods');
        end
    end

    % make a connection to the image DB
    if isempty(Args.DB)
        PM = PasswordsManager;
        Db.Password = PM.search(Args.PassToken).Pass;
        Args.DB = db.mex.ClickHouseClient(Args.DbHost, Args.DbPort, Args.DbUser, Db.Password);        
    end
    % the write connection and the columns of the reference image table (discussion #1500)
    if Args.Write2DB
        if strlength(Args.RefSet) == 0
            error('buildRefImages:RefSet', 'Write2DB needs the name of the reference set (RefSet)');
        end
        PM = PasswordsManager;
        DBW = db.mex.ClickHouseClient(Args.DbHost, Args.DbPort, 'default', PM.search(Args.PassTokenRW).Pass);
        RefSpec = pipeline.last.insertDB.util.loadColumnSpec(fullfile(fileparts(fileparts(mfilename('fullpath'))), ...
                      '+insertDB', 'sql', 'image_ref_1500.md'), 'TableName',Args.OutputRefTable, 'DbName',Args.DbName);
    end
    

    SkyPointMode = ~isempty(Args.RA);
    if SkyPointMode
        % build an ad hoc, one-row-per-point RefGrid instead of loading the RefID/RefTable grid
        [RefGrid, Args.RefWCS, Args.RefName] = pipeline.last.reference.buildSkyPointGrid(Args.RA, Args.Dec, Args.RefName, ...
            Args.Naxis1, Args.Naxis2, Args.PixScale);
        RefID = 1:height(RefGrid);
    else
        if isempty(Args.RefTable)
            RefGrid = io.files.load2(Args.RefTableName);
            if isstruct(RefGrid) && isfield(RefGrid, 'LAST_RefIm_Grid')
                RefGrid = RefGrid.LAST_RefIm_Grid;   % a file saved by buildRefGrid holds the sub-image grid too
            end
        else
            RefGrid = Args.RefTable;
        end
        % loop over the Reference Image grid that has been read above
        if isempty(RefID)
            if any(strcmp(RefGrid.Properties.VariableNames, 'use'))
                RefID = find(RefGrid.use);   % skip the redundant images (issue #1045)
            else
                RefID = 1:height(RefGrid);
            end
        end
    end
    RefID = RefID(:).';   % a row: for loops over columns, so a column vector would give one iteration with all IDs (issue #1349)
    Nref  = numel(RefID);

    % the defaults of the input table, its columns, the epoch grouping, the file location and the
    % quality filter depend on the version of the input visit coadds
    switch lower(Args.InputVersion)
        case 'v0'
            Def = struct('SearchTable','last.visit_images', ...
                'Fields',"id_visit, upix_low, jd_start, midjd, exptime, fieldid, nodenumb, mountnum, camnum, cropid," + ...
                         "ra1, ra2, ra3, ra4, dec1, dec2, dec3, dec4, rau1, rau2, rau3, rau4, decu1, decu2, decu3, decu4," + ...
                         "diryear, dirmon, dirday, subdir, filetime, fwhm", ...
                'GroupByFields',{{'mountnum','camnum','jd_start'}}, ...
                'BasePath',{Config.BasePath_v0}, ...
                'QueryFilter',"fwhm < 4", ...   % [pix]
                'MaxEpochFWHM',Inf, ...
                'GainFrom','ncoadd');           % GAIN = 1 in the v0 coadd headers
        case 'v1'
            Def = struct('SearchTable','last1.image_visit', ...
                'Fields',"id_coadd, filename, upix_low, jd_start, midjd, exptime, fieldid, nodenumb, mountnum, camnum, cropid," + ...
                         "ra1, ra2, ra3, ra4, dec1, dec2, dec3, dec4, rau1, rau2, rau3, rau4, decu1, decu2, decu3, decu4," + ...
                         "diryear, dirmon, dirday, subdir, filetime, fwhm", ...
                'GroupByFields',{{'mountnum','camnum','diryear','dirmon','dirday','subdir'}}, ...
                'BasePath',{Config.BasePath_v1}, ...
                'QueryFilter',"1", ...
                'MaxEpochFWHM',5, ...   % [arcsec]
                'GainFrom','gain');     % GAIN is the effective gain of the weighted coadd
        otherwise
            error('buildRefImages:InputVersion', 'InputVersion must be ''v0'' or ''v1''');
    end
    for Key = string(fieldnames(Def)).'
        if isempty(Args.(Key))
            Args.(Key) = Def.(Key);
        end
    end
    % the version of the code that builds the references, not that of the epochs (issue #1499)
    PipeVer = tools.git.getVersion;

    % the epoch selection, written to the reference headers (issue #1499); 0 stands for no limit,
    % as FITS has no Inf
    MaxEpochFWHMKey = Args.MaxEpochFWHM;
    MaxEpochFWHMKey(~isfinite(MaxEpochFWHMKey)) = 0;
    MaxNepochKey    = Args.MaxNepoch;
    MaxNepochKey(~isfinite(MaxNepochKey)) = 0;
    if SkyPointMode || ~isempty(Args.RefTable)
        RefGridName = '';   % no grid file
    else
        [~, RefGridName] = fileparts(Args.RefTableName);
    end

    % the products of different years may be on different disks: keep all the existing bases
    Args.BasePath = cellstr(Args.BasePath);
    Args.BasePath = Args.BasePath(isfolder(Args.BasePath));
    if isempty(Args.BasePath)
        error('buildRefImages:BasePath', 'None of the base paths exists');
    end
    
    % one element per field, so that the counters of a field start from 0
    Info = struct('CounterFWHM',num2cell(zeros(1,Nref)), ...      % groups above MaxEpochFWHM
                  'CounterMissing',0, ...   % groups skipped because input files are missing
                  'CounterCoverage',0, ...  % groups below MinCoverage
                  'CounterNearFull',0, ...  % groups used with a coverage from MinCoverage to FullCoverage
                  'CounterNoZP',0, ...      % stitched groups without a zero point
                  'CounterBadWCS',0, 'CounterGoodWCS',0, ...
                  'CounterBadStitch',0, ...   % groups dropped because the stitched image astrometry failed
                  'NimagesFootprint',0, 'BestCoverage',NaN, 'RefMode',"", 'Nepoch',0, 'BestFWHM',NaN, ...
                  'ErrorId',"", 'ErrorMessage',"");

    if ~any(strcmpi(Args.MinEpochAction, {'best','skip','error'}))
        error('buildRefImages:MinEpochAction', 'MinEpochAction must be ''best'', ''skip'' or ''error''');
    end
    UseBestAction = strcmpi(Args.MinEpochAction, 'best');
    MinEpoch = max(Args.MinEpoch, 2);   % stacking needs at least 2 epochs in any case

    % build the mask bit dictionary once and reuse it in every stitchCrops call
    BitDict = BitDictionary('BitMask.Image.Default');

    % the main loop over the reference grid
    K = 0;
    for Iref = RefID
        K = K + 1;
        if SkyPointMode
            Tag = Args.RefName(K);
        elseif any(strcmp(RefGrid.Properties.VariableNames, 'REFID'))
            Tag = string(RefGrid.REFID(Iref));
        else
            Tag = string(Iref);
        end

        % one field: an error is recorded in Info and the run goes on (issue #1556)
        try
            if Args.Verbose > 0
                tstart = tic;
                cprintf('blue','Starting to build reference image %d of %d (field %d) at RA %.2f Dec %.2f \n',K,Nref,Iref,RefGrid.RA(Iref),RefGrid.Dec(Iref));
            end
            
            % read or build the WCS of the target reference image
            if ~isempty(Args.RefWCS)
                RefWCS = Args.RefWCS(Iref);
            else
                % rotated as the grid image, so that the WCS footprint is the polygon
                % of the grid corners used below; North-oriented for a grid without
                % PA (issue #1045)
                if any(strcmp(RefGrid.Properties.VariableNames, 'PA'))
                    PA = RefGrid.PA(Iref)./RAD;   % [deg] -> [rad]
                else
                    PA = [];
                end
                RefWCS = AstroWCS.buildSimpleWCS(RefGrid.RA(Iref),RefGrid.Dec(Iref),'Naxis1',Args.Naxis1,'Naxis2',Args.Naxis2,...
                    'PA',PA,'PixScale',Args.PixScale);
            end        
            % create an empty reference AstroImage and attach the RefWCS to it
            AIref = AstroImage({zeros(Args.Naxis2,Args.Naxis1,'single')}); % rows=Naxis2=Y, cols=Naxis1=X
            AIref.WCS = RefWCS; 
            AIref.WCS.Success = true;  % must have Success=true
            AIref.HeaderData = AIref.WCS.wcs2header; 
        
            % 0. build the ref polygon to be covered and find the healpix coverage
            P0 = [RefGrid.RA1(Iref), RefGrid.Dec1(Iref); RefGrid.RA2(Iref), RefGrid.Dec2(Iref); ...
                  RefGrid.RA3(Iref), RefGrid.Dec3(Iref); RefGrid.RA4(Iref), RefGrid.Dec4(Iref)]; 
            [UpixLow, Raster0] = celestial.healpix.pixCoversPolygon(P0, 'RA0',RefGrid.RA(Iref), 'Dec0',RefGrid.Dec(Iref), ...
                'RasterResolution',Args.RasterResolution, 'CropSize',Args.CropSize, 'PixScale',Args.PixScale, 'NsideLow',Args.NsideLow);
        
            % 1. find the overlapping coadd proc or single-epoch proc images (determined by Args.SearchTable)
            Q = sprintf("select distinct %s from %s where",Args.Fields, Args.SearchTable);
            PixList = strjoin(string(UpixLow(:)).', ", ");
            W = sprintf(" upix_low IN (%s)", PixList);
        
            % add image quality filter
            if ~isempty(Args.QueryFilter)
                W = strcat("(",W,") and ",Args.QueryFilter); 
            end
        
            % send the query and retrieve a table of image characteristics        
            T = Args.DB.query(strcat(Q,W)); 
        
        
            % number of candidate epochs (groups of images) in the DB; the number of accepted
            % epochs can only be smaller, so a sparse field is skipped here, before the catalog
            % pre-fetch, the downloads and the stitching (issue #1404)
            NgroupDB = 0;
            if ~isempty(T)
                NgroupDB = max(findgroups(T(:, Args.GroupByFields)));
            end

            if NgroupDB < MinEpoch && ~(UseBestAction && NgroupDB > 0)
                [Info(K), RefImage] = skipFewEpochs(Info(K), Tag, NgroupDB, MinEpoch, Args.MinEpochAction, 'found in the DB');
            else
                if Args.Verbose > 0
                    fprintf('%d images found in the DB to build reference #%d at %.2f, %.2f \n',height(T), Iref, RefGrid.RA(Iref), RefGrid.Dec(Iref));
                end

                % pre-fetch reference catalogs once for this field (shared across all groups)
                if Args.Verbose > 1
                    fprintf('Pre-fetching astrometric and photometric catalogs (r=%.1f deg)...\n', Args.AstrometricCatRad);
                end
                % Retrieve the two catalogs separately. Fetching their union and
                % splitting it afterwards applies the neighboors rejection of
                % getAstrometricCatalog to the deeper, union range, which in a
                % crowded field discards nearly everything - and a source removed
                % there can not be recovered by the later queryRange. Each range
                % must therefore be filtered within itself, and 'MinFracIsolated'
                % brightens the faint limit when the field is too crowded even
                % for that.
                AstrometricCat = imProc.cat.getAstrometricCatalog(RefGrid.RA(Iref), RefGrid.Dec(Iref), ...
                    'Radius',Args.AstrometricCatRad,'RadiusUnits','deg','OutUnits','rad', ...
                    'RangeMag',Args.AstrometricCatMagRange,'RangePlx',Args.AstrometricCatPlxRange,...
                    'MinFracIsolated',Args.MinFracIsolated);
                PhotCat        = imProc.cat.getAstrometricCatalog(RefGrid.RA(Iref), RefGrid.Dec(Iref), ...
                    'Radius',Args.AstrometricCatRad,'RadiusUnits','deg','OutUnits','rad', ...
                    'RangeMag',Args.PhotCatMagRange,'RangePlx',Args.PhotCatPlxRange,...
                    'MinFracIsolated',Args.MinFracIsolated);
                if Args.Verbose > 1
                    fprintf('   astrometric catalog: %d sources; photometric catalog: %d sources\n', ...
                            sizeCatalog(AstrometricCat), sizeCatalog(PhotCat));
                end

                % identify sets of subimages from the same epoch and telescope to be stitched
                T = sortrows(T, Args.GroupByFields);            
                GroupFields = T(:, Args.GroupByFields);
                [Grp, ~]    = findgroups(GroupFields);                       
            
                Ngroup   = max(Grp);
                if Args.Verbose > 0              
                    fprintf('%d groups of images found\n',Ngroup);
                end
                %
                StackImages = cell(1,Ngroup); % preallocated buffer, trimmed to Nstack after the group loop
                StackGroup  = zeros(1,Ngroup); % group of each accepted epoch
                StackFWHM   = nan(1,Ngroup);   % median DB FWHM of the crops of each accepted epoch
                Nstack = 0;
                Info(K).NimagesFootprint = size(T,1);

                AllGain   = nan(Ngroup,1);
                AllNcoadd = nan(Ngroup,1);
                GroupList = 1:Ngroup;              % epochs to try; extended by the FWHM fallback below
                if isfinite(Args.MaxNepoch)
                    % try the sharpest epochs first, so that the cap keeps the best ones
                    GroupFWHM = splitapply(@(x) median(double(x), 'omitnan'), T.fwhm, Grp);
                    [~, GroupList] = sort(GroupFWHM(:).');   % NaN FWHM go last
                end
                FWHMLimit = Args.MaxEpochFWHM;
                RejFWHM   = nan(1,Ngroup);         % FWHM of the epochs rejected by MaxEpochFWHM
                Ilist     = 0;
                while Ilist < numel(GroupList) % loop by sets of epoch + telescope
                    Ilist  = Ilist + 1;
                    Igroup = GroupList(Ilist);
                
                    TabGrp  = T(Grp == Igroup, :);               
                    Nim     = height(TabGrp);

                    if Args.Verbose > 1
                        fprintf('Group %d: %d images found in the DB \n',Igroup,Nim);
                    end
                
                    % 2. select exposures by specific obs. time, mount, telescope, time span, etc.
                    %
                    % if T2.jd_start ...
                    %   fprintf('Epoch %d is skipped due to..\n', Iepoch);
                    %   continue % to the next epoch
                    % end
                
                    % 3. select the overlapping proc images by some quality
                    %
                    % T2 = T2(quality condition,:)
                
                    Nim = height(TabGrp);
                    if Args.Verbose > 1
                        fprintf('Group %d: %d images selected according to the time and quality criteria \n',Igroup,Nim);
                    end
            
                    % 3a. check whether the crops in TabGrp provide sufficient sky coverage of the reference
                    %     region P0; deselects crops that do not contribute, and skips to the next epoch if
                    %     the surviving crops do not reach Args.MinCoverage
                    %     NB: TabGrp must not be empty here -- isSpherePolyIntersect_mex crashes (rather than
                    %     erroring) on an empty candidate set; guard this call if steps 2/3 above are ever
                    %     implemented and can empty TabGrp
                    switch Args.CoverageAlgo
                        case 'raster'
                            CropsLon = [TabGrp.ra1, TabGrp.ra2, TabGrp.ra3, TabGrp.ra4].';
                            CropsLat = [TabGrp.dec1, TabGrp.dec2, TabGrp.dec3, TabGrp.dec4].';
                        case 'area'
                            CropsLon = [TabGrp.rau1, TabGrp.rau2, TabGrp.rau3, TabGrp.rau4].';
                            CropsLat = [TabGrp.decu1, TabGrp.decu2, TabGrp.decu3, TabGrp.decu4].';
                        otherwise
                            error('buildRefImages:UnknownCoverageAlgo', 'Unknown Args.CoverageAlgo: %s', Args.CoverageAlgo);
                    end
                    [Sel, AllCovered, CoverageAll] = celestial.polygon.checkPolygonCoverage(P0(:,1), P0(:,2), double(CropsLon), double(CropsLat), ...
                        'Algo',Args.CoverageAlgo, 'MinCoverage',Args.MinCoverage, 'RasterResolution',Args.RasterResolution, 'Raster0',Raster0);
                    TabGrp = TabGrp(Sel, :);
                    Info(K).BestCoverage = max(Info(K).BestCoverage, CoverageAll);   % max ignores the initial NaN

                    if Args.Verbose > 1
                        fprintf('Group %d: %d images with actual sky overlap with the reference region\n',Igroup,height(TabGrp));
                    end

                    Nim = height(TabGrp);

                    % the FWHM of the epoch: the median over its crops that cover the reference
                    EpochFWHM = -Inf;
                    if isfinite(Args.MaxEpochFWHM)
                        EpochFWHM = median(double(TabGrp.fwhm), 'omitnan');
                    end
                    if ~AllCovered
                        % incomplete coverage: skip this epoch
                        Info(K).CounterCoverage = Info(K).CounterCoverage + 1;
                        if Args.Verbose > 1
                            fprintf('Incomplete coverage of %.4f, epoch %d is skipped\n', CoverageAll, Igroup);
                        end
                    elseif ~(EpochFWHM < FWHMLimit)
                        % too wide a PSF (or no FWHM): skip this epoch
                        Info(K).CounterFWHM = Info(K).CounterFWHM + 1;
                        RejFWHM(Igroup)     = EpochFWHM;
                        if Args.Verbose > 1
                            fprintf('FWHM %.2f is above MaxEpochFWHM, epoch %d is skipped\n', EpochFWHM, Igroup);
                        end
                    else
                        if CoverageAll < Args.FullCoverage
                            % used, but not complete: a crop may be missing (issue #1557)
                            Info(K).CounterNearFull = Info(K).CounterNearFull + 1;
                            if Args.Verbose > 1
                                fprintf('Near-complete coverage of %.5f, epoch %d is used\n', CoverageAll, Igroup);
                            end
                        end
                        % 4.1 retrieve the crop images
                        if Args.Verbose > 0
                            fprintf('Group %d: %d images filtered, dowloading and stitching...',Igroup,Nim);
                        end

                        if any(strcmp(TabGrp.Properties.VariableNames, 'filename'))
                            % the file name is in the table (v1): the path is the night folder
                            % diryear/dirmon/dirday and the visit folder subdir, under the first
                            % base path that has the file
                            Rel = extractBefore(string(TabGrp.filename), "_") + "/" + ...
                                  compose("%04d/%02d/%02d", double(TabGrp.diryear), double(TabGrp.dirmon), double(TabGrp.dirday)) + ...
                                  "/proc/" + string(TabGrp.subdir) + "/" + string(TabGrp.filename);
                            FilesIm = string(Args.BasePath{1}) + "/" + Rel;
                            for Ib = 2:numel(Args.BasePath)
                                Inot = ~isfile(FilesIm);
                                FilesIm(Inot) = string(Args.BasePath{Ib}) + "/" + Rel(Inot);
                            end
                            Inot = ~isfile(FilesIm);
                            FilesIm(Inot) = string(Args.BasePath{1}) + "/" + Rel(Inot);   % a missing file is reported on the first base
                        else
                            AF = AstroFileName;
                            AF.ProjName = {'LAST', 1, TabGrp.mountnum, TabGrp.camnum};
                            AF.JD = double(TabGrp.jd_start);
                            AF.julday2time;
                            AF.Time = extractBefore(AF.Time, ".") + "." + TabGrp.filetime; % repair the last digits from 'filetime'
                            AF.FieldID = TabGrp.fieldid;
                            AF.CropID  = TabGrp.cropid;
                            AF.Counter = 0;
                            AF.Level   = "coadd";
                            AF.CCDID   = 1;
                            AF.SubDir  = TabGrp.subdir;
                            AF.BasePath                = Args.BasePath(1);
                            AF.BasePathIncludeProjName = true;
                            AF.AddSubDir               = true;

                            % in some visits the coadd file name carries a time different from
                            % the DB one (e.g., when the first image of the visit was rejected):
                            % take the time of a missing file from the single coadd of its crop
                            % in the visit directory (issue #1375)
                            FilesIm = AF.genFull;
                            for Imiss = find(~isfile(FilesIm(:))).'
                                Found = dir(fullfile(fileparts(FilesIm(Imiss)), ...
                                    sprintf('*_000_001_%03d_sci_coadd_Image_1.fits', TabGrp.cropid(Imiss))));
                                if isscalar(Found)
                                    AF.Time(Imiss) = string(regexp(Found.name, '\d{8}\.\d{6}\.\d{3}', 'match', 'once'));
                                    if Args.Verbose > 1
                                        fprintf('\n   %s not found, reading %s', FilesIm(Imiss), Found.name);
                                    end
                                end
                            end

                            FilesIm = AF.genFull;
                        end

                        % the DB may list visits whose files were deleted (e.g., old coadds
                        % removed after the reprocessing): reading them would give empty
                        % images, so check the files first (issue #1492); all the products
                        % that readProducts reads, as it names them, not only the Image (issue #1556)
                        FilesProd = AstroFileName(FilesIm(:)).genProducts('OutProduct',["Image","Mask","PSF","Cat"]);
                        Missing   = ~isfile(FilesProd);
                        MissingFile = FilesProd(find(Missing, 1));
                        Missing   = any(Missing, 2);
                        BadWCS  = false;
                        if ~any(Missing)
                            AI = AstroImage.readProducts(FilesIm, 'UseMex', true);
                            % the PSF file has no header, so the number of stars the PSF
                            % was built from is lost on reading (Nstars = NaN); take it
                            % from the image header, otherwise the proper coadd PSF has
                            % no stars and imProc.psf.fwhm leaves FWHM blank (issue #1499)
                            for Icrop = 1:numel(AI)
                                AI(Icrop).PSFData.Nstars = AI(Icrop).HeaderData.getVal(Args.KeyPSFNstars);
                            end

                            % the crops of an epoch may differ in NCOADD and GAIN (issue #1558)
                            AllGain(Igroup)   = harmonicMean(arrayfun(@(x) x.HeaderData.getVal(Args.KeyGain), AI));
                            AllNcoadd(Igroup) = harmonicMean(arrayfun(@(x) x.HeaderData.getVal(Args.KeyNcoadd), AI));
                            % for:
    %                         AI=pipeline.last.queryDB.loadProducts(TabGrp); % does not load anything ?

                            % check if WCS is present in all the selected crops
                            BadWCS = any(isnan(arrayfun(@(x) x.WCS.PhiP, AI)));
                        end

                        if any(Missing)
                            % input files not found: skip this epoch
                            Info(K).CounterMissing = Info(K).CounterMissing + 1;
                            if Args.Verbose > 0
                                cprintf('red','\n%d of %d input crops have files not found (e.g., %s), skipping the epoch %d\n', ...
                                        sum(Missing), numel(Missing), MissingFile, Igroup);
                            end
                        elseif BadWCS
                            % bad WCS in one or several crops: skip this epoch
                            Info(K).CounterBadWCS = Info(K).CounterBadWCS + 1;
                            if Args.Verbose > 0
                                cprintf('red','\nWCS is not correct in one or several crops, skipping the epoch %d\n',Igroup);
                            end
                        else
                            Info(K).CounterGoodWCS = Info(K).CounterGoodWCS + 1;

                            % 4.2 stitch the set of covering crops
                            %                         telescope.obs.plotFOVfromQueryTable(TabEpoch,'Lines',L)
                            StitchedImage = imProc.stack.stitchCrops(AI, ...
                                'UpdateWCS',true,'UpdateZP',true, ...
                                'AstrometricCat',AstrometricCat,'PhotCat',PhotCat, ...
                                'PhotZPMethod',Args.PhotZPMethod,...
                                'KeyZP',Args.KeyZP,...
                                'PSFMethod',Args.PSFMethod,...
                                'PSFMaxEdgeRatio',Args.PSFMaxEdgeRatio,...
                                'BitDict',BitDict);

                            % Do not coadd a group whose astrometry failed: its WCS
                            % was never refined, so it would be registered on a
                            % wrong solution and silently degrade the reference.
                            % The coadd scales the epochs by their PT_ZP and fails on a missing one
                            % (imProc.stack.getFluxMatch): drop such an epoch (issue #1556)
                            EpochZP = StitchedImage.HeaderData.getVal('PT_ZP');
                            if isempty(StitchedImage.WCS) || ~StitchedImage.WCS.Success
                                Info(K).CounterBadStitch = Info(K).CounterBadStitch + 1;
                                if Args.Verbose > 0
                                    cprintf('red','\nAstrometry of the stitched image failed, skipping the epoch %d\n',Igroup);
                                end
                            elseif ~(isnumeric(EpochZP) && isscalar(EpochZP) && isfinite(EpochZP))
                                Info(K).CounterNoZP = Info(K).CounterNoZP + 1;
                                if Args.Verbose > 0
                                    cprintf('red','\nNo zero point (PT_ZP) of the stitched image, skipping the epoch %d\n',Igroup);
                                end
                            else
                                if isnan(julday(StitchedImage))
                                    StitchedImage.HeaderData = replaceVal(StitchedImage.HeaderData, 'JD', TabGrp.jd_start(1));
                                end

                                if Args.Verbose > 0
                                    fprintf(' done \n');
                                end

                                % add the image to the preallocated stack buffer
                                Nstack = Nstack + 1;
                                StackImages{Nstack} = StitchedImage;
                                StackGroup(Nstack)  = Igroup;
                                if ismember('fwhm', TabGrp.Properties.VariableNames)
                                    StackFWHM(Nstack) = median(double(TabGrp.fwhm), 'omitnan');
                                end
                            end
                        end
                    end

                    if isinf(FWHMLimit) && Args.MaxEpochFWHM < Inf && Nstack > 0
                        break   % the fallback below has found its epoch
                    end
                    if Nstack >= Args.MaxNepoch
                        if Args.Verbose > 0
                            fprintf('Field %s: MaxNepoch=%d epochs accepted, the remaining %d groups are not tried\n', ...
                                    Tag, Args.MaxNepoch, numel(GroupList) - Ilist);
                        end
                        break
                    end
                    % no epoch passed MaxEpochFWHM: with MinEpochAction 'best', try the epochs it
                    % rejected, from the sharpest, until one is accepted, so that a field with only
                    % wide-PSF epochs still gets a single-epoch reference
                    if Ilist == numel(GroupList) && Nstack == 0 && UseBestAction && ~isinf(FWHMLimit) && any(~isnan(RejFWHM))
                        [~, Isort] = sort(RejFWHM);
                        GroupList  = [GroupList, Isort(~isnan(RejFWHM(Isort)))]; %#ok<AGROW>
                        FWHMLimit  = Inf;
                        fprintf('Field %s: no epoch below MaxEpochFWHM=%g - trying the sharpest of the %d rejected ones\n', ...
                                Tag, Args.MaxEpochFWHM, nnz(~isnan(RejFWHM)));   % printed regardless of Verbose
                    end
                end % groups (epochs + telescopes)

                StackImages = [StackImages{1:Nstack}]; % trim to the actual number of accepted images
                % the gains of the stacked epochs only, not of the rejected ones (issue #1558)
                EpochGain   = AllGain(StackGroup(1:Nstack));
                EpochNcoadd = AllNcoadd(StackGroup(1:Nstack));

                % do the stacking
                Nepoch = numel(StackImages);
                Info(K).Nepoch = Nepoch;
                % too few epochs survived the quality/coverage/astrometry checks: robust stacking
                % of a handful of values rejects good pixels and the reference would be shallow
                % and noisy (issue #1404)
                UseBest = Nepoch < MinEpoch && UseBestAction && Nepoch > 0;
                if Nepoch < MinEpoch && ~UseBest
                    [Info(K), RefImage] = skipFewEpochs(Info(K), Tag, Nepoch, MinEpoch, Args.MinEpochAction, 'qualified');
                else
                    FieldMethods = StackMethods;
                    BestArgs     = {};
                    if UseBest
                        % the reference is the epoch with the smallest FWHM (the first one when
                        % the FWHM is unknown), with no pixel rejection
                        [~, Ibest] = min(StackFWHM(1:Nepoch));   % min ignores NaN; all NaN gives 1
                        fprintf('Field %s: %d epoch(s) qualified, fewer than MinEpoch=%d - reference from the best epoch (FWHM %.2f)\n', ...
                                Tag, Nepoch, MinEpoch, StackFWHM(Ibest));   % printed regardless of Verbose
                        StackImages = StackImages(Ibest);
                        EpochGain   = EpochGain(Ibest);
                        EpochNcoadd = EpochNcoadd(Ibest);
                        Nepoch      = 1;
                        Info(K).RefMode  = "best";
                        Info(K).BestFWHM = StackFWHM(Ibest);
                        FieldMethods = repmat("wrobust", 1, Nmethod);
                        BestArgs     = {'RemoveMinMax',false, 'Niter',0};   % merged into coadd_WRobustArgs below
                    else
                        Info(K).RefMode = "stack";
                    end
                    if Args.Verbose > 0
                        cprintf('blue','Coadding %d groups \n',numel(StackImages));
                    end
                
                    % 5. coadd the epochs from different groups of images (e.g., telescopes and cameras)
                    %    rotate, align, and cut the merged crops to the ref. coordinates
                    %    measure background, find sources, populate PSF
                    switch lower(Args.GainFrom)
                        case 'gain'
                            InputMeanGain = mean(EpochGain,'all','omitnan');
                        case 'ncoadd'
                            InputMeanGain = mean(EpochNcoadd,'all','omitnan');
                        otherwise
                            error('Unknown GainFrom option');
                    end

                    % the coverage bits of the epochs describe the input visit coadds:
                    % clear them, so that the coadd sets them from its own count of
                    % images per pixel instead of the OR of all inputs; HighRN and
                    % FlatHighStd would be set almost everywhere by the OR (issue #1463)
                    if ~isempty(Args.ClearInputBits)
                        [~,~,ClearDec] = BitDict.name2bit(Args.ClearInputBits);
                        for Iep = 1:Nepoch
                            MaskEp = StackImages(Iep).MaskData.Data;
                            StackImages(Iep).MaskData.Data = bitand(MaskEp, bitcmp(cast(ClearDec,'like',MaskEp)));
                        end
                    end

                    RefOut = AstroImage.empty(1,0);
                    for Imeth = 1:Nmethod
                        % every method but the last coadds a copy, so that the methods
                        % can not affect each other through the stitched (handle) images
                        if Imeth < Nmethod
                            InputImages = StackImages.copy();
                        else
                            InputImages = StackImages;
                        end

                        % the reference-specific mask handling of the coadd function (issue #1495),
                        % merged into the coadd_*Args the caller may give
                        MethodArgs = [Args.StackMethodArgs(:).', Args.CoaddFunctionArgs(:).'];
                        MethodArgs = pipeline.last.reference.mergeCoaddArgs(MethodArgs, 'coadd_WRobustArgs', [{'ClearMaskBits',Args.ClearCoaddBits}, BestArgs]);
                        ProperArgs = {'ClearMaskBits',Args.ClearCoaddBits, 'LowWeightBits',Args.LowWeightBits, 'LowWeight',Args.LowWeight};
                        if strcmpi(FieldMethods(Imeth), 'rproper')
                            % the noise of the input images without the halos of very bright stars (issue #1579)
                            ProperArgs = [ProperArgs, {'VarMethod',Args.VarMethod}]; %#ok<AGROW>
                        end
                        MethodArgs = pipeline.last.reference.mergeCoaddArgs(MethodArgs, 'coadd_ProperArgs', ProperArgs);

                        % background and S/N limit of the source extraction (issue #1578);
                        % the arguments given by the caller come last and override these
                        ExtractorArgs = [{'psfFitPhotArgs',Args.psfFitPhotArgs, 'BS_ReMeasureBack',Args.BS_ReMeasureBack, ...
                                          'BS_ReMeasureBackArgs',Args.backVarArgs, 'CleanSNRealNoise',Args.CleanSNRealNoise}, ...
                                         Args.multiIterExtractorArgs(:).'];

                        RefImage = pipeline.generic.procCoadd(InputImages','WCS',AIref,...
                                            'multiIterExtractorArgs',ExtractorArgs,...
                                            'Gain',InputMeanGain,...   % procCoadd's unified input-gain arg (issue #1251)
                                            'FlagCR',Args.FlagCR,...
                                            'SubBack',Args.SubBack,...
                                            'SetBackTo0',false,...
                                            'ReMeasureBack',true,...                                    
                                            'Threshold',Args.Threshold,...
                                            'AddBackNoise',true,...
                                            'BS_BackMaxR',1501,...
                                            'AddExtraBack',true,...
                                            'AddExtraVar',true,...
                                            'ZP','PT_ZP',...
                                            'fitPhotCalibTransArgs',{'ExtraCalibArgs',{'MaxSN',1e9}},...  % open the calibrator upper S/N gate: on a deep stack every Gaia G=12-16 calibrator sits above the single-exposure default of 1000, so the fit finds 0 calibrators and fails (issue #1234)
                                            'CleanSN',4,...
                                            'StackMethod',char(FieldMethods(Imeth)), MethodArgs{:},...
                                            'backVarArgs',Args.backVarArgs,...
                                            'backVarIndivArgs',Args.backVarIndivArgs,...
                                            'AddMaskSrcNoise',false,...
                                            'AddLimMag',true,...
                                            'LimMagArgs',Args.LimMagArgs,...
                                            'AddBackMag',true,...
                                            'KeyZP','PT_ZP',...
                                            'BackMagArgs',{});

                        % 5a. flag the frame edges of the coadded/warped reference image
                        EdgeFlag = imUtil.ccdsec.selectNearEdges(size(RefImage.Image), Args.EdgeDist);
                        RefImage.MaskData = RefImage.MaskData.maskSet(EdgeFlag, 'NearEdge', 1);

                        % 5b. the reference keywords, and the ID_REF keyword
                        %     a reference is not made by one telescope, crop or visit: the
                        %     telescope, crop and folder keywords get fixed values (those of the
                        %     file name), so that the DB columns are filled (issues #1498, #1499)
                        JD = RefImage.getStructKey('MIDJD').MIDJD;
                        DateObs = datetime(JD, 'ConvertFrom','juliandate', 'Format','yyyy-MM-dd''T''HH:mm:ss.SSS');
                        RefImage.HeaderData = replaceVal(RefImage.HeaderData, ...
                            {'NODENUMB','MOUNTNUM','CAMNUM','FILTER','CCDID','CROPID','COUNTER','SUBDIR', ...
                             'DIRYEAR','DIRMON','DIRDAY','LEVEL','PIPEVER'}, ...
                            {0, 0, 0, 'clear', 1, 0, 0, '', 0, 0, 0, 'ref', PipeVer});
                        RefImage.HeaderData = replaceVal(RefImage.HeaderData, ...
                            {'DATE-OBS','NEPOCH','MAXEFWHM','MAXNEPOC','REFGRID'}, ...
                            {char(DateObs), Nepoch, MaxEpochFWHMKey, MaxNepochKey, RefGridName}, ...
                            'Comment',{'UTC of MIDJD','Number of stacked epochs','Epoch FWHM limit (0 - none)', ...
                                       'Max. number of epochs (0 - none)','Reference grid'});
                        % the grid identifiers, instead of those inherited from the input images (issue #1045),
                        % and the HEALPix IDs of the grid centre (issue #1499)
                        for Key = ["REFID","OBJECT","FIELDID","UPIX_PAR","UPIX_LOW","UPIX_HIG"]
                            if ~SkyPointMode && any(strcmp(RefGrid.Properties.VariableNames, Key))
                                Val = RefGrid.(Key)(Iref);
                                if Key ~= "REFID"
                                    Val = char(string(Val));   % FIELDID a string, as in the proc images; UPIX a string, as written by addAirMass
                                end
                                RefImage.HeaderData = replaceVal(RefImage.HeaderData, char(Key), {Val});
                            end
                        end
                        if UseBest
                            RefImage.HeaderData = replaceVal(RefImage.HeaderData, 'COADDOP', 'best');
                        end
                        % the image size: the FITS writer adds NAXIS1/NAXIS2 only to the file, while
                        % the DB row is written from the header in memory (issue #1498)
                        RefImage.HeaderData = replaceVal(RefImage.HeaderData, {'NAXIS1','NAXIS2'}, ...
                            {size(RefImage.Image,2), size(RefImage.Image,1)});
                        RefImage = pipeline.last.reference.generateRefImageID(RefImage);   % REFID + build time (issue #1555)
                
                        % 6. save the new reference image and its catalog, mask, and PSF to the disk
                        if Args.Write2Disk
                            AF = AstroFileName;
                            AF.ProjName = "LAST.01.00.00";
                            AF.FieldID  = Tag;
                            AF.JD       = JD;
                            AF.julday2time;
                            AF.Counter  = 0;
                            AF.CCDID    = 1;
                            AF.CropID   = 0;
                            AF.Level    = "ref";

                            % several methods: one subdirectory per method
                            OutputDir = Args.OutputDir;
                            if Nmethod > 1
                                OutputDir = fullfile(Args.OutputDir, char(StackMethods(Imeth)));
                            end

                            % no SUBDIR from the file time: a reference has no visit folder;
                            % the PSF file header holds PSF_NST (issue #1499); the Image is
                            % written last, so that FILENAME of the header in memory, from which
                            % the Write2DB row is made, is that of the Image, as for a reference
                            % read from disk (discussion #1500)
                            imProc.io.saveProductImage(RefImage, AF, 'Path',OutputDir, ...
                                'OutProduct',["Mask","PSF","Cat","Image"], ...
                                'WriteHeader',[false, true, true, true], ...
                                'AddSubDir',false, ...
                                'OverWrite',true,'SanifyPath',true);
                        end
                
                        % 7. write the image metadata to the reference image table of the DB (use Args.OutputRefTable)
                        %    write the reference image catalog to the reference image catalog table of the DB
                        if Args.Write2DB 
                            if SkyPointMode
                                GridArgs = {'RefTable',[], 'RefTableName',''};   % not a grid position
                            else
                                GridArgs = {'RefTable',RefGrid};
                            end
                            try
                                pipeline.last.insertDB.insertRefImages2DB(RefImage, 'RefSet',Args.RefSet, 'Spec',RefSpec, ...
                                    'TableName',Args.OutputRefTable, 'DbName',Args.DbName, 'DB',DBW, GridArgs{:});
                            catch ME
                                error('buildRefImages:Write2DB', 'Iref = %d: DB ingestion failed: %s', Iref, ME.message);
                            end
                        end
            
                        if Args.Verbose > 0
                            fprintf('Finished building a reference image for field %d (%s): %d epochs stacked in %.1f s\n',...
                                Iref, FieldMethods(Imeth), RefImage.HeaderData.Key.NCOADD,toc(tstart));
                        end
                        RefOut(Imeth) = RefImage;
                    end % for Imeth = 1:Nmethod
                    RefImage = RefOut;
                end % if isempty(StackImages)
            end % for the particular reference grid position we have some coadds to build on        
        catch ME
            if Args.StopOnError || any(strcmp(ME.identifier, {'buildRefImages:Write2DB','buildRefImages:TooFewEpochs'}))
                rethrow(ME)
            end
            Info(K).RefMode      = "failed";
            Info(K).ErrorId      = string(ME.identifier);
            Info(K).ErrorMessage = string(ME.message) + errWhere(ME);
            RefImage = AstroImage;   % empty
            fprintf('Field %s: failed - %s\n', Tag, Info(K).ErrorMessage);   % printed regardless of Verbose
        end
        Result(K,1:Nmethod) = RefImage;   % a skipped field: the empty AstroImage in every column
    end % for Iref = RefID / reference image grid

end

function Result = harmonicMean(Val)
    % Harmonic mean of the finite positive values (NaN if there are none)
    % Input  : - An array of values, e.g., the gains of the crops of an epoch.
    % Output : - The harmonic mean, 1/mean(1/Val).
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % Example: G = harmonicMean([20 20 12])
    Val    = double(Val(isfinite(Val) & Val > 0));
    Result = 1./mean(1./Val);   % NaN for an empty Val
end

function [Info, RefImage] = skipFewEpochs(Info, Tag, Nepoch, MinEpoch, Action, Stage)
    % skip a reference field with fewer than MinEpoch epochs (issue #1404)
    % Input  : - Info structure of the field.
    %          - field tag (string).
    %          - number of epochs found / qualified.
    %          - minimum number of epochs.
    %          - 'best' or 'skip' (message + empty AstroImage), or 'error' (throw buildRefImages:TooFewEpochs).
    %          - stage text for the message, e.g., 'found in the DB' or 'qualified'.
    % Output : - updated Info structure of the field (RefMode "skipped", Nepoch).
    %          - an empty AstroImage.
    % Author : Dana Kovaleva (Oct 2026)
    % Example: [Info(K), RefImage] = skipFewEpochs(Info(K), "213787", 3, 8, 'skip', 'qualified');
    Msg = sprintf('Field %s: %d epoch(s) %s, fewer than MinEpoch=%d - reference not built', ...
                  Tag, Nepoch, Stage, MinEpoch);
    if strcmpi(Action, 'error')
        error('buildRefImages:TooFewEpochs', '%s', Msg);
    end
    fprintf('%s\n', Msg);   % printed regardless of Verbose
    Info.RefMode = "skipped";
    Info.Nepoch  = Nepoch;
    RefImage = AstroImage;   % empty
end

function Where = errWhere(ME)
    % ' (in <function> at line <n>)' of the first stack frame of an error, '' if there is none
    % Input  : - MException.
    % Output : - text to append to the error message.
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % Example: Msg = string(ME.message) + errWhere(ME);
    Where = "";
    if ~isempty(ME.stack)
        Where = sprintf(" (in %s at line %d)", ME.stack(1).name, ME.stack(1).line);
    end
end

function Config = getRefConfig
    % The defaults that depend on the site: DB server, input paths, output directory (issue #1560)
    %   Read from config/LAST.Reference.yml; a missing (or empty) setting keeps the value given here.
    % Input  : null
    % Output : - A structure with the fields DbHost, DbPort, OutputDir, BasePath_v0, BasePath_v1.
    % Author : A.M. Krassilchtchikov (Dec 2026)
    % Example: Config = getRefConfig;
    Config = struct('DbHost','10.150.28.18', 'DbPort',9000, 'OutputDir','~/NewRef/', ...
        'BasePath_v0',{{'/mnt/euclid/last/data','/euclid/last/data'}}, ...
        'BasePath_v1',{{'/bigdata3/projects/last/data','/bigdata2/projects/last/data','/bigdata/projects/last/data'}});

    Data = Configuration.getSingleton().Data;
    if isfield(Data, 'LAST') && isfield(Data.LAST, 'Reference')
        for Key = string(fieldnames(Config)).'
            if isfield(Data.LAST.Reference, Key) && ~isempty(Data.LAST.Reference.(Key))
                Config.(Key) = Data.LAST.Reference.(Key);
            end
        end
    end
end
