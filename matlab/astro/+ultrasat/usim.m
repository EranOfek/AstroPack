function [usimImage, AP, ImageSrcNoiseADU, ImageADUElectrons] =  usim ( Args ) 
    % Make a simulated ULTRASAT image from a source catalog
    % Package: ultrasat
    % Description: Make a simulated ULTRASAT image from a source catalog
    % Input: -    
    %       * ...,key,val,... 
    %       'Cat'       - a catalog of simulated sources or the number of sources to generate randomly.
    %                     An empty catalog (0, zeros(0,2), [] or an empty AstroCatalog) makes
    %                     an image with no sources: the background and noise only (dark and flat frames)
    %       'SkyCat'    - the flag determines whether the input coordinates are RA, Dec
    %       'PlaneRotation - [deg] rotation of the plane w.r.t. the north celestial pole
    %       'Mag'       - a vector of source magnitudes or 1 magnitude for all the sources
    %       'Ebv'       - a vector of E(B-V) for each of the sources or 1 value for the whole observed field 
    %       'ExtLaw'    - the extinction law used to redden the point and extended sources,
    %                     as 'Model' of astro.extinction.extinction: 'CCM89' (default) or 'F99'
    %       'Rv'        - R_V of the extinction law. Default is 3.08. The F99 law is coded
    %                     for R_V = 3.1 only, so 'F99' needs 'Rv',3.1
    %       'FiltFam'   - the filter family for which the source magnitudes are defined;
    %                     one family for all the sources, or one per source. 'ULTRASAT'
    %                     (any case) may not be mixed with other families in one call
    %       'Filt'      - the filter[s] for which the source magnitudes are defined.
    %                     Ignored for the 'ULTRASAT' family: the magnitude of a source is
    %                     always defined in the filter of the radial zone where it lies
    %       'CalculateULTRASATMag' - if the input magnitudes are not of the ULTRASAT filters, calculate the ULTRASAT magnitudes at output 
    %       'CalculateCrudeSNR' - estimate SNR for the input sources
    %       'SNRMethod' - how CrudeSNR is computed: 'aperture' (default), 'optimal',
    %                     'shot' or 'legacy'. See the Args.SNRMethod comment below.
    %       'MeasurePSF' - if true, measure the width of every point source's final
    %                     (rotated, jittered) PSF and attach a table of them to the output
    %                     as usimImage.UserData.PSFWidths. Default is false.
    %       'SNROnly'   - if true, return right after CrudeSNR is computed, skipping the
    %                     noise/ADU pipeline and file writing (usimImage.Image is [])
    %       'SpecType'  - model of the input spectra ('BB','PL','Pickles') or 'tab'
    %       'Spec'      - parameters of the input spectra (temperature, spectral index) or a table of spectral intensities
    %       'Exposure'  - image exposure
    %       'Tile'      - name of the ULTRASAT tile ('A','B','C','D')
    %       'ImRes'     - image resolution in 1/pix units (allowed values: 1, 2, 5, 10, 47.5)
    %       'RotAng'    - tile rotation angle[s] relative to the axis of the raw PSF database:
    %                     one angle for all the sources, or one per source (per object in
    %                     the extended-object mode), as a row or a column
    %       'Jitter'    - include the PSF blurring due to the S/C jitter. Default is false.
    %       'JitterPar' - [SigmaX0 SigmaY0 Rotation] jitter amplitudes [arcsec] for a 300 s
    %                     exposure; the blur scales as sqrt(Exposure(2)/300), and the
    %                     rotation term grows with the distance from the telescope axis
    %                     (the inner corner of the tile). Default is [2 2 10].
    %       'PSFCenter' - which point of a source's final PSF (rotated, jitter-blurred) lands on
    %                     its catalog position: 'none' (default), the stamp's geometric center,
    %                     as before Nov 2026 (the light center then misses the catalog position
    %                     by up to ~2 pix at the field edge, issue #1477); 'centroid', the first
    %                     moment of the stamp; 'core', the first moment within a Gaussian window
    %                     of sigma PSFCenterWindow (imUtil.psf.stampCenter). Beyond ~7 deg from
    %                     the axis the first moment is pulled by the wings, so 'centroid' puts
    %                     the core up to ~1.4 pix off the catalog position. The stamps are not
    %                     changed: each source is injected at its position minus the offset of
    %                     its PSF's center, which the output catalog keeps as PSF_DX, PSF_DY [pix].
    %       'PSFCenterWindow' - sigma of the 'core' window [pix]. Default is 1.5.
    %       'PSFUncertainLevel' - a source gets PSF_FLAG when more than this share of its counts
    %                     comes from uncertain lab PSFs (see the Output). Default is 0.01.
    %       'RA0'       - the RA,  deg of the camera aimpoint 
    %       'Dec0'      - the Dec, deg of the camera aimpoint 
    %       'WCSFile'   - if not empty, the image WCS is read from this file
    %       'ArraySizeLimit' - the maximal array size, machine-dependent, determines the method in specWeight
    %       'MaxNumSrc'      - the maximal size of a source chunk to be worked over at a time
    %       'MaxPSFNum'      - the maximal number of recorded PSFs
    %       'Verbosity'      - 0: silent (default); 1: report the progress and timing on screen
    %       'NoisePoisson'   - add random noise (1/0): the photon/dark-current shot noise and the
    %                          read-out + cross-talk noise. With 0 the image holds the expected
    %                          counts. The Var layer holds the expected variance either way.
    %                          Default is true.
    %       'NoiseZody'      - include zodiacal light in the background (1/0). Default is true.
    %       'NoiseCher'      - include Cherenkov background (1/0). Default is true.
    %       'NoiseStray'     - include stray light background (1/0). Default is true.
    %       'NoiseDark'      - include dark current background (1/0). Default is true.    
    %       'NoiseCross'     - include the cross-talk noise (1/0). Default is true.
    %       'Zodi'           - zodiacal light: a rate [e-/pix/s], or 'model' to compute it for
    %                          the pointing and DateObs with ultrasat.zodiac_bck: the zodiacal
    %                          spectrum at the tile centre folded with the throughput averaged
    %                          over the tile area (one value for the whole tile).
    %                          Default is 0.09 (= 27 e-/pix in 300 s, an estimate by YS).
    %       'Cherenkov'      - Cherenkov background rate [e-/pix/s]. Default is 0.05 (= 15 in 300 s).
    %       'Stray'          - stray light rate [e-/pix/s]. Default is 0.04 (= 12 in 300 s).
    %       'DarkCurrent'    - dark current rate [e-/pix/s], added to the background: a scalar, or
    %                          a 4738 x 4738 map in the image orientation (rows = Y), e.g. the
    %                          .Dark of ultrasat.detectorModel. Default is 0.04.
    %       'ReadNoise'      - read-out noise [e-/pix] in one frame, added as zero-mean
    %                          Gaussian noise in each frame: a scalar, or a 4738 x 4738 map in the
    %                          image orientation. Default is sqrt(6) (a variance of 6 e-^2, an
    %                          estimate by YS). With a map, the header keywords DARKRATE and
    %                          RDNOISE give the mean rate and the rms read-out noise of the map.
    %       'CrossTalk'      - cross-talk noise variance [e-^2/pix] in one frame, added as
    %                          zero-mean Gaussian noise; it does not change the mean level.
    %                          Default is 2 (an estimate by YS).
    %       'PoissonThreshold' - expected count [e-/pix] above which the noise of a pixel is drawn
    %                          from the Gaussian approximation instead of the Poisson distribution.
    %                          Default is 100.
    %       'LowCountNonLin' - the low-count detector non-linearity (charge trapping): 'none' or a
    %                          function handle S = f(S, Par) acting on the charge [e-/pix] in one
    %                          frame, e.g. @ultrasat.lowCountNonLin. It is applied to the noisy
    %                          image (after the cosmic rays, before the full-well cut and the ADU
    %                          conversion), not to the Var layer. Default is 'none'.
    %       'LowCountNonLinPar' - the parameters Par passed to LowCountNonLin. Default is [].
    %       'DateObs'        - the observation start time, 'yyyy-mm-ddTHH:MM:SS' (UTC), used for
    %                          the header and for Zodi = 'model'. Default is '2026-07-01T00:00:00'.
    %       'Seed'           - if not empty, the random number generator is seeded with this
    %                          value for the run (and restored afterwards), so the run can be
    %                          repeated exactly. Default is [].
    %       'Inj'            - source injection method (technical): 'direct' or 'stampcube'.
    %                          See the Args.Inj comment in the arguments block below for the measured
    %                          speed/accuracy trade-off between 'direct' (default) and 'stampcube'.
    %       'OutType'        - 'all' or 'FITS': return the AstroImage and write the FITS image(s),
    %                          the source catalog and the region file(s);
    %                          'AstroImage' or 'none': return the AstroImage only. Default is 'all'.
    %       'ADUOutput'      - the ADU image(s) written for a single-exposure run (Exposure(1) = 1):
    %                          'production' - each pixel read with the gain chosen by the threshold:
    %                                        the ADU values without the gain bit, and an 8-bit 0/1 map of
    %                                        the gain used, 1 = low gain. Both are in _ADU.fits, the map as
    %                                        the extension CHANNEL, as written by the camera software
    %                                        (for ADUFormat = 'decimal': two files, _ADU.fits and _GAIN.fits);
    %                          'threshold' - the same, as one image of 14-bit words (_ADU.fits), with the
    %                                        gain flag in the lowest bit, as sent by the camera
    %                                        (for ADUFormat = 'decimal': in the top bit);
    %                          'raw'       - two full ADU images, all pixels read with the high gain
    %                                        (_ADU_HI.fits) and all with the low gain (_ADU_LO.fits), each
    %                                        with its CHANNEL extension (for 'decimal': without it, and the
    %                                        low-gain image has the gain flag in the top bit).
    %                          Default is 'production'.
    %       'ADUFormat'      - how the ADU values are written (see ultrasat.counts2ADU, and ultrasat.ADU2e
    %                          to convert them back; the header keyword ADUFMT):
    %                          'camera'  - 13 bits of the 14-bit value of the camera, in steps of 2 ADU;
    %                          'decimal' - the older format of ultrasat.e2ADU, 3 decimal digits and an
    %                                      exponent. The images made before Dec 2026 are repeated with
    %                                      'ADUFormat','decimal', 'ADUOutput','threshold'.
    %                          Default is 'camera'.
    %       'GainThresh'     - [ADU] the threshold of the camera: a pixel with a high-gain value (with its
    %                          bias) of GainThresh or more is read with the low gain. Written as GTHRESH.
    %                          Default is 14000 (about 11,500 e-). Not used for ADUFormat = 'decimal',
    %                          where the low gain is used above 16,000 e- (GTHRESH is then in e-).
    %       'ADUElectrons'   - if true, the ADU image is also converted back to electrons (ultrasat.ADU2e,
    %                          with the gains of this run) and saved as a separate image,
    %                          <image name>_ADU_E.fits: the electron image one gets from the camera.
    %                          Unlike the image of the main output file, it has the steps of the ADU
    %                          values (2 ADU = 1.7 e- in the high and 27 e- in the low gain) and the
    %                          read noise of the low gain (about 27 e-), and the bias is NOT subtracted:
    %                          it is BIASHI/GAINHI (by default 336 e-) in the high gain pixels and
    %                          BIASLO/GAINLO (5,578 e-) in the low gain ones, by the header keywords.
    %                          For ADUOutput = 'raw' there are two images, _ADU_HI_E.fits
    %                          and _ADU_LO_E.fits. The header has FROMADU = 1.
    %                          Only for a single exposure (Exposure(1) = 1), an error otherwise.
    %                          Default is false.
    %       'SaveImage'      - if false, the image in electrons made before the conversion to ADU
    %                          (<OutName>_tile<Tile>.fits) is not written; the other files are, and the
    %                          image is still returned in the output AstroImage. Default is true.
    %       'SaveCatalog'    - if true, write the source catalog of the image, <image name>_Catalog.fits
    %                          (ultrasat.writeSimCatalog), a FITS file with two tables; read them with
    %                          FITS.readTable1(File) and FITS.readTable1(File,'HDUnum',3):
    %                          SOURCES - a row per source: the row of the input list, the position, the
    %                             field radius, the input magnitude and its filter, E(B-V), the
    %                             spectrum, the ULTRASAT magnitude, the count rate, the number of
    %                             electrons in the image, the share of the PSF on the tile, the
    %                             background at the source, the S/N and the PSF columns;
    %                          BACKGROUND - a row per background and noise component (COMP1... in the
    %                             header): the input rate and the electrons per pixel in the image.
    %                          The electrons are the expected numbers for the whole exposure, with the
    %                          flat field and the vignetting, before the noise, the saturation cut and
    %                          LowCountNonLin. The header of the image is in the first HDU. With
    %                          SaveSrcImage it is written for any OutType. Default is true.
    %       'SaveTextCat'    - if true, write also the short text catalog <image name>_InCat.txt: X, Y,
    %                          counts/s, input and ULTRASAT magnitudes, S/N, RA, Dec (until Dec 2026 it
    %                          was always written). Default is false.
    %       'Bias'           - the bias level added to the ADU image(s) after the e-/ADU conversion:
    %                          [high low] [ADU], or a 1x2 cell {High, Low} of scalars or 4738 x 4738
    %                          maps in the image orientation (rows = Y); [0 0] for none. [] (default)
    %                          takes the default of ultrasat.counts2ADU, 398.75 / 412.80 ADU, measured
    %                          on the DESY laboratory devices at 223 K.
    %       'ReadNoiseADU'   - [high low] read noise [ADU] that the camera adds after the gain. Each ADU
    %                          image gets only the part that the read-out and cross-talk noise of the
    %                          image in electrons does not already give (see ultrasat.counts2ADU);
    %                          [0 0] for none, and none when NoisePoisson is false. [] (default) takes
    %                          the default of ultrasat.counts2ADU, 1.93 / 1.99 ADU, measured at 223 K.
    %                          The ADU headers carry BIASHI/BIASLO, RDNADUHI/RDNADULO, BIASTEMP and ADUFMT.
    %       'OutDir'         - the output directory
    %       'OutName'        - root name of the output files: <OutDir>/<OutName>_tile<Tile>.fits etc.
    %       'FileName'       - [] (default): the output names are made from OutName; or an AstroFileName
    %                          object (one file) giving the name of the image, <OutDir>/<FileName.genFile>.
    %                          Its empty fields are filled by usim: Time from DateObs, CCDID with Tile
    %                          (a given CCDID must be Tile). The ADU image(s) get the same name with
    %                          Level 'raw' (for ADUOutput = 'raw' with _HI / _LO added, for 'production'
    %                          the gain map with _GAIN added; if the image itself is Level 'raw', the ADU
    %                          names keep _ADU as with OutName). The other files keep their suffixes after
    %                          the image name without its extension: _Catalog.fits, _InCat.txt, .reg,
    %                          _SrcImage.mat, .mat (SaveMatFile). OutName is then not used.
    %       'ExtraHeader'    - an N x 3 cell {key, value, comment} (or N x 2, without comments) of
    %                          further keywords for the image header (and the ADU images), e.g. the
    %                          simulation-set keywords of ultrasat.simconfig.headerRows. A key that
    %                          usim writes itself is an error. Default is {}.
    %       'SaveMatFile'    - whether to make an output .mat file with all the modelled structures,
    %                          written to OutDir when OutType is 'FITS' or 'all'
    %       'SaveRegionsBySourceMag' - whether to write additional region files according to the input source magnitudes
    %       'FlatMatrix' - a model flat field, 4738 x 4738 in the image orientation (rows = Y).
    %                    It scales the expected photon counts (sources, zodiacal, Cherenkov and
    %                    stray light) before the noise is drawn; dark current, read-out noise,
    %                    cross-talk and cosmic rays are not flat-fielded. Default is [].
    %       'SaveSrcImage' - save the noiseless source image of this run's Cat ([e-/s], before the
    %                    exposure, flat field and vignetting are applied) with its geometry in
    %                    OutDir/<OutName>_tile<Tile>_SrcImage.mat, for a later 'AddSrcImage'.
    %                    Default is false.
    %       'AddSrcImage' - a source image saved with 'SaveSrcImage' (the .mat file name or the
    %                    loaded structure), added to the sources of this run before the exposure,
    %                    flat field, vignetting and noise: e.g. a star field rendered once, with
    %                    a few transients in Cat. Its Tile, RA0, Dec0 and PlaneRotation must be
    %                    those of this run. The output catalog lists only this run's Cat; the
    %                    header keyword ADDSRCAT names the catalog of the added source image.
    %                    Default is [].
    %       'Vignetting' -'none' or 'ELOP': the 2-D map of the obscured fraction of the aperture
    %                    (ELOP, 2022; the file ObscurationMapELOP.mat in the ULTRASAT data
    %                    directory, next to the ULTRASAT properties file), fixed to the focal
    %                    plane with its centre at the aimpoint. The sources get the map in place of
    %                    the radial obscuration curve already contained in the throughput (a 0-4%
    %                    correction); the photon background (zodiacal, Cherenkov and stray light)
    %                    is scaled by the map transmission divided by its tile mean, so that the
    %                    given background rates stay tile means (a 10-14% gradient across a tile).
    %                    Orientation: detector +X from the aimpoint along the map's row angle,
    %                    +Y along minus its column angle (as in simulate_superflat.m for tile B).
    %                    Default is 'ELOP'; 'none' gives no vignetting.
    %       'AddCRStreaks' - add cosmic-ray hits. NB: a crude placeholder model: each pixel is hit
    %                    with a probability of 1% and set to the full well; the hits are single
    %                    pixels, not streaks. Single exposures only. Default is false.
    %       'PicklesDir' - a directory containing Pickles' stellar spectra
    %       'Phoenix' - an object containing Phoenix stellar spectra
    %       --- extended object mode: standalone alternative to Cat/Mag/Spec above ---
    %       'ExtProfileType' - '', 'sersic', 'gaussian', 'flat', or 'matrix'; '' = point-source mode (default).
    %                          Setting this to a non-empty value switches usim into extended-object mode,
    %                          simulating N extended objects (N = numel(ExtRA0)) instead of a point-source
    %                          catalog. ExtProfileType and ExtSpecType are shared by all N objects in a call;
    %                          all other Ext* parameters below are per-object (length-N vectors/matrices/cell
    %                          arrays, or a scalar to broadcast the same value to every object where noted).
    %                          Objects whose center falls outside the tile FOV are dropped with a warning.
    %       'ExtProfilePar'   - N x 3: per-object Sersic [Re, n, k] or Gaussian [SigmaX, SigmaY, Rho]
    %                          parameters (one row per object), in ExtOversampling grid units
    %       'ExtProfileMatrix'- a 1 x N cell array of user-supplied 2D profile matrices, one per object,
    %                          used when ExtProfileType = 'matrix'; in the image layout: rows = Y, columns = X
    %       'ExtOversampling' - profile spatial grid oversampling, shared by all objects. Default is Args.ImRes (recommended)
    %       'ExtAxisRatio'    - b/a axis ratio; a length-N vector or a scalar to apply to all objects
    %       'ExtPA'           - [deg] position angle; a length-N vector or a scalar to apply to all objects
    %       'ExtSizeRA'       - length-N vector: object angular extent in the RA direction, [arcsec]
    %       'ExtSizeDec'      - length-N vector: object angular extent in the Dec direction, [arcsec]
    %       'ExtRA0'          - length-N vector: object center RA, [deg], or X pixel coordinate if
    %                           ExtSkyCat = false; N is taken from this argument
    %       'ExtDec0'         - length-N vector: object center Dec, [deg], or Y pixel coordinate if ExtSkyCat = false
    %       'ExtSkyCat'       - the flag determines whether ExtRA0/ExtDec0 are sky coordinates (true, default)
    %                           or pixel X, Y (false); same convention as SkyCat
    %       'ExtMag'          - length-N vector: total magnitude of each object
    %       'ExtEbv'          - E(B-V); a length-N vector or a scalar to apply to all objects
    %       'ExtSpec'         - N x npar (or, for ExtSpecType = 'tab', Nwave x N / Nwave x (N+1)): per-object
    %                          spectral parameters, same conventions as 'Spec'
    %       'ExtSpecType'     - the spectral model shared by all objects, same conventions as 'SpecType'
    %       'ExtFiltFam'      - filter family for ExtMag, shared by all objects
    %       'ExtFilt'         - filter for ExtMag, shared by all objects
    % Output : - an AstroImage object with filled Catalog property
    %            (also a FITS image file output + ds9 region files, RAW file output)           
    %            Sources are kept if their centre lies on the tile, 0.5 <= X,Y < 4738.5.
    %            Sources beyond the 10 deg radius of the throughput/PSF tables (the far
    %            corner of the tile reaches 10.13 deg) get the 10 deg throughput and PSF.
    %            Stars outside the Phoenix grid get the spectrum at the nearest grid edge, and
    %            stars where the grid has no models (hot, high-gravity stars) keep their Teff and
    %            get the highest log(g) with models at that Teff, both with a warning;
    %            sources whose flux is not finite (no valid spectrum) are dropped, with a warning.
    %            Uncertain PSFs (issue #1486): ELOP's lab PSFs wider than their 1024-sample box
    %            were folded back into it; the PSF DB uses de-folded stamps instead, but beyond
    %            ~7.9 deg, in the red, the light outside the box is not fixed by ELOP's files.
    %            With a PSF DB that holds a Status map, the catalog column PSF_UNC is the share
    %            of the source's counts that comes from such PSFs (or from folded PSFs kept as
    %            delivered), and PSF_FLAG is 1 (uncertain), 2 (folded) or 3 (both) where that
    %            share is above PSFUncertainLevel, 0 otherwise; the header has PSFLIB, PSFSTAT,
    %            PSFNUNC, PSFFUNC, PSFRUNC and a COMMENT line. Without a Status map, PSF_UNC = NaN.
    %          - an AstroPSF holding the PSF stamp of every source (also attached to the image
    %            as usimImage.PSFData): DataPSF is [Ny Nx NumSrc] in the image orientation, at
    %            1/ImRes of a pixel (Scale = ImRes), with the source number (the row of CatData)
    %            as the dimension 'Source'; the stamp of source k is
    %            AP.getPSF('PsfArgs',{'Source',k}). [] if NumSrc >= MaxPSFNum
    %          - an ADU image (int16 array in the image orientation); [] if Exposure(1) > 1.
    %            For 'ADUOutput' = 'production' (default) a 2-plane cube [ADU GainMap], for 'raw' [HI LO],
    %            for 'threshold' one image
    %          - the ADU image converted back to electrons (single, in the image orientation; the bias
    %            is not subtracted), for
    %            'ADUElectrons' = true; a 2-plane cube [HI LO] for 'ADUOutput' = 'raw'; [] otherwise
    % Tested : Matlab R2020b
    % Author : A.M. Krassilchtchikov (2023, 2026)
    % Example: Sim = ultrasat.usim('Cat',1000)
    % (simulate 1000 sources at random positions with the default spectrum and magnitude)
    %
    % Example: Sim = ultrasat.usim('ExtProfileType','sersic','ExtProfilePar',[70 4 1], ...
    %              'ExtAxisRatio',1,'ExtSizeRA',370,'ExtSizeDec',370,'ExtOversampling',1, ...
    %              'ExtRA0',221.787891,'ExtDec0',56.361518,'ExtMag',13, ...
    %              'ExtSpecType','BB','ExtSpec',10000,'Tile','B','Exposure',[1 300])
    % (simulate a single extended Sersic-profile object with a 10000 K blackbody spectrum)
    %
    % Example: Sim = ultrasat.usim('ExtProfileType','sersic', ...
    %              'ExtProfilePar',[40 4 1; 12 2 1; 60 4 1], ...
    %              'ExtSizeRA',[200 60 400],'ExtSizeDec',[200 60 250],'ExtOversampling',1, ...
    %              'ExtRA0',[221.60 221.75 221.99],'ExtDec0',[56.30 56.40 56.45], ...
    %              'ExtMag',[12 15 13],'ExtSpecType','BB','ExtSpec',[8000;6000;12000], ...
    %              'Tile','B','Exposure',[1 300])
    % (simulate 3 extended Sersic-profile objects of different sizes, positions,
    %  magnitudes, and blackbody temperatures, in a single call)
    %
    % Example: Sim = ultrasat.usim('Cat',[2369 2369],'SkyCat',false,'Mag',12)
    % (simulate a single bright point-like source on-axis, at the tile's central pixel)
    %
    arguments
        Args.Cat             =  10;          % if a number (N), generate N random fake sources
                                             % if a 2D table, use X, Y from this table
                                             % if an AstroCatalog object, use source coordinates from this object
        Args.SkyCat logical  = false;        % the flag determines whether the input coordinates are RA, Dec or in X, Y
        Args.PlaneRotation   =   0;          % [deg] rotation of the detector plane w.r.t. the north celestial pole
                                             
        Args.Mag             =  20;          % apparent magnitudes of the input sources: 
                                             % one magnitude for all the objects or a vector of magnitudes                                              
        Args.Ebv             =   0;          % E(B-V) of the input sources: of the observed field 
                                             % one value for the whole field or a vector of individual values
                                             % if E(B-V) > 0 the input magnitudes are treated as dereddened !!
        Args.ExtLaw          = 'CCM89';      % extinction law, as 'Model' of astro.extinction.extinction: 'CCM89' or 'F99'
        Args.Rv              = 3.08;         % R_V of the extinction law
        Args.FiltFam         = {'ULTRASAT'}; % one filter family for all the source magnitudes or an array of families
                                             
        Args.Filt            = {''};         % one filter for all the source magnitudes or an array of filters
        
        Args.CalculateULTRASATMag logical = true; % if the input magnitudes are not of the ULTRASAT filters, 
                                             % calculate the ULTRASAT magnitudes at output  
        Args.CalculateCrudeSNR logical = true; % estimate SNR for the input sources
        Args.SNRMethod        = 'aperture';  % how the CrudeSNR column is computed. The image this
                                             % simulator produces has a per-pixel variance of
                                             % (source counts + BackVar) -- see the poissrnd/normrnd
                                             % call further below -- so the matched estimator for an
                                             % aperture A is  sum_A S / sqrt( sum_A S + N_A*BackVar ).
                                             % 'aperture' : that expression, evaluated exactly on the
                                             %              source's own stamp resampled to the
                                             %              detector grid, maximised over the aperture
                                             %              radius. Default: it is the only variant
                                             %              that predicts what aperture photometry on
                                             %              the output image actually returns.
                                             % 'optimal'  : matched filter, sqrt(sum S^2/(S+BackVar)).
                                             %              The theoretical ceiling (PSF fitting);
                                             %              reads ~10-15% above aperture photometry.
                                             % 'shot'     : the legacy expression with the missing
                                             %              source-shot-noise term restored, i.e.
                                             %              S/sqrt(S + pi*R50^2*BackVar). Keeps the
                                             %              legacy PSFeff = 0.8 numerator.
                                             % 'legacy'   : the historical background-limited formula,
                                             %              0.8*F*T/sqrt(pi*R50^2*BackVar). It omits
                                             %              the source's own shot noise and so reads
                                             %              far too high for bright compact sources
                                             %              (~8x for a 60 counts/s star in 300 s).
                                             %              Kept because it is exactly linear in flux,
                                             %              which callers that invert it rely on.
        Args.MeasurePSF       logical = false; % diagnostics: measure every point source's final
                                             % (rotated, jittered) PSF -- the 50% encircled-flux
                                             % radius and a pseudo-FWHM -- and attach them to the
                                             % output as usimImage.UserData.PSFWidths, a table with
                                             % columns X, Y, FieldRadiusDeg, R50arcsec, FWHMarcsec,
                                             % plus a one-line summary on screen. Point sources
                                             % only (ignored, with a warning, for extended objects)
        Args.SNROnly          logical = false; % if true, return as soon as CrudeSNR (and the rest of the
                                             % output catalog) is computed, skipping the noise/ADU pipeline
                                             % and file writing entirely (usimImage.Image is [] in this case).
                                             % A cheap way to get CrudeSNR at a given input magnitude, e.g. to
                                             % solve for the magnitude needed for a target SNR, without paying
                                             % for noise generation (often the dominant cost, see the
                                             % NoisePoisson/PoissonThreshold branch below)

        Args.SpecType        = {'BB'};       % parameters of the source spectra: 
                                             % either an array of AstroSpec objects
                                             % or an array of model spectra parameters: 
                                             % {'BB'} 3500 [Temperature (K)] -- blackbody
                                             % {'PL'} 2.   [Alpha -- power-law F ~ lambda^alpha]
                                             % {'Pickles'} [6e3 4.6] -- table of Teff [K] and log(g)  
                                             % {'Phoenix'} [6e3 4.6] -- table of Teff [K] and log(g)  
                                             % {'Tab'} table: NumSrc spectra, each spectral flux in a column
                                             % NB: the input spectral flux should be
                                             % in [erg cm(-2) s(-1) A(-1)] as seen near Earth (absorbed)!
        Args.Spec            = 5800;
                                             
        Args.Exposure        = [3 300];      % number and duration of exosures [s]; 1 x 300 s is the standard ULTRASAT exposure
        
        Args.Tile            = 'B';          % the tile name: 'A' and 'B' are the upper tiles, 'D' and 'C' are the lower tiles
        
        Args.ImRes           = 5;            % the internal image resolution: 5 is 1/5 of the ULTRASAT pixel
                                             % possible values: 1, 2, 5, 10, 47.5
                                             
        Args.Jitter          = false;        % include the effect of S/C jitter 
        Args.JitterPar       = [2 2 10];     % [SigmaX0 SigmaY0 Rotation] [arcsec] for a 300 s exposure

        Args.PSFCenter       = 'none';       % the point of the final PSF on the catalog position: 'centroid', 'core' or 'none'
        Args.PSFCenterWindow = 1.5;          % sigma of the 'core' window [pix]
        Args.PSFUncertainLevel = 0.01;       % PSF_FLAG: the share of a source's counts from uncertain lab PSFs (issue #1486)
                                             
        Args.RotAng          = 0;            % the PSF rotation angle relative to the axis of the raw PSF database (deg)
                                             % may be a vector with individual angle for each of the sources
                                            
        Args.RA0             = 214.99;       % the default position of the [0 0] pixel (~ telescope FOV center)
        Args.Dec0            = 52.78;        % is a certain point in the GALEX GROTH_00 field
        Args.WCSFile         = {''};         % if not empty, the image WCS is read from this file
                                             
        Args.ArraySizeLimit  = 8;            % [Gb] the limit determines the method employed in inUtil.psf.specWeight
        Args.MaxNumSrc       = 10000;        % the maximal size of a source chunk to be worked over at a time
        
        Args.Verbosity       = 0;            % 0: silent; 1: report the progress
        Args.MaxPSFNum       = 10000;        % if the number of input sources is above this value, 
                                             % do not record individual PSF and do not attach them to the output AstroImage 
        Args.NoisePoisson   logical = true;  % random noise: shot noise + read-out/cross-talk noise

        % individual on/off toggles for each background component (see the BackPhot/BackDark/
        % VarRead assignments below); e.g. for a lab test with no sky/space background, set
        % NoiseZody/NoiseCher/NoiseStray to false
        Args.NoiseZody      logical = true;    % zodiacal light
        Args.NoiseCher      logical = true;    % Cherenkov background
        Args.NoiseStray     logical = true;    % stray light
        Args.NoiseDark      logical = true;    % dark current
        Args.NoiseCross     logical = true;    % cross-talk noise

        % background rates [e-/pix/s]; the defaults are the 300 s estimates by YS divided by 300
        Args.Zodi            = 0.09;         % zodiacal light: a rate, or 'model' (ultrasat.zodiac_bck)
        Args.Cherenkov       = 0.05;         % Cherenkov background
        Args.Stray           = 0.04;         % stray light
        Args.DarkCurrent     = 0.04;         % dark current: a scalar or a 4738 x 4738 map (rows = Y)

        % zero-mean noise terms of one frame (they add to the variance, not to the mean level)
        Args.ReadNoise       = sqrt(6);      % [e-/pix] read-out noise: a scalar or a 4738 x 4738 map (rows = Y)
        Args.CrossTalk       = 2;            % [e-^2/pix] cross-talk noise variance

        Args.PoissonThreshold = 100;         % [e-/pix] expected count above which the noise of a pixel is
                                             % drawn from the Gaussian approximation; see drawCounts below

        Args.LowCountNonLin    = 'none';     % 'none' or a function handle S = f(S, Par) [e-/pix/frame]
        Args.LowCountNonLinPar = [];         % the parameters Par of LowCountNonLin

        Args.DateObs         = '2026-07-01T00:00:00'; % observation start (UTC), 'yyyy-mm-ddTHH:MM:SS'
        Args.Seed            = [];           % if not empty, seed the random number generator for this run

        Args.Inj             = 'direct';     % source injection method: 'direct' or 'stampcube'
                                             % 'stampcube' uses the same imUtil.art.createSourceCube/addSources
                                             % pipeline as the extended-object mode (per-source downsample +
                                             % Lanczos sub-pixel shift + a single vectorized embed), instead of
                                             % 'direct's whole-tile imresize up to the PSF oversampled grid and
                                             % back down.
                                             % Trade-off (measured on real ULTRASAT catalogs, ImRes=1..10,
                                             % up to 5000 sources/chunk):
                                             %  - much faster at high ImRes with moderate source counts, e.g.
                                             %    ~17x at ImRes=10/300 sources, ~6x at ImRes=5/300 sources
                                             %    chunked; also avoids 'direct's whole-tile resize memory cost,
                                             %    which grows as ImRes^2 (tens of GB at ImRes=10 and above);
                                             %  - roughly on par, or slightly slower, at low ImRes (1-2) or very
                                             %    large source counts per chunk (~5000+), where 'direct's
                                             %    resize cost is amortized and stampcube's per-source Lanczos
                                             %    step dominates instead;
                                             %  - total injected flux matches 'direct' to ~1e-7 relative in all
                                             %    tested cases (no flux leakage), but individual source flux is
                                             %    redistributed slightly differently within its PSF footprint
                                             %    (Lanczos vs. nearest-pixel sub-pixel interpolation): typically
                                             %    below 1%, up to a few percent for the worst source in a large
                                             %    (~5000) chunk or at ImRes=1.
                                             % Currently opt-in; 'direct' remains the default given the mixed
                                             % performance picture above and to preserve historical pipeline
                                             % output (simulateOmegaCen/simulateKeplerField/simulateN3/unitTest
                                             % all call usim without Inj and rely on 'direct's exact output).
        
        Args.OutType         = 'all';        % output type: 'AstroImage', 'FITS', 'all' (default)
        
        Args.ADUOutput       = 'production'; % 'production', 'threshold' or 'raw': the ADU image(s), see the help
        Args.ADUFormat       = 'camera';     % 'camera' or 'decimal': how the ADU values are written
        Args.ADUElectrons logical = false;   % save also the ADU image converted back to electrons (see the help)
        Args.SaveImage    logical = true;    % write the image in electrons (before the conversion to ADU)
        Args.SaveCatalog  logical = true;    % write the source catalog with the background table, _Catalog.fits (see the help)
        Args.SaveTextCat  logical = false;   % write also the short text catalog _InCat.txt
        Args.GainThresh      = 14000;        % [ADU] high-gain value from which the low gain is used ('camera' format)
        Args.Bias            = [];           % [high low] [ADU] or {High, Low} maps (rows = Y); [] = ultrasat.counts2ADU default
        Args.ReadNoiseADU    = [];           % [high low] [ADU] read noise after the gain; [] = ultrasat.counts2ADU default
        Args.OutDir          = '.';          % the output directory
        Args.OutName         = 'SimImage';   % root name of output files
        Args.FileName        = [];           % an AstroFileName object: the output names (see the help); [] uses OutName
        Args.ExtraHeader cell = {};          % N x 3 cell {key, value, comment} added to the image header (see the help)

        Args.SaveMatFile  logical = false;            % whether to make an output .mat file with all the modelled structures
        Args.SaveRegionsBySourceMag logical = false;  % whether to write additional region files according to the input source magnitudes
        
        
        Args.PicklesDir = '~/matlab/data/spec/PicklesStellarSpec/';
        Args.Phoenix    = '~/matlab/data/spec/Phoenix/phoenix_mtl0_rescale10.mat';
        
        Args.FlatMatrix = [];                % a model flat field, 4738 x 4738 in the image orientation (rows = Y)
        Args.SaveSrcImage logical = false;   % save the noiseless source image for a later AddSrcImage (see the help)
        Args.AddSrcImage = [];               % a saved source image (.mat file or structure) to add (see the help)
        Args.Vignetting = 'ELOP';            % 'ELOP' or 'none': the 2-D obscuration map (see the help)

        Args.AddCRStreaks logical = false;   % add cosmic-ray hits (a crude placeholder model, see the help)

        % extended object mode: a standalone alternative to the point-source Cat/Mag/Spec
        % inputs above; active whenever ExtProfileType is non-empty. Simulates N objects,
        % N = numel(ExtRA0). ExtProfileType/ExtSpecType/ExtOversampling/ExtFiltFam/ExtFilt
        % are shared by all N objects; the rest are per-object (length-N, or a scalar to
        % broadcast where noted below).
        Args.ExtProfileType   = '';          % '', 'sersic', 'gaussian', 'flat', or 'matrix'; '' = point-source mode (default)
        Args.ExtProfilePar    = [2 4 1];     % N x 3: per-object Sersic [Re, n, k] or Gaussian [SigmaX, SigmaY, Rho], in ExtOversampling grid units
        Args.ExtProfileMatrix = [];          % 1 x N cell array of user-supplied 2D profiles, used when ExtProfileType = 'matrix'
        Args.ExtOversampling  = [];          % profile spatial grid oversampling, shared by all objects; default: same as Args.ImRes
        Args.ExtAxisRatio     = 1;           % b/a axis ratio, applied to the profile regardless of ExtProfileType; length-N vector or scalar (broadcast)
        Args.ExtPA            = 0;           % [deg] position angle, applied to the profile regardless of ExtProfileType; length-N vector or scalar (broadcast)
        Args.ExtSizeRA        = [];          % length-N: object angular extent in the RA direction, [arcsec]
        Args.ExtSizeDec       = [];          % length-N: object angular extent in the Dec direction, [arcsec]
        Args.ExtRA0           = [];          % length-N: object center RA, [deg], or X pixel coordinate if ExtSkyCat = false; N is taken from this argument
        Args.ExtDec0          = [];          % length-N: object center Dec, [deg], or Y pixel coordinate if ExtSkyCat = false
        Args.ExtSkyCat logical = true;       % the flag determines whether ExtRA0/ExtDec0 are sky coordinates or pixel X, Y (same convention as SkyCat)
        Args.ExtMag           = [];          % length-N: total magnitude of each object
        Args.ExtEbv           = 0;           % E(B-V); length-N vector or scalar (broadcast) (same convention as Ebv)
        Args.ExtSpec          = 5800;        % same conventions as Spec, but N x npar (one row per object)
        Args.ExtSpecType      = 'BB';        % same conventions as SpecType, shared by all N objects
        Args.ExtFiltFam       = 'ULTRASAT';  % filter family for ExtMag, shared by all objects
        Args.ExtFilt          = '';          % filter for ExtMag, shared by all objects
    end
    
    % outputs that are not produced in every mode
    AP               = [];
    ImageSrcNoiseADU = [];
    ImageADUElectrons = [];

    % the extinction law: F99 is coded for R_V = 3.1 only (astro.extinction.extinction)
    if ~any(strcmpi(Args.ExtLaw, {'CCM89','F99'}))
        error('usim: unknown ExtLaw %s, use CCM89 or F99', Args.ExtLaw);
    end
    if strcmpi(Args.ExtLaw, 'F99') && Args.Rv ~= 3.1
        error('usim: the F99 extinction law is coded for R_V = 3.1 only, Rv = %g given', Args.Rv);
    end

    % input format correction
    if ~iscell(Args.FiltFam)
                Args.FiltFam  = {Args.FiltFam};
    end
    if ~iscell(Args.Filt)
                Args.Filt     = {Args.Filt};
    end
    if ~iscell(Args.SpecType)
                Args.SpecType = {Args.SpecType};
    end
    % NB: SpecType is shared by all the point sources, just as ExtSpecType is shared by
    % all the extended objects: the per-model layouts of Spec (1 parameter per source for
    % 'BB' and 'PL', 2 for 'Pickles' and 'Phoenix', a whole column for 'Tab') can not be
    % held in one array, so a per-source mixture of models is not representable here
    if numel(Args.SpecType) > 1
        if all( strcmpi(Args.SpecType, Args.SpecType{1}) )
            Args.SpecType = Args.SpecType(1);
        else
            error('SpecType is shared by all the point sources: pass a single spectral model, exiting..');
        end
    end
    if ~iscell(Args.WCSFile)
                Args.WCSFile  = {Args.WCSFile};
    end 
    Args.RotAng = Args.RotAng(:);   % a row or a column of per-source angles
    Args.PSFCenter = validatestring(Args.PSFCenter, {'centroid', 'core', 'none'});
    if isempty(regexp(Args.DateObs, '^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}$', 'once'))
        error('DateObs must be given as ''yyyy-mm-ddTHH:MM:SS'', exiting..');
    end
    if ~isa(Args.LowCountNonLin,'function_handle') && ~strcmpi(Args.LowCountNonLin,'none')
        error('LowCountNonLin must be ''none'' or a function handle, exiting..');
    end
    if (ischar(Args.Zodi) || isstring(Args.Zodi)) && ~strcmpi(Args.Zodi,'model')
        error('Zodi must be a rate [e-/pix/s] or ''model'', exiting..');
    end
    if ~isempty(Args.FlatMatrix) && ~isequal(size(Args.FlatMatrix), [4738 4738])
        error('FlatMatrix must be 4738 x 4738 (in the image orientation, rows = Y), exiting..');
    end
    DarkIsMap = ~isscalar(Args.DarkCurrent);
    RNIsMap   = ~isscalar(Args.ReadNoise);
    if (DarkIsMap && ~isequal(size(Args.DarkCurrent), [4738 4738])) || ...
            ~all(isfinite(Args.DarkCurrent(:)) & Args.DarkCurrent(:) >= 0)
        error('DarkCurrent must be a non-negative scalar or a 4738 x 4738 map (rows = Y), exiting..');
    end
    if (RNIsMap && ~isequal(size(Args.ReadNoise), [4738 4738])) || ...
            ~all(isfinite(Args.ReadNoise(:)) & Args.ReadNoise(:) >= 0)
        error('ReadNoise must be a non-negative scalar or a 4738 x 4738 map (rows = Y), exiting..');
    end
    if ~any(strcmpi(Args.Vignetting, {'none','ELOP'}))
        error('Vignetting must be ''none'' or ''ELOP'', exiting..');
    end
    if ~any(strcmpi(Args.ADUOutput, {'threshold','raw','production'}))
        error('ADUOutput must be ''threshold'', ''raw'' or ''production'', exiting..');
    end
    if ~any(strcmpi(Args.ADUFormat, {'camera','decimal'}))
        error('ADUFormat must be ''camera'' or ''decimal'', exiting..');
    end
    if ~(isnumeric(Args.GainThresh) && isscalar(Args.GainThresh) && Args.GainThresh > 0)
        error('GainThresh must be a positive number [ADU], exiting..');
    end
    ADUCamera = strcmpi(Args.ADUFormat, 'camera');
    if Args.ADUElectrons && Args.Exposure(1) ~= 1
        error('ADUElectrons needs an ADU image, which is made only for a single exposure (Exposure(1) = 1), exiting..');
    end
    % the bias maps are given in the image orientation (rows = Y), the internal arrays are (X, Y)
    if iscell(Args.Bias)
        if numel(Args.Bias) ~= 2
            error('Bias must be [high low] or a cell {High, Low}, exiting..');
        end
        for Ig = 1:2
            if ~isscalar(Args.Bias{Ig})
                if ~isequal(size(Args.Bias{Ig}), [4738 4738])
                    error('a Bias map must be 4738 x 4738 (rows = Y), exiting..');
                end
                Args.Bias{Ig} = Args.Bias{Ig}.';
            end
        end
    elseif ~isempty(Args.Bias) && ~(isnumeric(Args.Bias) && numel(Args.Bias) == 2)
        error('Bias must be [high low] or a cell {High, Low}, exiting..');
    end
    if ~isempty(Args.ReadNoiseADU) && ~(isnumeric(Args.ReadNoiseADU) && numel(Args.ReadNoiseADU) == 2)
        error('ReadNoiseADU must be [high low], exiting..');
    end
    [OutBase, OutExt, RawBase] = outputNames(Args);
    WriteFiles = any(strcmp(Args.OutType, {'FITS','all'}));
    WriteCat   = Args.SaveCatalog && (WriteFiles || Args.SaveSrcImage) && ~Args.SNROnly;
    ExtraHeader = Args.ExtraHeader;
    if size(ExtraHeader,2) == 2
        ExtraHeader(:,3) = {''};
    end
    if ~isempty(ExtraHeader) && size(ExtraHeader,2) ~= 3
        error('ExtraHeader must be an N x 3 cell {key, value, comment} or N x 2, exiting..');
    end
    if ~isempty(Args.Seed)   % a repeatable run; the caller's generator state is restored on exit
        RngSaved   = rng;
        rng(Args.Seed);
        RngRestore = onCleanup(@() rng(RngSaved)); %#ok<NASGU>
    end
    
                        % simulation start 
                        Exposure = Args.Exposure(1) * Args.Exposure(2); 
                            
                        if Args.Verbosity > 0, cprintf('hyper','ULTRASAT simulation started\n'); end
                        if Args.Verbosity > 0, fprintf('%s%d%s%s\n','The total requested exposure is ',Exposure,...
                                ' seconds for tile ',Args.Tile); end
                        if Args.Verbosity > 0, fprintf('%s%d%s\n','The requested PSF resolution is 1/',Args.ImRes,' of the pixel size'); end
                            
                        % performance speed test
                        Tstart = tic;        % the whole run
                        T0     = tic;        % the current stage
    
    %%%%%%%%%%%%%%%%%%%%% Simulation parameters and some physical constants
    
    Tiny = 1e-30;
    
    C   = constant.c;       % the speed of light in vacuum, [cm/s]
    H   = constant.h;       % the Planck constant, [erg s]   
    
    RAD = 180./pi;          % the radian
    
    %%%%%%%%%%%%%%%%%%%% ULTRASAT PSF database parameters
               
    Nrad    = 25; 
    Rad     = linspace(0,10,Nrad);          % lab PSF grid points in radius    
            
    MinWave = 2000;  % [A] the band boundaries
    MaxWave = 11000; % [A]
    
    WavePSF = linspace(MinWave,MaxWave,91); % lab PSF grid points in wavelength
    
        
    %%%%%%%%%%%%%%%%%%%% the spectral grid used for countrate calculations

    Nwave   = 9001;                                % number of spectral bins used for countrate calculations
    Wave    = linspace(MinWave,MaxWave,Nwave);     % the wavelength grid 
    
    DeltaLambda = (MaxWave-MinWave)/(Nwave-1);     % the wavelength bin size in Angstroms 
    
    %%%%%%%%%%%%%%%%%%%% basic ULTRASAT imaging parameters

    ImageSizeX  = 4738; % tile size (pix)
    ImageSizeY  = 4738; % tile size (pix)
    
    FocalLength = 360;    % [mm] 
    PixelSizeMm = 9.5e-3; % [mm] pixel size 
    PixSizeDeg  = ( PixelSizeMm / FocalLength ) * RAD;  % [deg] pixel size  
    
    GapMm       = 2.4;  % gap width in mm
    Ngap        = ceil( GapMm / PixelSizeMm); % number of pixels in the gap
    
    DAper       = 33.;                   % [cm]    aperture diameter
    SAper       = pi * DAper ^ 2 / 4;    % [cm(2)] aperture area
    
    % coordinates of the inner core of the tile and the rotation angle of the PSF: 
    % NB: the additional rotation by -90 deg for tile "B" is required to have the PSF coma in the right position!
    % the CRPIX values are chosen so that the CRVAL coordinates are at the aimpoint of the telescope
    switch Args.Tile
        case 'A'
            X0 = ImageSizeX + 0.5; Y0 = 0.5;
            RotAngle = Args.RotAng - 90 + 90;  
            CRPIX1   = ImageSizeX+Ngap/2;
            CRPIX2   = -Ngap/2;
        case 'B'
            X0 = 0.5;              Y0 = 0.5;
            RotAngle = Args.RotAng - 90 + 0;  
            CRPIX1   = -Ngap/2;
            CRPIX2   = -Ngap/2;
        case 'C'
            X0 = 0.5;              Y0 = ImageSizeY + 0.5;
            RotAngle = Args.RotAng - 90 - 90;  
            CRPIX1   = -Ngap/2;
            CRPIX2   = ImageSizeY+Ngap/2;
        case 'D'
            X0 = ImageSizeX + 0.5; Y0 = ImageSizeY + 0.5;
            RotAngle = Args.RotAng - 90 + 180;  
            CRPIX1   = ImageSizeX+Ngap/2;
            CRPIX2   = ImageSizeY+Ngap/2;
        otherwise            
            error('Invalid tile name, exiting..');   
    end
    
    % pixel saturation and per pixel background (from YS); the e-/ADU conversion,
    % bias and ADU read noise are in ultrasat.counts2ADU
    FullWell    = 1.6e5;  % [e-] the pixel saturation limit for 1 exposure
    GainThreshE = 1.6e4;  % [e-/pix] the gain threshold of the 'decimal' ADU format
    
    %%%%%%%%%%%%%%%%%%%% load the matlab object with the ULTRASAT properties:
    I = Installer;
    UP_db = sprintf('%s%s',I.getDataDir('ULTRASAT_Properties'),'/P90_UP_test_60_ZP_Var_Cern_21.mat');  
    io.files.load1(UP_db,'UP');
    
    %%%%%%%%%%%%%%%%%%%%%  read the chosen PSF database from a .mat file

                                if Args.Verbosity > 0, fprintf('Reading PSF database.. '); end

    PSF_db = sprintf('%s%s%g%s',I.getDataDir('ULTRASAT_PSF'),'/ULTRASATlabPSF',Args.ImRes,'.mat');
    PSFdb   = io.files.load1(PSF_db);
    ReadDB  = struct2cell ( PSFdb ); % PSF data at the chosen spatial resolution
    PSFdata = ReadDB{2};
    if isfield(PSFdb, 'Status')     % [91 x 25] status of the lab PSFs (issue #1486)
        PSFStatus = PSFdb.Status;
    else
        PSFStatus = [];
    end
    clear PSFdb ReadDB

     if size(PSFdata,4) ~= Nrad 
         error('PSF array size mismatch, exiting..');
     end

                                if Args.Verbosity > 0, fprintf('done\n'); end
                                T0 = reportTime(Args.Verbosity, T0);
        
    %%%%%%%%%%%%%%%%%%%% read source coordinates from an input catalog or make a fake catalog
    
    if isempty(Args.WCSFile{1}) % make a local WCS
        
        SimWCS = AstroWCS();
        SimWCS.ProjType  = 'TAN';
        SimWCS.ProjClass = 'ZENITHAL';
        SimWCS.CooName   = {'RA'  'DEC'};
        SimWCS.CTYPE     = {'RA---TAN','DEC--TAN'};
        SimWCS.CUNIT     = {'deg', 'deg'};
        SimWCS.CD(1,1)   = PixSizeDeg;
        SimWCS.CD(2,2)   = PixSizeDeg;  
        SimWCS.CRVAL(1)  = Args.RA0;
        SimWCS.CRVAL(2)  = Args.Dec0;
        SimWCS.CRPIX(1)  = CRPIX1; 
        SimWCS.CRPIX(2)  = CRPIX2; 
        SimWCS.populate_projMeta;
        
        % rotate the image:
        Alpha_rad = Args.PlaneRotation/RAD;
        RotMatrix = [cos(Alpha_rad), -sin(Alpha_rad);
                     sin(Alpha_rad),  cos(Alpha_rad)];
        SimWCS.CD = RotMatrix * SimWCS.CD;
        
    else % or read in an appropriate ULTRASAT header and extract WCS
        SimHeader = AstroHeader(Args.WCSFile{1},1);
        SimWCS    = AstroWCS.header2wcs(SimHeader);
        SimWCS.populate_projMeta;
    end

    %%%%%%%%%%%%%%%%%%%% background levels [e-/pix over the whole exposure] and the
    %%%%%%%%%%%%%%%%%%%% zero-mean noise variance of the frames [e-^2/pix]

    if isnumeric(Args.Zodi)
        ZodiRate = Args.Zodi;
        ZodiMagV = [];
    else   % 'model': the zodiacal light for this pointing and time
        [ZodiRate, ZodiMagV] = zodiModelRate(SimWCS, Args.DateObs, ImageSizeX, ImageSizeY, X0, Y0, ...
                                             PixSizeDeg, UP, Rad, Wave, DeltaLambda, SAper, H*C);
    end
    BackPhot = ( Args.NoiseZody  * ZodiRate + Args.NoiseCher * Args.Cherenkov + ...
                 Args.NoiseStray * Args.Stray ) * Exposure;                     % photons: flat-fielded
    % the dark current and read-out noise maps are transposed to the internal (X, Y) arrays
    DarkRate = Args.DarkCurrent;
    if DarkIsMap
        DarkRate = single(DarkRate.');
    end
    ReadNoise = Args.ReadNoise;
    if RNIsMap
        ReadNoise = single(ReadNoise.');
    end
    BackDark = Args.NoiseDark * DarkRate * Exposure;                            % dark current
    VarRead  = ( ReadNoise.^2 + Args.NoiseCross * Args.CrossTalk ) * Args.Exposure(1);
    % the background variance per pixel, for CrudeSNR (the mean over the tile for maps)
    BackVar  = BackPhot + mean(BackDark,'all') + mean(VarRead,'all');

    % the vignetting factors of the sources and of the photon background (1 for 'none')
    [VigSrc, VigBkg] = vignettingMaps(Args.Vignetting, ImageSizeX, ImageSizeY, X0, Y0, ...
                                      [CRPIX1 CRPIX2], PixSizeDeg, Rad, UP.obscuration);
    if isempty(Args.FlatMatrix)
        Flat = 1;
    else
        Flat = single(Args.FlatMatrix.');   % to the internal (X, Y) arrays
    end
    if WriteCat   % the factor of the source counts in each pixel, for the catalog
        SrcWeight = VigSrc .* Flat .* ones(ImageSizeX, ImageSizeY, 'single');
    end

    PSFWidths = [];   % filled in only with Args.MeasurePSF, for point sources
    PSFShift  = [];   % [X Y] offset of each source's PSF center from its stamp center [pix] (Args.PSFCenter)

    if isempty(Args.ExtProfileType)

    if isEmptyCat(Args.Cat)         % no sources: the background and noise only (dark and flat frames)
        NumSrc = 0;
        CatX   = zeros(0,1);
        CatY   = zeros(0,1);
        RA     = zeros(0,1);
        DEC    = zeros(0,1);
                            if Args.Verbosity > 0, fprintf('An empty catalog: no sources are simulated\n'); end
    elseif isa(Args.Cat,'AstroCatalog') % read sources from an AstroCatalog object
        NumSrc        = size(Args.Cat.Catalog,1); 
        RA            = Args.Cat.Catalog(:,find(strcmp(Args.Cat.ColNames, 'RA' ))); 
        DEC           = Args.Cat.Catalog(:,find(strcmp(Args.Cat.ColNames, 'Dec'))); 
        if isempty(find(strcmp(Args.Cat.ColNames, 'X'), 1)) % no pixel coordinates in the catalog
            [CatX, CatY]  = SimWCS.sky2xy(RA,DEC);          % get them from the SimWCS
        else                                                % read pixel coordinates
            CatX      = Args.Cat.Catalog(:,find(strcmp(Args.Cat.ColNames, 'X'))); 
            CatY      = Args.Cat.Catalog(:,find(strcmp(Args.Cat.ColNames, 'Y'))); 
        end               
                            if Args.Verbosity > 0, fprintf('%d%s\n',NumSrc,' sources read from the input AstroCatalog object'); end
    elseif size(Args.Cat,2) > 1 && size(Args.Cat,3) == 1 % read source coordinates from a text table
        NumSrc = size(Args.Cat,1);
        if Args.SkyCat   % the input coordinates are sky coordinates
            RA  = Args.Cat(:,1);
            DEC = Args.Cat(:,2);
            [CatX, CatY] = SimWCS.sky2xy(RA,DEC); 
        else             % the input coordinates are pixel coordinates
            CatX   = Args.Cat(:,1);
            CatY   = Args.Cat(:,2);
            [RA, DEC] = SimWCS.xy2sky(CatX,CatY);
        end
                            if Args.Verbosity > 0, fprintf('%d%s\n',NumSrc,' sources read from the input table'); end
    elseif size(Args.Cat,2) == 1 % make a fake catalog with Args.Cat sources randomly distributed over the FOV
        NumSrc = Args.Cat;  % the number of fake sources
        CatX    = max(0.51, ImageSizeX * rand(NumSrc,1) ); 
        CatY    = max(0.51, ImageSizeY * rand(NumSrc,1) ); 
        [RA, DEC] = SimWCS.xy2sky(CatX,CatY);
                            if Args.Verbosity > 0, fprintf('%d%s\n',NumSrc,' random sources generated'); end
    else
                            error('Incorrect catalog input, exiting..');                             
    end
    
    %%% make arrays of magnitudes and filters:
    
    InMag = perSourceColumn(Args.Mag, NumSrc, 'Mag');
    InEbv = perSourceColumn(Args.Ebv, NumSrc, 'Ebv');
    if numel(RotAngle) ~= 1 && numel(RotAngle) ~= NumSrc
        error('RotAng must hold 1 or NumSrc (=%d) angles, exiting..', NumSrc);
    end
    if isa(Args.Spec,'AstroSpec') && numel(Args.Spec) ~= 1 && numel(Args.Spec) ~= NumSrc
        error('Spec must hold 1 or NumSrc (=%d) AstroSpec objects, exiting..', NumSrc);
    end
    % NB: a per-source list is used as it is (one cell per source), it is not to be
    % wrapped into a single cell: FiltFam/Filter are indexed per source further below
    if numel(Args.FiltFam) > 1
        if numel(Args.FiltFam) ~= NumSrc
            error('FiltFam must hold 1 or NumSrc (=%d) filter families, exiting..', NumSrc);
        end
        FiltFam = reshape(Args.FiltFam,1,NumSrc);
    else
        FiltFam = repmat(Args.FiltFam,1,NumSrc);
    end
    if numel(Args.Filt) > 1
        if numel(Args.Filt) ~= NumSrc
            error('Filt must hold 1 or NumSrc (=%d) filters, exiting..', NumSrc);
        end
        Filter = reshape(Args.Filt,1,NumSrc);
    else
        Filter = repmat(Args.Filt,1,NumSrc);
    end
    % the ULTRASAT family uses the radial-zone filters, the others the named filters:
    % one call handles one kind only
    IsUltrasatFam = strcmpi(FiltFam,'ULTRASAT');
    if any(IsUltrasatFam) && ~all(IsUltrasatFam)
        error('FiltFam: the ULTRASAT family can not be mixed with other filter families in one call, exiting..');
    end
    UseZoneFilt = all(IsUltrasatFam);
    
    %%% check if some the of the magnitudes are non-numerical and make them efficiently zero:
    Ind = isnan(InMag); 
    InMag(Ind) = 100;
                        if sum(Ind) > 0
                            if Args.Verbosity > 0, cprintf('red','%d%s\n',sum(Ind),' input magnitudes are non-numerical'); end
                        end
                        if sum(InEbv) > 0
                            if Args.Verbosity > 0, cprintf('blue','%s\n','Non-zero extinction requested: please, make sure, that the input magnitudes are dereddened!'); end
                        end 
    InRow = (1:NumSrc)';   % the row of each source in the input lists
    %%% check which of the sources fall out of the tile FOV and cut the input lists
    InFOV = (CatX >= 0.5) .* (CatY >= 0.5) .* (CatX < ImageSizeX+0.5) .* (CatY < ImageSizeY+0.5);
    if NumSrc > 0 && sum(InFOV) < 1 
        error('No objects in the FOV, exiting...');
    end
    if sum(InFOV) < NumSrc 
        if Args.Verbosity > 0, cprintf('red','%d%s\n',NumSrc-sum(InFOV),' objects out of the FOV'); end
        Ind = logical(InFOV);
        NumSrc  = sum(InFOV);
        InMag   = InMag(Ind);
        FiltFam = FiltFam(Ind);
        Filter  = Filter(Ind);
        CatX    = CatX(Ind);
        CatY    = CatY(Ind);
        RA      = RA(Ind);
        DEC     = DEC(Ind);
        InEbv   = InEbv(Ind);
        InRow   = InRow(Ind);
        Args.Spec = cutSpecToFOV(Args.Spec, Args.SpecType{1}, Ind);
        if ( numel(RotAngle) ~= 1)
            RotAngle = RotAngle(Ind);   % NB: RotAngle, not Args.RotAng: it is derived above and used below
        end
    end
    CatFlux  = zeros(NumSrc,1);  % will be determined below from spectra * transmission 
    MagU     = zeros(NumSrc,1);  % will be calculated below if requested 
    CrudeSNR = zeros(NumSrc,1);  % will be calculated below if requested 
    Dropped  = false(NumSrc,1);  % sources with a non-finite flux, removed after the chunk loop
    KeepPSF  = NumSrc < Args.MaxPSFNum;   % record the individual PSF stamps
    PSFShift = zeros(NumSrc,2);  % filled in by injectArtSrc unless Args.PSFCenter is 'none'
    PSFShare = zeros(NumSrc,2);  % share of the counts from uncertain / folded lab PSFs (issue #1486)
    SrcRad   = zeros(NumSrc,1);  % field radius of the sources [deg]
    SrcShare = NaN(NumSrc,2);    % share of the PSF on the tile, and of the counts left in the image (tileShare)
    if WriteCat
        [SpecNum, SpecPar, SpecNames, SpecModel] = spectrumColumns(Args.Spec, Args.SpecType{1}, NumSrc, InRow);
    end
    if Args.MeasurePSF
        PSFWidths = NaN(NumSrc,3);  % [field radius (deg), R50 (pix), FWHM (pix)]
    end
    
    %%%%%%%%%%%%%%%%%%%%% split the list of objects into chunks and work
    %%%%%%%%%%%%%%%%%%%%% chunk-by-chunk 
    
    NCh  = ceil ( NumSrc / Args.MaxNumSrc );
    ChL  = zeros(NCh,1,'uint32'); % upto 4,29 x 10(9) objects 
    ChR  = zeros(NCh,1,'uint32');
    
    for ICh = 1:NCh-1
        
        ChL(ICh) = (ICh - 1) * Args.MaxNumSrc + 1;
        ChR(ICh) = ICh * Args.MaxNumSrc;
        
    end
    
    if NCh > 0
        ChL(NCh) = (NCh-1) * Args.MaxNumSrc + 1;
        ChR(NCh) = NumSrc; 
    end
    
    ImageSrc = zeros(ImageSizeX, ImageSizeY, 'single'); % make an empty source image

    if strcmpi(Args.SpecType{1},'phoenix') && ~isa(Args.Spec,'AstroSpec') && NumSrc > 0
        Phoenix = io.files.load2(Args.Phoenix);   % the Phoenix spectral grid, read once for all the chunks
    end
    
    %%%%%%%%%%%%%%%%%%%%%
    %%%%%%%%%%%%%%%%%%%%%
    
    for ICh = 1:NCh   % main loop over source chunks: radial distances, spectra, convolution, injection 

        if Args.Verbosity > 0, cprintf('hyper','%s%d%s%d\n','Chunk ',ICh, ' out of ',NCh); end

        NumSrcCh = ChR(ICh) - ChL(ICh) + 1;  % number of sources in the current chunk (Args.MaxNumSrc or less)
        Range    = ChL(ICh):ChR(ICh); 

        %%%%%%%%%%%%%%%%%%%%% obtain radial distances of the sources from the INNER CORNER of the tile 
        %%%%%%%%%%%%%%%%%%%%% and regrid the throughput array at given source positions 

        RadSrc = sqrt( ( CatX(Range) - X0 ).^2 + ( CatY(Range) - Y0 ).^2 ) .*  PixSizeDeg;   % the source radii [deg]        
        RadTab = min(RadSrc, Rad(end));     % the tables end at 10 deg, the tile corner is at 10.13 deg
        TotT   = interpn(UP.wavelength, Rad', UP.TotT, Wave', RadTab', 'linear', Tiny)';     % regrid the throughput 
        [~, IndR] = min( abs(RadTab - Rad), [], 2);                                          % IndR is the RXX filter 
                                                                                             % zone number for each of the sources
        %%%%%%%%%%%%%%%%%%%%% read or generate source spectra
        %%%%%%%%%%%%%%%%%%%%%

                                if Args.Verbosity > 0, fprintf('Reading source spectra.. '); end

        SpecIn  = zeros(NumSrcCh, Nwave);  % the incoming spectra 

        % read the input spectra or generate synthetic spectra 
                 
        switch isa(Args.Spec,'AstroSpec')

            case 0  % make a synthetic spectrum for a given model

                switch lower( Args.SpecType{1} ) 

                    case 'bb'                   

                        if numel( Args.Spec ) ~= NumSrc && numel( Args.Spec ) ~= 1
                            error('The size of the source temperature array is incorrect, exiting..');
                        elseif numel( Args.Spec ) == 1
                            if Args.Verbosity > 0, fprintf('%s%5.0f%s','generating BB spectra for T = ',Args.Spec,' K .. '); end
                            Temp = Args.Spec .* ones(NumSrcCh,1);
                        else
                            if Args.Verbosity > 0, fprintf('%s','generating BB spectra for individual source temperatures .. '); end
                            Temp = Args.Spec( Range );
                        end

                        SpecIn = blackBodyShape(Wave, Temp);   % the spectral shape only: rescaled to the magnitudes below

                    case 'pl'

                        if numel( Args.Spec ) ~= NumSrc && numel( Args.Spec ) ~= 1
                            error('The size of the source spectral index array is incorrect, exiting..');
                        elseif numel( Args.Spec ) == 1
                            if Args.Verbosity > 0, fprintf('%s%5.0f','generating PL spectra for Alpha = ',Args.Spec); end
                            Alpha = Args.Spec .* ones(NumSrcCh,1);
                        else
                            if Args.Verbosity > 0, fprintf('%s','generating PL spectra for individual spectral indexes .. '); end
                            Alpha = Args.Spec( Range );
                        end
                        
                        SpecIn = Wave .^ Alpha;                                      % erg s(-1) cm(-2) A(-1)   

                    case 'pickles' 
                        
                        if Args.Verbosity > 0, fprintf('%s','generating Pickles spectra for individual values of Teff and log(g) .. '); end
                        SpecPar = chunkSpecPar(Args.Spec, Range, NumSrc, NumSrcCh); % this chunk's Teff and log(g)
                        % determine the Pickles class of each source and read each of the
                        % involved class spectra only once (there are few distinct classes)
                        Class = cell(NumSrcCh,1);
                        for Isrc = 1:1:NumSrcCh
                            R = astro.stars.tlogg2picklesClass(SpecPar(Isrc,1), SpecPar(Isrc,2)); % Teff and log(g)
                            Class{Isrc} = strcat(lower(R.class),lower(R.lumclass));
                        end
                        [UniqClass, ~, IndClass] = unique(Class);
                        for Icl = 1:1:numel(UniqClass)
                            PicklesFile = strcat(Args.PicklesDir,'uk',UniqClass{Icl},'.mat');
                            SPick = io.files.load2(PicklesFile);
                            SpecIn(IndClass == Icl,:) = repmat( interp1( SPick(:,1), SPick(:,2), Wave, 'linear', 0 ), ...
                                                                sum(IndClass == Icl), 1 );
                        end
                        
                    case 'phoenix'
                        
                        if Args.Verbosity > 0, fprintf('%s','generating Phoenix spectra for individual values of Teff and log(g) .. '); end
                        SpecPar = chunkSpecPar(Args.Spec, Range, NumSrc, NumSrcCh); % this chunk's Teff and log(g)
                        SpecIn  = phoenixSpectra(Phoenix, Wave, SpecPar);
                        
                    case 'tab'

                        if Args.Verbosity > 0, fprintf('%s','Reading source spectra from a table..'); end

                        if size( Args.Spec, 2) == NumSrc && size( Args.Spec, 1) == Nwave
                            % NumSrc spectra at the standard grid 2000:1:11000
                            for Isrc = 1:1:NumSrcCh

                                Isrc_gl = Isrc + ChL(ICh) - 1;   % global source number 

                                SpecIn(Isrc,:) = Args.Spec(:,Isrc_gl); % read the spectra from table columns

                            end
                        elseif size( Args.Spec, 2) == NumSrc + 1
                            % NumSrc spectra at a nonstandard grid, the wavelength
                            % grid is in the column number NumSrc + 1 
                            for Isrc = 1:1:NumSrcCh 

                                Isrc_gl = Isrc + ChL(ICh) - 1;   % global source number 

                                SpecIn(Isrc,:) = interp1(Args.Spec(:,NumSrc+1), Args.Spec(:,Isrc_gl), Wave, 'linear', 0);

                            end
                        else
                            error('Number of columns or rows in the spectral input table is incorrect, exiting..');
                        end

                    otherwise

                        error('Spectral parameters not properly defined in uSim, exiting..');
                end

            case 1  % read the table from an AstroSpec object and regrid it to Wave set of wavelengths

                if numel(Args.Spec) == 1   % one spectrum shared by all the sources
                    SpecIn = repmat( interp1( Args.Spec.Wave, Args.Spec.Flux, Wave, 'linear', 0 ), NumSrcCh, 1 );
                else
                    NumWav = arrayfun(@(S) numel(S.Wave), Args.Spec( Range ));
                    if any(NumWav ~= NumWav(1))
                        error('The AstroSpec spectra must all have the same number of wavelength points, exiting..');
                    end
                    Flx = cell2mat({Args.Spec( Range ).Flux});
                    Wav = cell2mat({Args.Spec( Range ).Wave});

                    for Isrc = 1:1:NumSrcCh
                        SpecIn(Isrc,:) = interp1( Wav(:,Isrc), Flx(:,Isrc), Wave, 'linear', 0 );
                    end
                end
                

        end
                                if Args.Verbosity > 0, fprintf('done\n'); end
                                T0 = reportTime(Args.Verbosity, T0);

                    
        %%%%%%%%%%%%%%%%%%%%%  rescale the spectra to the input magnitudes and account for the extinction: 

                                if Args.Verbosity > 0, fprintf('%s%s%s%s%s','Rescaling spectra to fit the input ',...
                                         FiltFam{1},'/',Filter{1},' magnitudes...'); end

        

        % synthetic photometry, one call per filter: the radial-zone filter of each source
        % for the ULTRASAT family, otherwise the named family/filter of each source
        if UseZoneFilt
            MagSc = synPhotByFilter(Wave, SpecIn, IndR, @(Iz) UP.U_AstFilt(Iz), 'R1');
        else
            [~, ~, IndF] = unique( strcat(FiltFam(Range), '|', Filter(Range)) );
            Ifirst = Range(1) - 1;
            MagSc  = synPhotByFilter(Wave, SpecIn, IndF, ...
                        @(If) FiltFam{Ifirst + find(IndF == If, 1)}, @(If) Filter{Ifirst + find(IndF == If, 1)});
        end
        Factor   = 10.^(-0.4.*(MagSc - InMag(Range))); % rescaling factor
        SpecIn   = SpecIn ./ Factor;  
        % account for the extinction:
        ExtMag   = astro.extinction.extinction(InEbv(Range)',(Wave./1e4)', [], Args.Rv, 'Model', Args.ExtLaw);
        Extinction = 10.^(-0.4.*ExtMag);
        SpecObs  = SpecIn .* Extinction';               % observed (extincted) spectrum
        % if requested produce the ULTRASAT magnitude for the source
        if Args.CalculateULTRASATMag
            MagU(Range) = synPhotByFilter(Wave, SpecObs, IndR, @(Iz) UP.U_AstFilt(Iz), 'R1');
        end

                                if Args.Verbosity > 0, fprintf('done\n'); end
                                T0 = reportTime(Args.Verbosity, T0);

        %%%%%%%%%%%%%%%%%%%%%  convolve the spectrum with the ULTRASAT throughut and
        %%%%%%%%%%%%%%%%%%%%%  fill the CatFlux column with the spectrum-intergated countrate fluxes

        % [ counts /s /bin ] = [ erg s(-1) cm(-2) A(-1) ] * [ counts / ph ] * [ A / bin ] * [ cm(2) ]/ [ erg / ph ]:
        SpecCts = SpecObs .* TotT .* DeltaLambda .* SAper ./ ( H*C ./(1e-8 .* Wave) );
        % the wavelength integrated source fluxes [ counts / s ]:
        CatFlux(Range) = sum(SpecCts,2);
        PSFShare(Range,:) = psfStatusShare(SpecCts, Wave, WavePSF, RadTab, Rad, PSFStatus);
        SrcRad(Range)     = RadSrc;

                                if Args.Verbosity > 0, fprintf('Source spectra convolved with the throughput\n'); end

        %%%%%%%%%%%%%%%%%%%%%  integrate the throughput-convolved source spectra 
        %%%%%%%%%%%%%%%%%%%%%  S_i(λ)*Th(λ,r_i) with their PSF_i(λ,r_i) over the frequency range 
        %%%%%%%%%%%%%%%%%%%%%  and obtain spectrum-weighted PSF_i for each source

                                if Args.Verbosity > 0, fprintf('Weighting source PSFs with their spectra.. '); end

        WPSF = imUtil.psf.specWeight(SpecCts, RadTab, PSFdata, 'Rad', Rad, 'Method', 'slices', ...
                                     'Lambda',WavePSF,'SpecLam',Wave); 

                                if Args.Verbosity > 0, fprintf('done\n'); end
                                T0 = reportTime(Args.Verbosity, T0);
        %%%%%%%%%%%%%%%%%%%%% rotate the weighted source PSFs, blur them due to the S/C jitter 
        %%%%%%%%%%%%%%%%%%%%% and inject them into an empty tile image

                                if Args.Verbosity > 0, fprintf('Rotating the PSFs and injecting them into an empty image.. '); end
                                
        % a source with a non-finite flux (e.g. a spectrum that could not be built) is not
        % injected: a single NaN stamp fills a patch of the image with NaN, and slows the
        % injection of all the later sources many times over
        Good   = isfinite(CatFlux(Range));
        Dropped(Range) = ~Good;
        RangeG = Range(Good);

        CatX_ch    = CatX(RangeG);   % cut the appropriate parts of the Cat catalog
        CatY_ch    = CatY(RangeG);
        CatFlux_ch = CatFlux(RangeG);
        
        if numel(RotAngle) > 1 
            RotAngle_ch = RotAngle(RangeG);
        else
            RotAngle_ch = RotAngle;
        end
        
        % NB: injectArtSrc has been moved into this file from
        % imUtil.art.injectArtSrc for the time being, but 
        % this need to be rewritten with the new tools from imUtil.art

        if any(Good)
        [Image_ch, PSF_ch, Widths_ch, PSFShift(RangeG,:)] = injectArtSrc (CatX_ch, CatY_ch, CatFlux_ch, ImageSizeX, ImageSizeY,...
                                 WPSF(:,:,Good), 'PSFScaling', Args.ImRes, 'RotatePSF', RotAngle_ch,...
                                 'PerSourceRotation', numel(RotAngle) > 1, ...
                                 'Jitter', Args.Jitter, 'JitterPar', Args.JitterPar, ...
                                 'JitterExposure', Args.Exposure(2), 'AxisXY', [X0 Y0], ...
                                 'Method', Args.Inj, 'MeasurePSF', Args.MeasurePSF, ...
                                 'PSFCenter', Args.PSFCenter, 'PSFCenterWindow', Args.PSFCenterWindow);
        if Args.MeasurePSF
            PSFWidths(RangeG,:) = [RadSrc(Good) Widths_ch];   %#ok<AGROW> preallocated above when MeasurePSF
        end
        if WriteCat
            SrcShare(RangeG,:) = tileShare(PSF_ch, [CatX_ch CatY_ch] - PSFShift(RangeG,:), Args.ImRes, SrcWeight);
        end

                                if Args.Verbosity > 0, fprintf(' done\n'); end
                                T0 = reportTime(Args.Verbosity, T0);
        %%%%%%%%%%%%%%%%%%%% add the chunk image to the summed source image
        %%%%%%%%%%%%%%%%%%%% and populate the PSF of the sources 
        
        ImageSrc = ImageSrc + Image_ch;  % add the image containing the newly added sources to the current summed image
        
        if KeepPSF
            PSF(:,:,RangeG) = PSF_ch;  %#ok<AGROW> fill in the resulting PSF array if the number of sources is not too large
        end
                                if Args.Verbosity > 0, fprintf('Partial source image added to the stacked source image \n'); end
                                
        if Args.CalculateCrudeSNR
            % NB: PSF_ch are the stamps actually injected into the image (rotated,
            % jitter-blurred), so the S/N below is measured on the very profile the
            % source has in the output -- not on a nominal one
            CrudeSNR(RangeG) = crudeSNR(PSF_ch, CatFlux(RangeG), Exposure, BackVar, ...
                                        Args.ImRes, Args.SNRMethod);
        end
        end % any(Good)
        
    end % end the loop over source chunks

    % remove the sources that were not injected
    if any(Dropped)
        warning('ultrasat:usim:NonFiniteFlux', ...
            '%d source(s) with a non-finite flux (e.g. no valid spectrum) dropped', nnz(Dropped));
        Keep     = ~Dropped;
        CatX     = CatX(Keep);
        CatY     = CatY(Keep);
        CatFlux  = CatFlux(Keep);
        InMag    = InMag(Keep);
        MagU     = MagU(Keep);
        CrudeSNR = CrudeSNR(Keep);
        RA       = RA(Keep);
        DEC      = DEC(Keep);
        if ~isempty(PSFWidths)
            PSFWidths = PSFWidths(Keep,:);
        end
        PSFShift = PSFShift(Keep,:);
        PSFShare = PSFShare(Keep,:);
        SrcRad   = SrcRad(Keep);
        SrcShare = SrcShare(Keep,:);
        InRow    = InRow(Keep);
        InEbv    = InEbv(Keep);
        FiltFam  = FiltFam(Keep);
        Filter   = Filter(Keep);
        if WriteCat
            SpecNum = SpecNum(Keep);
            SpecPar = SpecPar(Keep,:);
        end
        if KeepPSF && exist('PSF','var')
            PSF = PSF(:,:,find(Keep));   % NB: PSF may be shorter than Keep if the last sources were dropped
        end
        NumSrc = nnz(Keep);
    end

    else % Args.ExtProfileType is non-empty: simulate one or more extended objects, each with its own shared spectrum

        if isempty(Args.ExtRA0) || isempty(Args.ExtDec0) || isempty(Args.ExtMag) || ...
                isempty(Args.ExtSizeRA) || isempty(Args.ExtSizeDec)
            error('ExtRA0, ExtDec0, ExtMag, ExtSizeRA, and ExtSizeDec must all be specified in extended-object mode, exiting..');
        end

        NumExt = numel(Args.ExtRA0);
        if numel(RotAngle) ~= 1 && numel(RotAngle) ~= NumExt
            error('RotAng must hold 1 or NumExt (=%d) angles in extended-object mode, exiting..', NumExt);
        end
        if numel(Args.ExtDec0) ~= NumExt || numel(Args.ExtMag) ~= NumExt || ...
                numel(Args.ExtSizeRA) ~= NumExt || numel(Args.ExtSizeDec) ~= NumExt
            error('ExtRA0, ExtDec0, ExtMag, ExtSizeRA, and ExtSizeDec must all have the same number of elements, exiting..');
        end

        if Args.Verbosity > 0, cprintf('hyper','%s%s%s%d%s\n','Simulating extended object(s), profile: ',Args.ExtProfileType,', N = ',NumExt,''); end

        % per-object parameters that may also be given as a single value to broadcast to all objects
        ExtEbv       = extBroadcast(Args.ExtEbv,       NumExt, 'ExtEbv');
        ExtAxisRatio = extBroadcast(Args.ExtAxisRatio, NumExt, 'ExtAxisRatio');
        ExtPA        = extBroadcast(Args.ExtPA,        NumExt, 'ExtPA');

        % a single [Re n k] / [SigmaX SigmaY Rho] row broadcasts to all objects
        if size(Args.ExtProfilePar,1) == 1 && NumExt > 1
            ExtProfilePar = repmat(Args.ExtProfilePar, NumExt, 1);
        else
            ExtProfilePar = Args.ExtProfilePar;
        end
        if ~any(strcmpi(Args.ExtProfileType,{'flat','matrix'})) && size(ExtProfilePar,1) ~= NumExt
            error('ExtProfilePar must have NumExt (=%d) rows, or a single row to broadcast to all objects, exiting..', NumExt);
        end

        % normalize ExtProfileMatrix into a 1 x NumExt cell array
        if strcmpi(Args.ExtProfileType,'matrix')
            if isempty(Args.ExtProfileMatrix)
                error('ExtProfileMatrix must be provided when ExtProfileType = ''matrix'', exiting..');
            elseif ~iscell(Args.ExtProfileMatrix)
                if NumExt > 1
                    error('ExtProfileMatrix must be a 1 x NumExt cell array when simulating more than one object, exiting..');
                end
                ExtProfileMatrix = {Args.ExtProfileMatrix};
            elseif numel(Args.ExtProfileMatrix) ~= NumExt
                error('ExtProfileMatrix must contain NumExt (=%d) matrices, exiting..', NumExt);
            else
                ExtProfileMatrix = Args.ExtProfileMatrix;
            end
        end

        CatX     = zeros(NumExt,1);
        CatY     = zeros(NumExt,1);
        RA       = zeros(NumExt,1);
        DEC      = zeros(NumExt,1);
        InMag    = Args.ExtMag(:);
        CatFlux  = zeros(NumExt,1);
        MagU     = NaN(NumExt,1);
        CrudeSNR = NaN(NumExt,1);
        PSFShare = zeros(NumExt,2);  % share of the counts from uncertain / folded lab PSFs (issue #1486)
        SrcRad   = zeros(NumExt,1);  % field radius of the objects [deg]
        ConvStampCell = cell(1,NumExt);
        if strcmpi(Args.ExtSpecType,'phoenix') && ~isa(Args.ExtSpec,'AstroSpec')
            Phoenix = io.files.load2(Args.Phoenix);   % the Phoenix spectral grid, read once for all the objects
        end
        WPSFRotCell   = cell(1,NumExt);
        InFOVExt = true(NumExt,1);
        PSFShift = zeros(NumExt,2);   % filled in below unless Args.PSFCenter is 'none'

        for Iext = 1:1:NumExt

            if Args.ExtSkyCat   % the input coordinates are sky coordinates
                [CatX(Iext), CatY(Iext)] = SimWCS.sky2xy(Args.ExtRA0(Iext), Args.ExtDec0(Iext));
                RA(Iext)  = Args.ExtRA0(Iext);
                DEC(Iext) = Args.ExtDec0(Iext);
            else                 % the input coordinates are pixel coordinates
                CatX(Iext) = Args.ExtRA0(Iext);
                CatY(Iext) = Args.ExtDec0(Iext);
                [RA(Iext), DEC(Iext)] = SimWCS.xy2sky(CatX(Iext), CatY(Iext));
            end

            if (CatX(Iext) < 0.5) || (CatY(Iext) < 0.5) || (CatX(Iext) >= ImageSizeX+0.5) || (CatY(Iext) >= ImageSizeY+0.5)
                warning('ultrasat:usim:ExtOutOfFOV', ...
                    'Extended object #%d center falls out of the tile FOV, skipping it..', Iext);
                InFOVExt(Iext) = false;
                continue
            end

            % warn if the object is large enough that the field-position dependence of the PSF
            % across its own extent may no longer be negligible (a single PSF kernel is used regardless)
            ExtSizeDeg = max(Args.ExtSizeRA(Iext), Args.ExtSizeDec(Iext)) / 3600;
            if ExtSizeDeg > 1
                warning('ultrasat:usim:ExtLargeObject', ...
                    ['Extended object #%d size (%.2f deg) exceeds 1 deg. A single PSF kernel is used\n', ...
                     'for the whole object, but the ULTRASAT PSF varies over the field on this scale.'], Iext, ExtSizeDeg);
            end

            %%%%%%%%%%%%%%%%%%%%% radial distance of the object center from the inner corner of the tile,
            %%%%%%%%%%%%%%%%%%%%% and the throughput there

            RadSrc = sqrt( ( CatX(Iext) - X0 ).^2 + ( CatY(Iext) - Y0 ).^2 ) .* PixSizeDeg;     % [deg]
            RadTab = min(RadSrc, Rad(end));     % the tables end at 10 deg, the tile corner is at 10.13 deg
            TotT   = interpn(UP.wavelength, Rad', UP.TotT, Wave', RadTab', 'linear', Tiny)';
            [~, IndR] = min( abs(RadTab - Rad) );

            %%%%%%%%%%%%%%%%%%%%% read or generate this object's spectrum

                                    if Args.Verbosity > 0, fprintf('Reading the spectrum of extended object #%d/%d.. ', Iext, NumExt); end

            if isa(Args.ExtSpec,'AstroSpec')
                Ispec = min(Iext, numel(Args.ExtSpec)); % a single spectrum object broadcasts to all objects
                SpecIn = interp1( Args.ExtSpec(Ispec).Wave, Args.ExtSpec(Ispec).Flux, Wave, 'linear', 0 );
            else
                switch lower(Args.ExtSpecType)
                    case 'bb'
                        SpecIn = AstroSpec.blackBody(Wave', extSpecRow(Args.ExtSpec,Iext,NumExt,1)).Flux'; % erg s(-1) cm(-2) A(-1)
                    case 'pl'
                        SpecIn = Wave .^ extSpecRow(Args.ExtSpec,Iext,NumExt,1);                           % erg s(-1) cm(-2) A(-1)
                    case 'pickles'
                        Par = extSpecRow(Args.ExtSpec,Iext,NumExt,2);
                        R = astro.stars.tlogg2picklesClass(Par(1), Par(2)); % Teff and log(g)
                        PicklesFile = strcat(Args.PicklesDir,'uk',lower(R.class),lower(R.lumclass),'.mat');
                        SPick = io.files.load2(PicklesFile);
                        SpecIn = interp1( SPick(:,1), SPick(:,2), Wave, 'linear', 0 );
                    case 'phoenix'
                        Par = extSpecRow(Args.ExtSpec,Iext,NumExt,2);
                        SpecIn = phoenixSpectra(Phoenix, Wave, Par);
                    case 'tab'
                        % Args.ExtSpec: Nwave x NumExt (one flux column per object, at the standard Wave grid),
                        % or Nwave x (NumExt+1) with a shared custom wavelength grid in the last column
                        if size(Args.ExtSpec,2) == NumExt && size(Args.ExtSpec,1) == Nwave
                            SpecIn = Args.ExtSpec(:,Iext)';
                        elseif size(Args.ExtSpec,2) == NumExt + 1
                            SpecIn = interp1( Args.ExtSpec(:,NumExt+1), Args.ExtSpec(:,Iext), Wave, 'linear', 0 );
                        else
                            error('Number of columns or rows in the extended-object spectral input table (ExtSpec) is incorrect, exiting..');
                        end
                    otherwise
                        error('Extended object spectral type not recognized, exiting..');
                end
            end
            SpecIn = reshape(SpecIn, 1, Nwave);

                                    if Args.Verbosity > 0, fprintf('done\n'); end

            %%%%%%%%%%%%%%%%%%%%% rescale the spectrum to the requested magnitude and account for extinction

            if strcmpi(Args.ExtFiltFam,'ULTRASAT')
                MagSc = astro.spec.synthetic_phot([Wave' SpecIn'],UP.U_AstFilt(IndR),'R1','AB');
            else
                MagSc = astro.spec.synthetic_phot([Wave' SpecIn'],Args.ExtFiltFam,Args.ExtFilt,'AB');
            end
            Factor  = 10.^(-0.4.*(MagSc - Args.ExtMag(Iext)));
            SpecIn  = SpecIn ./ Factor;

            ExtMagAtt  = astro.extinction.extinction(ExtEbv(Iext), (Wave./1e4)', [], Args.Rv, 'Model', Args.ExtLaw);
            Extinction = 10.^(-0.4.*ExtMagAtt);
            SpecObs    = SpecIn .* Extinction';           % observed (extincted) spectrum

            if Args.CalculateULTRASATMag
                MagU(Iext) = astro.spec.synthetic_phot([Wave' SpecObs'],UP.U_AstFilt(IndR),'R1','AB');
            end

            %%%%%%%%%%%%%%%%%%%%% convolve the spectrum with the throughput and get the total object count rate

            SpecCts = SpecObs .* TotT .* DeltaLambda .* SAper ./ ( H*C ./(1e-8 .* Wave) ); % [ counts /s /bin ]
            CatFlux(Iext) = sum(SpecCts, 2);                                               % [ counts /s ]
            PSFShare(Iext,:) = psfStatusShare(SpecCts, Wave, WavePSF, RadTab, Rad, PSFStatus);
            SrcRad(Iext)     = RadSrc;
            if ~isfinite(CatFlux(Iext))
                warning('ultrasat:usim:NonFiniteFlux', ...
                    'Extended object #%d has a non-finite flux (e.g. no valid spectrum), skipping it..', Iext);
                InFOVExt(Iext) = false;
            end

            %%%%%%%%%%%%%%%%%%%%% build this object's spectrum-weighted PSF kernel and rotate it
            %%%%%%%%%%%%%%%%%%%%% to the tile's PSF axis, exactly as done for point sources

            WPSF = imUtil.psf.specWeight(SpecCts, RadTab, PSFdata, 'Rad', Rad, 'Method', 'slices', ...
                                         'Lambda',WavePSF,'SpecLam',Wave);
            WPSF = WPSF(:,:,1);

            RotAngle1 = RotAngle(min(Iext, numel(RotAngle)));   % one angle per object, or one for all
            if abs(RotAngle1) < 1 || abs(RotAngle1 - 360) < 1
                WPSFRot = WPSF;
            else
                WPSFRot = imrotate(WPSF, RotAngle1, 'bilinear', 'loose');
                WPSFRot = WPSFRot ./ sum(WPSFRot, 'all');
            end
            if Args.Jitter   % blur the kernel with the S/C jitter at the object centre
                WPSFRot = ultrasat.jitter(WPSFRot, [CatX(Iext)-X0 CatY(Iext)-Y0], ...
                                          'Exposure', Args.Exposure(2), 'SigmaX0', Args.JitterPar(1), ...
                                          'SigmaY0', Args.JitterPar(2), 'Rotation', Args.JitterPar(3), ...
                                          'Scaling', Args.ImRes);
            end
            % the PSF's center onto the object position (Args.PSFCenter, issue #1477): the object is
            % injected at its position minus the offset of the kernel's center from the kernel center,
            % which the convolution with the profile carries over to the object image
            if ~strcmp(Args.PSFCenter, 'none')
                [D1, D2] = imUtil.psf.stampCenter(WPSFRot, 'Method', Args.PSFCenter, ...
                                                  'Window', Args.PSFCenterWindow, 'Oversample', Args.ImRes);
                PSFShift(Iext,:) = [D1 D2];
                PSFShift(Iext, ~isfinite(PSFShift(Iext,:))) = 0;
            end

            %%%%%%%%%%%%%%%%%%%%% build the spatial surface-brightness profile, on the same
            %%%%%%%%%%%%%%%%%%%%% oversampled grid as the PSF kernel above

            if isempty(Args.ExtOversampling)
                ExtOversampling = Args.ImRes;
            else
                ExtOversampling = Args.ExtOversampling;
            end

            Grain = PixSizeDeg * 3600 / ExtOversampling;              % [arcsec] per profile grid cell
            Nx    = max(3, ceil( Args.ExtSizeRA(Iext)  / Grain ));
            Ny    = max(3, ceil( Args.ExtSizeDec(Iext) / Grain ));
            % imUtil.art.addSources requires odd-sized stamps; round up to the next odd
            % value here so the final convolved stamp (ConvStamp below) is never left even
            Nx    = Nx + 1 - mod(Nx, 2);
            Ny    = Ny + 1 - mod(Ny, 2);

            switch lower(Args.ExtProfileType)
                case 'sersic'
                    Profile = imUtil.kernel2.sersic(ExtProfilePar(Iext,:), [Nx Ny]);
                case 'gaussian'
                    Profile = imUtil.kernel2.gauss(ExtProfilePar(Iext,:), [Nx Ny]);
                case 'flat'
                    Profile = ones(Ny, Nx);
                case 'matrix'
                    Profile = ExtProfileMatrix{Iext};
                    if ~isequal(size(Profile),[Ny Nx])
                        Profile = imresize(Profile, [Ny Nx], 'bilinear');
                    end
                otherwise
                    error('Unsupported ExtProfileType, exiting..');
            end

            % apply the object's axis ratio and position angle, uniformly for any ExtProfileType
            % (a stretch + rotate approximation of an elliptical profile, since imUtil.kernel2.* are circular-only)
            if ExtAxisRatio(Iext) ~= 1 || mod(ExtPA(Iext),360) ~= 0
                Profile = imresize(Profile, [size(Profile,1), max(3,round(size(Profile,2)*ExtAxisRatio(Iext)))], 'bilinear');
                Profile = imrotate(Profile, ExtPA(Iext), 'bilinear', 'loose');
            end

            Profile = Profile ./ sum(Profile, 'all'); % normalize to unit flux
            % the profile is in the image layout (rows = Y), the tile image and the PSF kernel are
            % in usim's internal layout (rows = X, transposed on output): bring the profile over
            Profile = Profile.';

            %%%%%%%%%%%%%%%%%%%%% convolve the profile with the rotated PSF kernel

            % conv2_fft's internal recentering offset, Sh1 = floor(min(size(Mat1),
            % size(Mat2))*0.5), is only correct when Mat2 (the kernel) is at its own
            % natural, un-padded size and is genuinely the smaller of the two -- if
            % Mat1 and Mat2 end up the same size (e.g. from padding the smaller one up
            % to match the larger), Sh1 degenerates into half of the WHOLE canvas
            % instead of half the kernel, and the result lands near a corner. Profile is
            % usually larger than WPSFRot for extended sources, but WPSFRot (the PSF
            % stamp) is often the larger one for compact sources -- e.g. Template A/B in
            % ultrasat.ELOPsim's small circles vs. a broad off-axis PSF -- so always
            % orient the call with the genuinely larger side as Mat1 (natural size) and
            % the genuinely smaller side as Mat2 (natural size, never padded).
            % Convolution is commutative, so swapping which one is Mat1 only changes the
            % output canvas size, not the result's content.
            if all(size(Profile) >= size(WPSFRot))
                Mat1 = Profile; Mat2 = WPSFRot;
            elseif all(size(WPSFRot) >= size(Profile))
                Mat1 = WPSFRot; Mat2 = Profile;
            else
                % neither dominates in both dimensions (a rare mixed aspect-ratio case
                % for our profile/PSF shapes) -- pad each up to the elementwise max as
                % before; conv2_fft's Sh1 offset is not exactly right in this fallback
                % (same known limitation, now confined to this edge case only)
                SzC  = max(size(Profile), size(WPSFRot));
                Mat1 = padarray(Profile, SzC-size(Profile), 0, 'post');
                Mat2 = padarray(WPSFRot, SzC-size(WPSFRot), 0, 'post');
            end

            % conv2_fft returns the convolution at the size of Mat1: the light spread beyond the
            % edges of Mat1 would be lost (a shape which reaches the edge of its profile matrix
            % would have a sharp side there), so Mat1 is padded with zeros by a half of Mat2 on
            % each side. The padding is symmetric, so the center of the stamp does not move.
            Mat1 = padarray(Mat1, ceil(size(Mat2)./2), 0, 'both');

            % conv2_fft returns a complex-typed array via ifft2 (a floating-point-noise
            % imaginary part, since it never discards it); take the real part, since the
            % convolution of two real inputs is mathematically real.
            ConvStamp = real(imUtil.filter.conv2_fft(Mat1, Mat2));
            ConvStamp = ConvStamp ./ sum(ConvStamp, 'all'); % renormalize to unit flux

            ConvStampCell{Iext} = ConvStamp;
            WPSFRotCell{Iext}   = WPSFRot;

            % crude SNR estimate, using the actual (profile-convolved) object image
            if Args.CalculateCrudeSNR
                CrudeSNR(Iext) = crudeSNR(ConvStamp, CatFlux(Iext), Exposure, BackVar, ...
                                          Args.ImRes, Args.SNRMethod);
            end

        end % end the loop over extended objects

        InRow    = find(InFOVExt);       % the number of each object in the input lists
        InEbv    = ExtEbv(InFOVExt);
        FiltFam  = repmat({char(Args.ExtFiltFam)}, 1, numel(InRow));
        Filter   = repmat({char(Args.ExtFilt)},    1, numel(InRow));
        if WriteCat
            ExtSpec = Args.ExtSpec;
            if isa(ExtSpec,'AstroSpec') && numel(ExtSpec) > 1   % as they are used above
                ExtSpec = ExtSpec(min(1:NumExt, numel(ExtSpec)));
            end
            [SpecNum, SpecPar, SpecNames, SpecModel] = spectrumColumns(ExtSpec, Args.ExtSpecType, NumExt, (1:NumExt)');
            SpecNum = SpecNum(InFOVExt);
            SpecPar = SpecPar(InFOVExt,:);
        end

        % drop objects that fell outside the tile FOV
        CatX          = CatX(InFOVExt);
        CatY          = CatY(InFOVExt);
        RA            = RA(InFOVExt);
        DEC           = DEC(InFOVExt);
        InMag         = InMag(InFOVExt);
        CatFlux       = CatFlux(InFOVExt);
        MagU          = MagU(InFOVExt);
        CrudeSNR      = CrudeSNR(InFOVExt);
        ConvStampCell = ConvStampCell(InFOVExt);
        WPSFRotCell   = WPSFRotCell(InFOVExt);
        PSFShift      = PSFShift(InFOVExt,:);
        PSFShare      = PSFShare(InFOVExt,:);
        SrcRad        = SrcRad(InFOVExt);

        NumSrc   = numel(CatX);
        SrcShare = NaN(NumSrc,2);
        KeepPSF = NumSrc < Args.MaxPSFNum;

        %%%%%%%%%%%%%%%%%%%%% resample the convolved stamps down to the detector pixel scale, sub-pixel
        %%%%%%%%%%%%%%%%%%%%% center them on each object's position, flux-scale, and inject them all at once

        ImageSrc = zeros(ImageSizeX, ImageSizeY, 'single');

        if NumSrc > 0
                                    if Args.Verbosity > 0, fprintf('Injecting %d extended object(s) into an empty image.. ', NumSrc); end

            [CubePSF, XYInj] = imUtil.art.createSourceCube(ConvStampCell, [CatX CatY] - PSFShift, CatFlux, ...
                                    'Oversample', Args.ImRes, 'Recenter', true, ...
                                    'RecenterMethod', 'lanczos');

            ImageSrc = imUtil.art.addSources(ImageSrc, CubePSF, XYInj);
            if WriteCat
                SrcShare = tileShare(CubePSF, XYInj, 1, SrcWeight) ./ [ones(NumSrc,1) CatFlux];   % CubePSF is in counts/s
            end

                                    if Args.Verbosity > 0, fprintf('done\n'); end
        end

        % store the (unscaled) per-object spectrum-weighted PSF kernels, for consistency with the point-source output
        PSF = WPSFRotCell;

        if Args.MeasurePSF
            warning('ultrasat:usim:MeasurePSFExt', ...
                'Args.MeasurePSF is implemented for point sources only; ignored for extended objects..');
        end

    end

    if isempty(PSFShift)
        PSFShift = zeros(numel(CatX),2);
    end

    % uncertain lab PSFs (issue #1486): PSF_UNC is the share of the counts from uncertain or
    % folded PSFs, PSF_FLAG = 1 (uncertain), 2 (folded), 3 (both) above PSFUncertainLevel
    PSFFlag = double(PSFShare(:,1) > Args.PSFUncertainLevel) + 2 .* double(PSFShare(:,2) > Args.PSFUncertainLevel);
    PSFUnc  = sum(PSFShare, 2);
    if isempty(PSFStatus)
        PSFUnc(:) = NaN;
    end

    % PSF width diagnostics (Args.MeasurePSF), in arcsec
    if ~isempty(PSFWidths)
        PixSizeArcsec = PixSizeDeg .* 3600;
        PSFWidths = table(CatX, CatY, PSFWidths(:,1), PSFWidths(:,2).*PixSizeArcsec, ...
                          PSFWidths(:,3).*PixSizeArcsec, ...
                          'VariableNames', {'X','Y','FieldRadiusDeg','R50arcsec','FWHMarcsec'});
        fprintf(['PSF widths (N = %d): R50 median %.2f" [%.2f-%.2f], ', ...
                 'FWHM median %.2f" [%.2f-%.2f]\n'], height(PSFWidths), ...
                median(PSFWidths.R50arcsec),  min(PSFWidths.R50arcsec),  max(PSFWidths.R50arcsec), ...
                median(PSFWidths.FWHMarcsec), min(PSFWidths.FWHMarcsec), max(PSFWidths.FWHMarcsec));
    end

    if Args.SNROnly
        % CatX/CatY/CatFlux/InMag/MagU/CrudeSNR/RA/DEC are already finalized above (for
        % both the point-source and extended-object branches); build the same CatData
        % catalog a normal run would attach to its output, and return immediately,
        % skipping the noise/ADU pipeline and file writing entirely
        if Args.Verbosity > 0
            fprintf('SNROnly = true: returning CrudeSNR only, usimImage.Image is empty, no files written..\n');
        end
        Cat = [CatX CatY CatFlux InMag MagU CrudeSNR RA DEC PSFShift PSFUnc PSFFlag];
        OutCat = AstroCatalog({Cat},'ColNames',{'X', 'Y', 'Counts/s', 'InMAG', 'MagU', 'SNR', 'RA','Dec', ...
                                                'PSF_DX', 'PSF_DY', 'PSF_UNC', 'PSF_FLAG'}, 'HDU', 1);
        usimImage = AstroImage();
        usimImage.Image = [];
        usimImage.CatData = OutCat;
        if ~isempty(PSFWidths)
            usimImage.UserData.PSFWidths = PSFWidths;
        end
        if KeepPSF && NumSrc > 0
            AP = psfObject(PSF, Args.ImRes);
            usimImage.PSFData = AP;
        end
        return
    end

    %%%%%%%%%%%%%%%%%%%%% save the source image of this run and/or add a saved one
    %%%%%%%%%%%%%%%%%%%%% (both in [counts/s], before the exposure, flat field and vignetting)

    CatFile = '';
    if WriteCat
        CatFile = [OutBase '_Catalog.fits'];
    end
    if Args.SaveSrcImage
        [~, CatName, CatExt] = fileparts(CatFile);
        SrcImage = struct('ImageSrc', ImageSrc, 'Tile', Args.Tile, 'RA0', Args.RA0, 'Dec0', Args.Dec0, ...
                          'PlaneRotation', Args.PlaneRotation, 'ImRes', Args.ImRes, 'PSFCenter', Args.PSFCenter, ...
                          'Catalog', [CatName CatExt]);
        SrcFile  = [OutBase '_SrcImage.mat'];
        save(SrcFile, 'SrcImage', '-v7.3');
                                if Args.Verbosity > 0, fprintf('The source image is saved in %s\n', SrcFile); end
    end
    AddSrcName = '';
    AddSrcCat  = '';
    if ~isempty(Args.AddSrcImage)
        if ischar(Args.AddSrcImage) || isstring(Args.AddSrcImage)
            [~, AddSrcName, AddSrcExt] = fileparts(char(Args.AddSrcImage));
            AddSrcName = [AddSrcName AddSrcExt];
            Saved = load(Args.AddSrcImage, 'SrcImage');
            Saved = Saved.SrcImage;
        else
            Saved = Args.AddSrcImage;
            AddSrcName = 'structure';
        end
        if ~strcmp(Saved.Tile, Args.Tile) || abs(Saved.RA0 - Args.RA0) > 1e-9 || ...
                abs(Saved.Dec0 - Args.Dec0) > 1e-9 || abs(Saved.PlaneRotation - Args.PlaneRotation) > 1e-9
            error(['AddSrcImage was made for Tile %s, RA0 %.9g, Dec0 %.9g, PlaneRotation %.9g; ', ...
                   'this run has Tile %s, RA0 %.9g, Dec0 %.9g, PlaneRotation %.9g, exiting..'], ...
                  Saved.Tile, Saved.RA0, Saved.Dec0, Saved.PlaneRotation, ...
                  Args.Tile, Args.RA0, Args.Dec0, Args.PlaneRotation);
        end
        if isfield(Saved, 'PSFCenter')
            SavedCenter = Saved.PSFCenter;
        else
            SavedCenter = 'none';   % saved before the PSFCenter option
        end
        if ~strcmp(SavedCenter, Args.PSFCenter)
            error('AddSrcImage was made with PSFCenter ''%s''; this run has ''%s'', exiting..', ...
                  SavedCenter, Args.PSFCenter);
        end
        ImageSrc = ImageSrc + Saved.ImageSrc;
        if isfield(Saved, 'Catalog')   % saved since Dec 2026
            AddSrcCat = Saved.Catalog;
        end
        clear Saved
    end

    %%%%%%%%%%%%%%%%%%%%% add and apply various types of noise to the tile image
    %%%%%%%%%%%%%%%%%%%%% NB: while ImageSrc is in [counts/s], ImageSrcNoise is already in [counts] !!
    
                                if Args.Verbosity > 0, cprintf('hyper','Adding noise .. '); end
                    
        
    % the flat field scales the expected photon counts (sources, zodiacal, Cherenkov and
    % stray light), as does the vignetting; the internal arrays are (X, Y), the transpose
    % of the image orientation
    SkyPhot   = BackPhot .* VigBkg;                                                      % the vignetted photon background
    BackMean  = (SkyPhot .* Flat + BackDark) .* ones(ImageSizeX,ImageSizeY,'single');   % the expected background
    ExpCounts = (ImageSrc .* Exposure) .* Flat .* VigSrc + BackMean;                     % the expected counts
    % stamp resampling/recentering interpolation (bilinear/Lanczos) can ring slightly negative
    % near sharp profile gradients; ExpCounts itself is kept as-is (its negative dips are a
    % real, flux-conserving part of the ringing), but the noise draw and the variance need a
    % non-negative expected count
    ImageVar  = max(ExpCounts,0) + VarRead;                                              % the expected variance

    if Args.NoisePoisson
        % the background shared by most pixels: the flat field and the dark current maps
        % enter by their minima, the excess of each pixel is drawn on top of it
        ImageSrcNoise = drawCounts(max(ExpCounts,0), SkyPhot.*min(Flat,[],'all') + min(BackDark,[],'all'), ...
                                   Args.PoissonThreshold);
        if any(VarRead > 0, 'all')   % read-out + cross-talk noise, zero mean
            ImageSrcNoise = ImageSrcNoise + sqrt(VarRead) .* randn(ImageSizeX, ImageSizeY, 'single');
        end
    else
        ImageSrcNoise = ExpCounts;
    end
                                         
                            if Args.Verbosity > 0, fprintf(' done\n'); end
                            T0 = reportTime(Args.Verbosity, T0);
                            
    %%%%%%%%%%%%%%%%%%%%%%
    %%%%%%%%%%%%%%%%%%%%%%  add CR streaks
    
    if Args.AddCRStreaks
        if Args.Exposure(1) == 1
            CRProb = 1e-2;
            CRAmplitude = FullWell; % is it correct???
            ImageCR = CRAmplitude .* ( rand(ImageSizeX, ImageSizeY) < CRProb );
            ImageSrcNoise = ImageSrcNoise + ImageCR;
        else
            if Args.Verbosity > 0, fprintf('NOTE: CR streaks are not included once multiple exposures are modelled..\n'); end
        end
    end    

    %%%%%%%%%%%%%%%%%%%%%%
    %%%%%%%%%%%%%%%%%%%%%%  the low-count detector non-linearity, applied to the charge of
    %%%%%%%%%%%%%%%%%%%%%%  one frame (the image is a sum of Exposure(1) frames)

    if isa(Args.LowCountNonLin,'function_handle')
        ImageSrcNoise = Args.Exposure(1) .* ...
            Args.LowCountNonLin(ImageSrcNoise ./ Args.Exposure(1), Args.LowCountNonLinPar);
    end
        
    %%%%%%%%%%%%%%%%%%%%%%
    %%%%%%%%%%%%%%%%%%%%%%  cut the saturated pixels (to be refined later) 
    
    Thresh        = FullWell * Args.Exposure(1);
    AboveThresh   = sum(ImageSrcNoise(:) > Thresh);
    ImageSrcNoise = min(ImageSrcNoise, Thresh);
    
                            if Args.Verbosity > 0, fprintf('%d saturated pixels cutted\n',AboveThresh); end
    %%%%%%%%%%%%%%%%%%%%%%  make an ADU and mask ADU images (for a single
    %%%%%%%%%%%%%%%%%%%%%%  exposure observation only)
    
    if Args.Exposure(1) == 1
        if ADUCamera
            LowGain = [];                             % chosen by counts2ADU from the high-gain value, as in the camera
        else
            LowGain = ImageSrcNoise > GainThreshE;    % if the signal is above the threshold, use low gain
        end
        % e- to ADU with the gain of each pixel, the bias and the read noise added after the
        % gain (only the part the image does not already have); without NoisePoisson the
        % image holds the expected counts, and no ADU noise is added either.
        % The ADU images are transposed to the orientation of the output AstroImage
        ADUArgs = {'ReadNoiseE', Args.NoisePoisson .* sqrt(VarRead), 'Format', lower(Args.ADUFormat), ...
                   'GainThresh', Args.GainThresh};
        if ~isempty(Args.Bias)
            ADUArgs = [ADUArgs, {'Bias', Args.Bias}];
        end
        if ~Args.NoisePoisson
            ADUArgs = [ADUArgs, {'ReadNoiseADU', [0 0]}];
        elseif ~isempty(Args.ReadNoiseADU)
            ADUArgs = [ADUArgs, {'ReadNoiseADU', Args.ReadNoiseADU}];
        end
        switch lower(Args.ADUOutput)
            case 'raw'          % all pixels in each gain ('decimal': the gain flag set accordingly)
                [ADUHigh, ADUInfo] = ultrasat.counts2ADU(ImageSrcNoise, false, ADUArgs{:}, 'IncludeGainBit', ~ADUCamera);
                ADULow             = ultrasat.counts2ADU(ImageSrcNoise, true,  ADUArgs{:}, 'IncludeGainBit', ~ADUCamera);
                ImageSrcNoiseADU   = cat(3, ADUHigh', ADULow');
                clear ADUHigh ADULow
            case 'production'   % ADU without the gain bit + a separate gain map
                [ADUImage, ADUInfo] = ultrasat.counts2ADU(ImageSrcNoise, LowGain, ADUArgs{:}, ...
                                                          'IncludeGainBit', false);
                ImageSrcNoiseADU = cat(3, ADUImage', int16(ADUInfo.LowGain)');
                clear ADUImage
            otherwise           % 14-bit words, the gain chosen per pixel by the threshold in the gain bit
                [ADUImage, ADUInfo] = ultrasat.counts2ADU(ImageSrcNoise, LowGain, ADUArgs{:});
                ImageSrcNoiseADU = ADUImage';
                clear ADUImage
        end
        if Args.ADUElectrons
            ImageADUElectrons = electronsFromADU(ImageSrcNoiseADU, ADUInfo, Args.ADUOutput);
        end
    else
        if Args.Verbosity > 0, fprintf('NOTE: the ADU image is not produced once multiple exposures are modelled..\n'); end
    end

    %%%%%%%%%%%%%%%%%%%%%%  output: a) an AstroImage object with filled image, header, and PSF properties  
    %%%%%%%%%%%%%%%%%%%%%%          b) a FITS image c) a native (RAW) format image 
    
                            if Args.Verbosity > 0, fprintf('Compiling output structures and writing files..\n'); drawnow('update'); end
                            T0 = tic;
    
    % compile a catalog table; PSF_DX, PSF_DY: the offset of each source's PSF center from its
    % stamp center [pix] (Args.PSFCenter), the source being injected at X - PSF_DX, Y - PSF_DY
    Cat = [CatX CatY CatFlux InMag MagU CrudeSNR RA DEC PSFShift PSFUnc PSFFlag];
    
    OutCat = AstroCatalog({Cat},'ColNames',{'X', 'Y', 'Counts/s', 'InMAG', 'MagU', 'SNR', 'RA','Dec', ...
                                            'PSF_DX', 'PSF_DY', 'PSF_UNC', 'PSF_FLAG'}, 'HDU', 1);
        
    % make an AstroImage (note, the images are to be transposed!)
    usimImage = AstroImage( {ImageSrcNoise'} ,'Back', {BackMean'}, 'Var', {ImageVar'});
    usimImage.CatData = OutCat;
    if ~isempty(PSFWidths)
        usimImage.UserData.PSFWidths = PSFWidths;
    end

    % save the final source PSFs into an AstroPSF array and attach it to
    % the resulting AstroImage object, if the source number is not too large
    if KeepPSF && NumSrc > 0
        AP = psfObject(PSF, Args.ImRes);
        usimImage.PSFData = AP;
    elseif NumSrc > 0
        if Args.Verbosity > 0, fprintf('NOTE: the number of input sources is too large to record each of their PSFs..\n'); end
    end
    
    % add the WCS data to the AstroImage object:
    usimImage.WCS = SimWCS;

    AH = usimImage.WCS.wcs2header;       % make a header from the WCS
    usimImage.HeaderData.Data = AH.Data; % add the header data to the AstroImage

    % add some more keywords and values to the image header:
    DateObs = Args.DateObs;   % NB: by default not a real observation time, a placeholder
    usimImage.setKeyVal('EXPTIME',Exposure);
    usimImage.setKeyVal('DATEOBS',DateObs);

    % additional header keywords, matching the real camera's own FITS header (e.g.
    % 20251112_131706_pixel_injection_A_LOW.fits) where derivable from usim.m's own
    % simulation parameters; keywords with no simulated equivalent (camera hardware IDs,
    % raw timestamps, readout-order/mosaic-placement metadata) are still added, with a
    % placeholder value and a comment flagging them as not yet computed, so downstream
    % code can already rely on the keyword's presence.
    % celestial.time.date2jd (via str2date) needs 'yyyy-mm-dd HH:MM:SS.FFF' (a space, not
    % 'T', and an explicit fractional-seconds part), not DateObs' ISO-8601 'T' format
    MjdBeg  = celestial.time.date2jd([strrep(DateObs,'T',' ') '.000'], 'MJD');
    MjdEnd  = MjdBeg + Exposure/86400;
    NowIso  = celestial.time.get_atime([],0,0).ISO;

    HeaderRows = { ...
        'DATE',     NowIso,       'HDU create date/time (ISO-8601, UTC)'; ...
        'TIMESYS',  'UTC',        'time scale of the time-related keywords'; ...
        'TIMEUNIT', 's',          'time unit of the time-related keywords'; ...
        'XPOSURE',  Exposure,     'exposure duration [s]'; ...
        'TELAPSE',  Exposure,     'time elapsed between observation start and end [s] (assumes no inter-exposure dead time, not modeled)'; ...
        'MJD-BEG',  MjdBeg,       'start time of data acquisition'; ...
        'MJD-END',  MjdEnd,       'end time of data acquisition'; ...
        'MJDREF',   0,            'reference time'; ...
        'BUNIT',    'electron',   'physical unit of the image data'; ...
        'SEGMENT',  Args.Tile,    'camera segment'; ...
        'SEGFRAME', 'sensor',     'coordinate frame of the image (mosaic/sensor)'; ...
        'PIXSIZE',  PixelSizeMm,  'width of a pixel (mm)'; ...
        'RAW',      'F',          'dummy rows and columns are included (not modeled in simulation)'; ...
        'GCHANNEL', '',           'gain channel mode: LOW/HIGH/THRESH/BOTH (n/a, this image is not gain/ADU-encoded)'; ...
        'GTHRESH',  '',           'gain threshold used for THRESH mode (n/a, this image is not gain/ADU-encoded)'; ...
        'INDEX',    0,            'sequential image index (not computed for a single simulated frame)'; ...
        'TIMECAM',  0,            'integer timestamp from camera (no simulated equivalent)'; ...
        'UUIDIMG',  '',           'unique image ID (no simulated equivalent)'; ...
        'ID-SEG',   '',           'camera segment ID (no simulated equivalent)'; ...
        'VER-GSS',  '',           'GSS version (no simulated equivalent)'; ...
        'SEGPOSX',  '',           'mosaic X position of this segment (not yet computed)'; ...
        'SEGPOSY',  '',           'mosaic Y position of this segment (not yet computed)'; ...
        'SEGPOSL',  '',           'left edge, mosaic coordinate (not yet computed)'; ...
        'SEGPOSR',  '',           'right edge, mosaic coordinate (not yet computed)'; ...
        'SEGPOSB',  '',           'bottom edge, mosaic coordinate (not yet computed)'; ...
        'SEGPOST',  '',           'top edge, mosaic coordinate (not yet computed)'; ...
        'PIXORIG',  '',           'location of the first readout pixel (not yet computed)'; ...
        'ROWDIR',   '',           'direction of the first readout row (not yet computed)'; ...
        'STARTROW', '',           'start readout row index (not yet computed)'; ...
        'ENDROW',   '',           'end readout row index (not yet computed)'; ...
        'STARTCOL', '',           'start readout column index (not yet computed)'; ...
        'ENDCOL',   '',           'end readout column index (not yet computed)'; ...
        };
    % the simulated background and detector model
    if isa(Args.LowCountNonLin,'function_handle')
        NonLinName = func2str(Args.LowCountNonLin);
    else
        NonLinName = 'none';
    end
    if RNIsMap
        RNHeader = sqrt(mean(Args.ReadNoise.^2,'all'));
    else
        RNHeader = Args.ReadNoise;
    end
    SimRows = { ...
        'ZODIMODE', ternaryStr(isnumeric(Args.Zodi),'const','model'), 'zodiacal light: given rate or ultrasat.zodiac_bck'; ...
        'ZODIRATE', Args.NoiseZody  * ZodiRate,       'zodiacal light rate [e-/pix/s]'; ...
        'CHERRATE', Args.NoiseCher  * Args.Cherenkov, 'Cherenkov background rate [e-/pix/s]'; ...
        'STRAYRAT', Args.NoiseStray * Args.Stray,     'stray light rate [e-/pix/s]'; ...
        'DARKRATE', Args.NoiseDark  * mean(Args.DarkCurrent,'all'), 'dark current [e-/pix/s], mean of a map'; ...
        'DARKMAP',  ternaryStr(DarkIsMap,'T','F'),    'the dark current is a per-pixel map'; ...
        'RDNOISE',  RNHeader,                         'read-out noise [e-/pix/frame], rms of a map'; ...
        'RDNMAP',   ternaryStr(RNIsMap,'T','F'),      'the read-out noise is a per-pixel map'; ...
        'XTALKVAR', Args.NoiseCross * Args.CrossTalk, 'cross-talk noise variance per frame [e-^2/pix]'; ...
        'NONLIN',   NonLinName,                       'low-count non-linearity function'; ...
        'NONLINPA', mat2str(Args.LowCountNonLinPar),  'low-count non-linearity parameters'; ...
        'VIGNET',   Args.Vignetting,                  'vignetting: none or the obscuration map'; ...
        'EXTLAW',   upper(Args.ExtLaw),               'extinction law applied to the sources'; ...
        'EXTRV',    Args.Rv,                          'R_V of the extinction law'; ...
        'PSFCENT',  Args.PSFCenter,                   'PSF point on the catalog position: centroid/core/none'; ...
        };
    if strcmp(Args.PSFCenter, 'core')
        SimRows(end+1,:) = {'PSFCWIN', Args.PSFCenterWindow, 'sigma of the PSF core window [pix]'};
    end
    % the lab PSF DB and the sources with uncertain PSFs (issue #1486)
    [~, PSFLibName, PSFLibExt] = fileparts(PSF_db);
    NUnc = nnz(PSFFlag > 0);
    SimRows = [SimRows; { ...
        'PSFLIB',  [PSFLibName PSFLibExt],                'lab PSF DB file'; ...
        'PSFSTAT', ternaryStr(isempty(PSFStatus),'none','map'), 'PSF DB status map of uncertain PSFs (#1486)'; ...
        'PSFNUNC', NUnc,                                  'sources with PSF_FLAG > 0'; ...
        'PSFFUNC', NUnc ./ max(numel(PSFFlag),1),         'share of the sources with PSF_FLAG > 0'}];
    if NUnc > 0
        RUnc = min(SrcRad(PSFFlag > 0));
        SimRows(end+1,:) = {'PSFRUNC', RUnc, 'smallest field radius of a source with PSF_FLAG > 0 [deg]'};
        PSFNote = {'COMMENT', sprintf('%.2g%% of the sources use uncertain PSFs (field radius > %.1f deg)', ...
                              100 .* NUnc ./ numel(PSFFlag), floor(10 .* RUnc) ./ 10), ''};
    else
        PSFNote = cell(0,3);
    end
    if ~isempty(ZodiMagV)
        SimRows(end+1,:) = {'ZODIMAGV', ZodiMagV, 'zodiacal V surface brightness at tile centre [mag/arcsec^2]'};
    end
    SimRows(end+1,:) = {'ADDSRC', ternaryStr(~isempty(Args.AddSrcImage),'T','F'), ...
                        'a saved source image was added (AddSrcImage)'};
    if ~isempty(Args.AddSrcImage)
        SimRows(end+1,:) = {'ADDSRCF', AddSrcName(1:min(end,68)), 'the added source image'};
    end
    if ~isempty(AddSrcCat)
        SimRows(end+1,:) = {'ADDSRCAT', AddSrcCat, 'the catalog of the added source image'};
    end
    if ~isempty(Args.Seed)
        SimRows(end+1,:) = {'SIMSEED', mat2str(Args.Seed), 'random number generator seed'};
    end
    if ~isempty(ExtraHeader)
        ADUKeys = {'BIASHI'; 'BIASLO'; 'BIASMAP'; 'RDNADUHI'; 'RDNADULO'; 'BIASTEMP'; 'ADUFMT'; 'FROMADU'; 'GAINHI'; 'GAINLO'};   % ultrasat.counts2ADU, the ADU headers
        Dup = intersect(upper(ExtraHeader(:,1)), upper([HeaderRows(:,1); SimRows(:,1); ADUKeys; usimImage.HeaderData.Data(:,1)]));
        if ~isempty(Dup)
            error('ExtraHeader repeats keywords that usim writes itself: %s, exiting..', strjoin(Dup, ', '));
        end
    end
    usimImage.HeaderData.insertKey([HeaderRows; SimRows; PSFNote; ExtraHeader]);

    % the source catalog and the background table
    if WriteCat
        Pix  = sub2ind([ImageSizeX ImageSizeY], min(max(round(CatX),1),ImageSizeX), min(max(round(CatY),1),ImageSizeY));
        [~, Zone] = min( abs(min(SrcRad, Rad(end)) - Rad), [], 2);       % the radial zone filter, as in the chunk loop
        OutMagU = MagU;
        OutSNR  = CrudeSNR;
        if ~Args.CalculateULTRASATMag
            OutMagU(:) = NaN;
        end
        if ~Args.CalculateCrudeSNR
            OutSNR(:)  = NaN;
        end
        [SrcTable, FiltKeys] = sourceTable(InRow, RA, DEC, [CatX CatY SrcRad], InMag, FiltFam, Filter, InEbv, SpecNum, SpecPar, ...
                                           OutMagU, Zone, CatFlux, CatFlux .* Exposure .* SrcShare(:,2), SrcShare(:,1), ...
                                           BackMean(Pix), OutSNR, PSFShift, PSFUnc, PSFFlag);
        [BackTable, BackKeys] = backgroundTable([Args.NoiseZody*ZodiRate, Args.NoiseCher*Args.Cherenkov, Args.NoiseStray*Args.Stray], ...
                                           Args.NoiseDark .* DarkRate, VigBkg .* Flat, BackMean, ...
                                           mean(ReadNoise.^2,'all'), Args.NoiseCross .* Args.CrossTalk, Args.Exposure);
        SrcKeys = [{'EXPTIME',  Exposure,         '[s] total exposure'; ...
                    'NEXP',     Args.Exposure(1), 'number of exposures'; ...
                    'SPECTYPE', SpecModel,        'kind of the input spectra'; ...
                    'SNRMETH',  Args.SNRMethod,   'how SNR is computed (SNRMethod of usim)'}; FiltKeys; ...
                   arrayfun(@(K) sprintf('SPEC%d',K), (1:numel(SpecNames))', 'UniformOutput',false), SpecNames(:), ...
                   repmat({'name of the spectrum with this SpecNum'}, numel(SpecNames), 1)];
        if ~isempty(Args.ExtProfileType)
            SrcKeys(end+1,:) = {'EXTPROF', Args.ExtProfileType, 'profile of the extended objects'};
        end
        ultrasat.writeSimCatalog(CatFile, SrcTable, BackTable, 'Header',usimImage.HeaderData.Data, ...
                                 'SourceKeys',SrcKeys, 'BackgroundKeys',BackKeys);
    end

    % write the image to a FITS file 
    % if you do not wish to write any files, use 'OutType','none'
    if WriteFiles

        % save the AstroImage object in a .mat file for a future usage (if requested):
        if Args.SaveMatFile 
            OutObjName = [OutBase '.mat'];
            save(OutObjName,'usimImage','-v7.3');
        end
                
        if Args.SaveImage
            OutFITSName = ['!' OutBase OutExt];
            FITS.write(usimImage.Image, OutFITSName, 'Header',usimImage.HeaderData.Data,...
                        'DataType','single', 'Append',false,'OverWrite',true,'WriteTime',true);
        end

        if Args.Exposure(1) == 1 % the ADU image is put out only when we model 1 exposure
            % a copy of the main image header, with the keywords that describe this
            % file's own per-pixel gain-selected ADU encoding (n/a on the main,
            % un-gain-encoded counts image) filled in for real
            OutRoot = ['!' RawBase];
            if ADUCamera
                GThreshold = Args.GainThresh;   % [ADU]
            else
                GThreshold = GainThreshE;       % [e-]
            end
            switch lower(Args.ADUOutput)
                case 'raw'
                    Suffix = {'_ADU_HI', '_ADU_LO'};
                    Vals   = {{'adu','HIGH',''}, {'adu','LOW',''}};
                    Type   = {'int16', 'int16'};
                case 'production'
                    Suffix = {'_ADU', '_GAIN'};
                    Vals   = {{'adu','THRESHOLD',GThreshold}, {'','THRESHOLD',GThreshold}};
                    Type   = {'int16', 'int8'};      % 'int8' is written as BITPIX 8 (unsigned bytes)
                otherwise
                    Suffix = {'_ADU'};
                    Vals   = {{'adu','THRESHOLD',GThreshold}};
                    Type   = {'int16'};
            end
            if ~isempty(Args.FileName) && ~strcmp(RawBase, OutBase)   % the raw-level name: no _ADU, the second file keeps its tag
                Suffix = strrep(Suffix, '_ADU', '');
            end
            if ADUCamera && strcmpi(Args.ADUOutput, 'production')
                Suffix = Suffix(1);     % the gain map is an extension of the ADU file
            end
            for Ip = 1:numel(Suffix)
                AduHeader = usimImage.HeaderData.copy();
                AduHeader.replaceVal({'BUNIT','GCHANNEL','GTHRESH'}, Vals{Ip});
                AduHeader.insertKey(ADUInfo.Header);
                if ADUCamera && ~strcmpi(Args.ADUOutput, 'threshold')
                    if strcmpi(Args.ADUOutput, 'production')
                        Channel = ImageSrcNoiseADU(:,:,2);
                    else
                        Channel = Ip - 1;       % 'raw': all high, all low
                    end
                    ultrasat.writeADU([RawBase Suffix{Ip} OutExt], ImageSrcNoiseADU(:,:,Ip), Channel, 'Header',AduHeader.Data);
                else
                    FITS.write(ImageSrcNoiseADU(:,:,Ip), [OutRoot Suffix{Ip} OutExt], 'Header',AduHeader.Data, ...
                               'DataType',Type{Ip}, 'Append',false,'OverWrite',true,'WriteTime',true);
                end
            end
            % the ADU image(s) converted back to electrons, with the bias
            if Args.ADUElectrons
                if strcmpi(Args.ADUOutput, 'raw')
                    Suffix = {'_ADU_HI_E', '_ADU_LO_E'};
                else
                    Suffix = {'_ADU_E'};
                end
                for Ip = 1:numel(Suffix)
                    AduHeader = usimImage.HeaderData.copy();
                    AduHeader.replaceVal({'GCHANNEL','GTHRESH'}, Vals{Ip}(2:3));
                    AduHeader.insertKey([ADUInfo.Header; { ...
                        'FROMADU', 1,               'e- from the ADU image, bias not subtracted'; ...
                        'GAINHI',  ADUInfo.Gain(1), 'high gain [ADU/e-]'; ...
                        'GAINLO',  ADUInfo.Gain(2), 'low gain [ADU/e-]'}]);
                    FITS.write(ImageADUElectrons(:,:,Ip), ['!' OutBase Suffix{Ip} OutExt], 'Header',AduHeader.Data, ...
                               'DataType','single', 'Append',false,'OverWrite',true,'WriteTime',true);
                end
            end
        end
               
        % make a text file with the input catalog:
        if Args.SaveTextCat
            OutTxtName = [OutBase '_InCat.txt'];
            fileID = fopen(OutTxtName,'w'); 
            fprintf(fileID,'# DetX DetY CPS InMag MagU CrudeSNR RA DEC\n');
            fprintf(fileID,'%7.1f %7.1f %5.2f %.2f %.2f %.2f %.4f %.4f\n',Cat(:,1:8)');   % the columns of the line above
            fclose(fileID);
        end
        
        % an accompanying region file: 
        OutRegName  = [OutBase '.reg'];
        DS9_new.regionWrite([CatX CatY],'FileName',OutRegName,'Color','blue','Marker','b','Size',1,'Width',4,...
                            'Precision','%.2f','PrintIndividualProp',0); 
        
        % optional region files for various parts of the source distribution (these can be also extracted later from *_Catalog.fits):
        if Args.SaveRegionsBySourceMag
            idx = Cat(:,4) > 24.5 & Cat(:,4) < 25.5;      % faintest sources
            CatFaint = Cat(idx,:);  
            OutRegName  = [OutBase 'faint.reg'];
            DS9_new.regionWrite([CatFaint(:,1) CatFaint(:,2)],'FileName',OutRegName,'Color','blue','Marker','o','Size',1,'Width',4,...
                                 'Precision','%.2f','PrintIndividualProp',0);     
          
            idx = Cat(:,4) > 23.5 & Cat(:,4) < 24.5;      % medium brightness sources 
            CatMed = Cat(idx,:);  
            OutRegName  = [OutBase 'medium.reg'];
            DS9_new.regionWrite([CatMed(:,1) CatMed(:,2)],'FileName',OutRegName,'Color','green','Marker','o','Size',1,'Width',4,...
                                 'Precision','%.2f','PrintIndividualProp',0);
            
            idx = Cat(:,4) > 22.5 & Cat(:,4) < 23.5;      % bright sources 
            CatBright = Cat(idx,:);  
            OutRegName  = [OutBase 'bright.reg'];
            DS9_new.regionWrite([CatBright(:,1) CatBright(:,2)],'FileName',OutRegName,'Color','cyan','Marker','b','Size',1,'Width',4,...
                                'Precision','%.2f','PrintIndividualProp',0);     
        end
        
    end
    %%%%%%%%%%%%%%%%%%%%    
                    T0 = reportTime(Args.Verbosity, T0); %#ok<NASGU>
                    if Args.Verbosity > 0
                        cprintf('hyper','Simulation completed in %.1f s\n', toc(Tstart));
                    end
                                     
end



%%%%%
%%%%% internal functions (to be replaced later by ones from the core AstroPack set)
%%%%%




function Electrons = electronsFromADU(ADU, Info, ADUOutput)
    % convert the ADU image(s) of usim back to electrons; the bias is not subtracted
    % Input  : - the ADU output of usim, in the image orientation (rows = Y)
    %          - the second output of ultrasat.counts2ADU, in the internal orientation (X, Y)
    %          - 'ADUOutput' of usim
    % Output : - [e-] image; a cube [HI LO] for ADUOutput = 'raw'
    % Author : A.M. Krassilchtchikov (Dec 2026)
    if strcmpi(ADUOutput, 'raw')
        GainMask = cat(3, false(size(ADU,1), size(ADU,2)), true(size(ADU,1), size(ADU,2)));
    else
        ADU      = ADU(:,:,1);
        GainMask = Info.LowGain.';
    end
    [~, Electrons] = ultrasat.ADU2e(ADU, 'Format',Info.Format, 'GainMask',GainMask, 'Bias',[0 0], ...
                                    'HighGain',Info.Gain(1), 'LowGain',Info.Gain(2));
end

function Share = tileShare(Stamps, XY, Scaling, Weight)
    % The part of each source that is in the image of the tile
    % Input  : - the source stamps in the internal orientation (X, Y): a cube or a cell array
    %          - [X Y] of the stamp centres [pix]
    %          - oversampling of the stamps
    %          - the factor of the source counts in each pixel (flat field x vignetting), (X, Y)
    % Output : - [NumSrc 2]: the share of the stamp on the tile; the sum of the stamp times Weight
    % Author : A.M. Krassilchtchikov (Dec 2026)
    NumSrc = size(XY,1);
    Share  = zeros(NumSrc,2);
    for Isrc = 1:NumSrc
        if iscell(Stamps)
            Stamp = Stamps{Isrc};
        else
            Stamp = Stamps(:,:,Isrc);
        end
        % the oversampled pixels of the stamp, placed as in imUtil.art.addSources
        CornEx = Scaling.*(XY(Isrc,:) - 0.5) + 0.5 - (size(Stamp) - 1)./2;
        Corn   = round(CornEx);
        PixX   = ceil((Corn(1) + (0:size(Stamp,1)-1)) ./ Scaling);
        PixY   = ceil((Corn(2) + (0:size(Stamp,2)-1)) ./ Scaling);
        InX    = PixX >= 1 & PixX <= size(Weight,1);
        InY    = PixY >= 1 & PixY <= size(Weight,2);
        if ~(all(InX) && all(InY)) && any(CornEx ~= Corn)   % cut by the tile edge: the remaining shift matters
            Total = sum(Stamp, 'all');
            Stamp = imUtil.trans.shift_lanczos(Stamp, fliplr(CornEx - Corn));
            Stamp = Stamp .* (Total ./ sum(Stamp, 'all'));
        end
        Cut           = Stamp(InX,InY);
        Share(Isrc,1) = sum(Cut, 'all') ./ sum(Stamp, 'all');
        Share(Isrc,2) = sum(Cut .* Weight(PixX(InX),PixY(InY)), 'all');
    end
end

function [SpecNum, SpecPar, Names, Model] = spectrumColumns(Spec, SpecType, NumSrc, InRow)
    % The spectrum of each source for the output catalog
    % Input  : - 'Spec' and 'SpecType' of usim, the number of sources, their rows in the input lists
    % Output : - the number of the spectrum: of its name in Names, or (no names) of the input spectrum;
    %            0 for the models with parameters
    %          - [NumSrc 2] the parameters of the models, NaN if none
    %          - the names of the spectra (ObjName of the AstroSpec objects), {} if not all have names
    %          - the kind of the spectra
    % Author : A.M. Krassilchtchikov (Dec 2026)
    SpecNum = zeros(NumSrc,1);
    SpecPar = NaN(NumSrc,2);
    Names   = {};
    Model   = upper(SpecType);
    if isa(Spec,'AstroSpec')
        Model = 'AstroSpec';
        [Names, ~, Num] = unique(cellstr(string({Spec.ObjName})), 'stable');
        if any(strcmp(Names,'')) || numel(Names) > 9999
            Names = {};
            Num   = InRow;
            if isscalar(Spec)
                Num = 1;
            end
        end
        SpecNum(:) = Num;
    else
        switch lower(SpecType)
            case 'tab'
                SpecNum = InRow;
            case {'bb','pl'}
                SpecPar(:,1) = Spec(:);
            otherwise     % 'pickles', 'phoenix'
                SpecPar = Spec(:,1:2) .* ones(NumSrc,2);
        end
    end
end

function [T, FiltKeys] = sourceTable(InRow, RA, Dec, XYR, InMag, FiltFam, Filter, Ebv, SpecNum, SpecPar, ...
                                     MagU, Zone, CountRate, Electrons, TileFrac, Back, SNR, PSFShift, PSFUnc, PSFFlag)
    % The table SOURCES of the output catalog and the header keywords with the names of the input filters
    % Author : A.M. Krassilchtchikov (Dec 2026)
    FiltName = {};
    FiltNum  = zeros(0,1);
    if ~isempty(InRow)
        [FiltName, ~, FiltNum] = unique(regexprep(strcat(FiltFam, '/', Filter), '/$', ''), 'stable');
    end
    Nfilt    = numel(FiltName);
    FiltKeys = [arrayfun(@(K) sprintf('FILT%d',K), (1:Nfilt)', 'UniformOutput',false), FiltName(:), ...
                repmat({'the filter with this FiltNum'}, Nfilt, 1)];
    Def = { ... % column, values, unit, description
        'InRow',     int32(InRow),         '',         'row of the source in the input lists'; ...
        'RA',        RA,                   'deg',      'right ascension'; ...
        'Dec',       Dec,                  'deg',      'declination'; ...
        'X',         single(XYR(:,1)),     'pix',      'position on the tile'; ...
        'Y',         single(XYR(:,2)),     'pix',      'position on the tile'; ...
        'FieldRad',  single(XYR(:,3)),     'deg',      'distance from the inner corner of the tile'; ...
        'InMag',     single(InMag),        'mag',      'input magnitude, before extinction'; ...
        'FiltNum',   int16(FiltNum(:)),    '',         'filter of InMag: its name is in FILTn'; ...
        'Ebv',       single(Ebv),          'mag',      'E(B-V) applied to the source'; ...
        'SpecNum',   int32(SpecNum),       '',         'spectrum: name in SPECn or input number'; ...
        'SpecPar1',  single(SpecPar(:,1)), '',         'Teff [K]; power-law index for PL'; ...
        'SpecPar2',  single(SpecPar(:,2)), '',         'log(g) (Pickles, Phoenix)'; ...
        'MagU',      single(MagU),         'mag',      'ULTRASAT AB magnitude, with extinction'; ...
        'FiltZone',  int16(Zone),          '',         'radial zone (1-25) of the filter of MagU'; ...
        'CountRate', single(CountRate),    'e-/s',     'before flat field and 2-D vignetting'; ...
        'Electrons', single(Electrons),    'e-',       'expected total in the image'; ...
        'TileFrac',  single(TileFrac),     '',         'share of the source image on the tile'; ...
        'Back',      single(Back),         'e-/pix',   'expected background at the source'; ...
        'SNR',       single(SNR),          '',         'estimated S/N'; ...
        'PSF_DX',    single(PSFShift(:,1)), 'pix',     'PSF center offset (PSFCenter of usim)'; ...
        'PSF_DY',    single(PSFShift(:,2)), 'pix',     'PSF center offset (PSFCenter of usim)'; ...
        'PSF_UNC',   single(PSFUnc),       '',         'share of counts from uncertain lab PSFs'; ...
        'PSF_FLAG',  int16(PSFFlag),       '',         '0 good, 1 uncertain, 2 folded, 3 both'};
    T = definedTable(Def);
end

function [T, Keys] = backgroundTable(PhotRate, DarkRate, PhotFactor, BackMean, VarRead, VarCross, Exposure)
    % The table BACKGROUND of the output catalog and the header keywords with the names of its rows
    % Input  : - [zodiacal, Cherenkov, stray light] rates [e-/pix/s]
    %          - the dark current [e-/pix/s], a scalar or a map
    %          - the factor of the photon background in each pixel (flat field x vignetting)
    %          - the expected background image [e-/pix]
    %          - the mean variances of the read-out and the cross-talk noise of one exposure [e-^2/pix]
    %          - [number, duration] of the exposures
    % Author : A.M. Krassilchtchikov (Dec 2026)
    Names = {'zodiacal light'; 'Cherenkov'; 'stray light'; 'dark current'; 'read-out noise'; 'cross-talk noise'; 'total'};
    levels = @(M) double([mean(M,'all','double'), min(M,[],'all'), max(M,[],'all')]);
    Time  = prod(Exposure);
    Rate  = [PhotRate(:); mean(DarkRate,'all','double')];
    Level = [PhotRate(:) .* Time .* levels(PhotFactor); Time .* levels(DarkRate); zeros(2,3); levels(BackMean)];
    Var   = [Level(1:4,1); double([VarRead; VarCross]) .* Exposure(1)];
    Def = { ...
        'Component', int16((1:7)'),                        '',          'its name is in COMPn'; ...
        'Rate',      [Rate; NaN; NaN; sum(Rate)],          'e-/pix/s',  'input rate (mean of a map)'; ...
        'Mean',      Level(:,1),                           'e-/pix',    'expected level, mean of the tile'; ...
        'Min',       Level(:,2),                           'e-/pix',    'lowest pixel'; ...
        'Max',       Level(:,3),                           'e-/pix',    'highest pixel'; ...
        'Variance',  [Var; sum(Var)],                      'e-^2/pix',  'noise variance, mean of the tile'};
    T    = definedTable(Def);
    Keys = [arrayfun(@(K) sprintf('COMP%d',K), (1:7)', 'UniformOutput',false), Names, repmat({'name of this Component'}, 7, 1); ...
            {'EXPTIME', Time, '[s] total exposure'; 'NEXP', Exposure(1), 'number of exposures'}];
end

function T = definedTable(Def)
    % a table from a cell array of columns: name, values, unit, description
    T = table(Def{:,2}, 'VariableNames', Def(:,1)');
    T.Properties.VariableUnits        = Def(:,3)';
    T.Properties.VariableDescriptions = Def(:,4)';
end

function [OutBase, OutExt, RawBase] = outputNames(Args)
    % the output file names without extension: of the image (and the files named after it)
    % and of the ADU image(s); OutExt is the extension of the image files
    if isempty(Args.FileName)
        OutBase = sprintf('%s/%s_tile%s', Args.OutDir, Args.OutName, Args.Tile);
        RawBase = OutBase;
        OutExt  = '.fits';
    else
        FN = Args.FileName;
        if ~isa(FN, 'AstroFileName') || ~isscalar(FN) || FN.nFiles > 1
            error('FileName must be one AstroFileName object with at most one file, exiting..');
        end
        Over = {};
        if FN.nFiles == 0   % no Time: the observation start
            Over = [Over, {'Time', string(datestr(datenum(Args.DateObs, 'yyyy-mm-ddTHH:MM:SS'), 'yyyymmdd.HHMMSS.FFF'))}];
        end
        if isempty(FN.CCDID)
            Over = [Over, {'CCDID', string(Args.Tile)}];
        elseif ~strcmpi(string(FN.CCDID), string(Args.Tile))
            error('FileName.CCDID (%s) is not the Tile (%s), exiting..', string(FN.CCDID), Args.Tile);
        end
        OutExt  = ['.' char(FN.FileType)];
        Name    = char(FN.genFile(1, Over{:}));
        RawName = char(FN.genFile(1, Over{:}, 'Level', "raw"));
        OutBase = fullfile(Args.OutDir, Name(1:end-numel(OutExt)));
        RawBase = fullfile(Args.OutDir, RawName(1:end-numel(OutExt)));
    end
end

function [Image, JPSF, Widths, Shift] = injectArtSrc (X, Y, CPS, SizeX, SizeY, PSF, Args)
    % Make an artificial image with rotated and jitter-blurred source PSFs injected to the catalog positions     
    % Package: imUtil.art
    % Description: Make an artificial image with rotated and jitter-blurred source PSFs injected to the catalog positions
    % Input:   - X, Y, CPS      : pixel coordinates and countrates of the sources
    %          - SizeX, SizeY   : pixel sizes of the image containing the source PSFs
    %          - PSF            : either a single 2D PSF for all the object or 
    %                             a 3D array of individual PSFs
    %          * ...,key,val,...
    %          'PSFScaling'     - Image pixel size / PSF pixel size ratio
    %          'RotatePSF'      - PSF rotation angle, either a single value
    %                             for all the sources or a vector of angles
    %          'PerSourceRotation' - if true, rotate each stamp by its own angle on a
    %                             padded canvas cropped back to one common size, so that
    %                             stamps rotated by different angles fit one array
    %          'Jitter'         - apply PSF blurring due to the S/C jitter  
    %          'JitterPar'      - [SigmaX0 SigmaY0 Rotation] jitter amplitudes [arcsec]
    %          'JitterExposure' - single-exposure duration [s] for the jitter blur
    %          'AxisXY'         - [X Y] of the telescope axis on the tile (the roll axis)
    %          'Method'         - source injection method: 'direct' or 'stampcube'.
    %                             See the Args.Inj comment in usim.m for the measured speed/accuracy
    %                             trade-off between 'direct' (default) and 'stampcube'.
    %          'MeasurePSF'     - whether to measure PSF flux containment and pseudo-FWHM (diagnostics)
    %          'PSFCenter'      - the point of each final PSF put on the source position: 'centroid',
    %                             'core' (imUtil.psf.stampCenter) or 'none' (the stamp center)
    %          'PSFCenterWindow' - sigma of the 'core' window [image pixels]
    %          
    % Output : - Image: a 2D array containing the resulting source image 
    %          - JPSF:  a 2+1 D array of rotated and jittered source PSFs
    %          - Widths: [NumSrc 2] = [R50 FWHM] of each final PSF in IMAGE pixels, with
    %                    'MeasurePSF'; [] otherwise. R50 is the 50% encircled-flux radius
    %                    (imUtil.psf.quantileRadius), FWHM the geometric mean
    %                    sqrt(wX*wY) of imUtil.psf.pseudoFWHM's X and Y widths -- equal to
    %                    the FWHM for a round PSF, and the equal-area width otherwise
    %          - Shift: [NumSrc 2] = [X Y] offset of each final PSF's center from its stamp center
    %                   in IMAGE pixels; each source is injected at [X Y] - Shift. Zeros for
    %                   'PSFCenter' = 'none'
    %            
    % Tested : Matlab R2020b
    % Author : A.M. Krassilchtchikov et al. (Feb 2023)
    % Example: [Image, JPSF] = imUtil.art.injectArtSrc (X, Y, CPS, SizeX, SizeY, PSF,...
    %                                        'PSFScaling',5,'RotatePSF',-90,'Jitter',1);
    arguments        
        X
        Y
        CPS
        SizeX
        SizeY
        PSF 
        Args.PSFScaling     =    1;       % Image/PSF pixel size ratio
        Args.RotatePSF      =    0;       % PSF stamp rotation angle
        Args.PerSourceRotation = false;   % rotate each stamp by its own angle (pad + crop)
        Args.Jitter         =    0;       % PSF blurring due to the S/C jitter
        Args.JitterPar      = [2 2 10];   % [SigmaX0 SigmaY0 Rotation] [arcsec]
        Args.JitterExposure =  300;       % [s]
        Args.AxisXY         = [0 0];      % [X Y] of the telescope axis on the tile
        Args.Method         =   'direct'; % injection method: 'direct' or 'stampcube'
        Args.MeasurePSF     =    false;   % measure PSF flux containment and pseudo-FWHM        
        Args.PSFCenter      = 'none';     % the point of the final PSF on the source position
        Args.PSFCenterWindow =   1.5;     % sigma of the 'core' window [image pixels]
    end
    % create an impty image of the given size
    Image0 = repmat(0, SizeX, SizeY);

    % get the number of sources and produce a source "catalog" array
    NumSrc = size(CPS,1);    
    Cat = [X Y CPS];

    % consistency checks
    if size(X,1) ~= size(Y,1) || size(X,1) ~= NumSrc
        error('Input sizes inconsistent in injectArtSrc, exiting..');
    end

    % rotate the PSFs if needed 
    %
    % the rotation does not conserve the flux, thus also need to renormalize
    % NB: with 'loose' the size of a rotated stamp depends on the rotation angle,
    % varying between Nx x Ny and sqrt(2) * Nx x sqrt(2) * Ny
    if Args.PerSourceRotation   % an individual angle for each source (AstroPack issue #1424)
        % pad each stamp to its diagonal and rotate with 'crop': all the stamps keep one
        % size, and no part of a rotated stamp is cut off
        if numel(Args.RotatePSF) ~= NumSrc
            error('injectArtSrc: RotatePSF must hold one angle per source, exiting..');
        end
        [Ny0, Nx0, ~] = size(PSF);
        Diag = hypot(Ny0, Nx0);
        Pad  = [ceil((Diag-Ny0)/2) ceil((Diag-Nx0)/2)] + 1;
        RotPSF = zeros(Ny0+2*Pad(1), Nx0+2*Pad(2), NumSrc);
        for Isrc = 1:1:NumSrc
            RotPSF(:,:,Isrc) = imrotate(padarray(PSF(:,:,Isrc), Pad), Args.RotatePSF(Isrc), 'bilinear', 'crop'); 
            RotPSF(:,:,Isrc) = RotPSF(:,:,Isrc) / sum ( RotPSF(:,:,Isrc), 'all' ); % rescale
        end
    elseif abs( Args.RotatePSF(1) ) < 1 || abs( Args.RotatePSF(1) - 360) < 1 % do nothing for small angles
        RotPSF = PSF;
    else                                % rotate all the PSFs by the same angle
        for Isrc = 1:1:NumSrc
            RotPSF(:,:,Isrc) = imrotate(PSF(:,:,Isrc), Args.RotatePSF(1), 'bilinear', 'loose'); 
            RotPSF(:,:,Isrc) = RotPSF(:,:,Isrc) / sum ( RotPSF(:,:,Isrc), 'all' ); % rescale
        end
    end
                
    % apply PSF blurring due to the S/C jitter; the roll term grows with the
    % distance from the telescope axis, so the positions are passed relative to it
    if Args.Jitter
        JPSF = ultrasat.jitter(RotPSF, [X-Args.AxisXY(1) Y-Args.AxisXY(2)], ...
                               'Exposure', Args.JitterExposure, 'SigmaX0', Args.JitterPar(1), ...
                               'SigmaY0', Args.JitterPar(2), 'Rotation', Args.JitterPar(3), ...
                               'Scaling', Args.PSFScaling);    
    else
        JPSF = RotPSF;
    end
    
    % measure the final PSF widths (if requested). NB: both imUtil.psf functions take the
    % stamp POSITIONALLY; the field radius, pixel scale and any plotting belong to the
    % caller (usim), which knows where the optical axis is on this tile
    Widths = [];
    if Args.MeasurePSF
        fprintf('Final PSF stamp size %.1f x %.1f image pixels\n', ...
                size(JPSF,1)./Args.PSFScaling, size(JPSF,2)./Args.PSFScaling);
        NumPSF = size(JPSF,3);   % 1 if a single PSF is shared by all the sources
        Widths = zeros(NumSrc,2);
        for Isrc = 1:1:NumSrc
            Stamp = JPSF(:,:,min(Isrc,NumPSF));
            Widths(Isrc,1) = imUtil.psf.quantileRadius(Stamp,'Level',0.5);
            [WidthX, WidthY] = imUtil.psf.pseudoFWHM(Stamp,'Level',0.5);
            Widths(Isrc,2) = sqrt(WidthX .* WidthY);
        end
        Widths = Widths ./ Args.PSFScaling;   % oversampled -> image pixels
    end

    % the center of each final PSF onto the source position (Args.PSFCenter, issue #1477): the
    % stamps stay as they are, and each source is injected at its position minus the offset of
    % its stamp's center, which the injection folds into its own sub-pixel shift of the stamp.
    % NB: X runs along the first array dimension here, as in the stamps
    Shift = zeros(NumSrc,2);
    if ~strcmp(Args.PSFCenter, 'none')
        [D1, D2] = imUtil.psf.stampCenter(JPSF, 'Method', Args.PSFCenter, ...
                                          'Window', Args.PSFCenterWindow, 'Oversample', Args.PSFScaling);
        Shift = [D1 D2] .* ones(NumSrc,1);   % one shared stamp: the same offset for all
        Shift(~isfinite(Shift)) = 0;
    end
    X = X - Shift(:,1);
    Y = Y - Shift(:,2);

    % PSF injection: inject all the rotated source PSFs into the blank image 
    switch lower(Args.Method)        
        case 'direct'
            Image = imUtil.art.addSources(Image0,JPSF.*reshape(CPS,1,1,NumSrc),...
                           [X Y],'Oversample',Args.PSFScaling,'Method','direct');

        case 'stampcube'
            % rotation and jitter are already applied to JPSF above; here only
            % downsample to detector resolution, sub-pixel center, and flux-scale
            % each source's stamp (imUtil.art.createSourceCube), then embed them
            % into the image with a single vectorized slice per source
            % (imUtil.art.addSources), avoiding the whole-tile imresize that
            % the 'direct' method performs.
            [CubePSF, XYInj] = imUtil.art.createSourceCube(JPSF, [X Y], CPS, ...
                                    'Oversample', Args.PSFScaling, 'RotAngle', [], ...
                                    'Recenter', true, 'RecenterMethod', 'lanczos');
            Image = imUtil.art.addSources(Image0, CubePSF, XYInj);

        otherwise
            error('Injection method not defined! Exiting..');
    end
end





function Mag = synPhotByFilter(Wave, Spec, IndFilt, FiltFamOf, FiltNameOf)
    % AB magnitudes of the spectra Spec [Nsrc Nwave] through their filters, with one
    % astro.spec.synthetic_phot call per filter (and per block of up to 2000 spectra).
    % IndFilt [Nsrc 1] is the filter index of each spectrum; FiltFamOf(I) returns the filter
    % family (or the filter object) of index I, FiltNameOf the filter name: a function
    % handle of I, or a fixed name
    Mag = zeros(size(Spec,1),1);
    for If = unique(IndFilt(:)).'
        Ind = find(IndFilt(:) == If);
        if isa(FiltNameOf,'function_handle')
            Name = FiltNameOf(If);
        else
            Name = FiltNameOf;
        end
        Fam = FiltFamOf(If);
        for I1 = 1:2000:numel(Ind)
            Ib = Ind(I1:min(I1+1999, numel(Ind)));
            Mag(Ib) = astro.spec.synthetic_phot([Wave(:) Spec(Ib,:).'], Fam, Name, 'AB');
        end
    end
end

function Spec = blackBodyShape(Wave, Temp)
    % The Planck spectral shape B_lambda(T) [arbitrary units] for each temperature, as an
    % [Ntemp Nwave] array; each distinct temperature is computed once, in blocks of 1000
    C2   = constant.h .* constant.c ./ constant.kB;     % [cm K], the second radiation constant
    Lam  = Wave(:).' .* 1e-8;                           % [cm]
    Temp = Temp(:);
    Spec = zeros(numel(Temp), numel(Lam));
    [UT, ~, IT] = unique(Temp);
    for I1 = 1:1000:numel(UT)
        Ib   = I1:min(I1+999, numel(UT));
        B    = 1 ./ (Lam.^5 .* expm1(C2 ./ (Lam .* UT(Ib))));
        Rows = IT >= Ib(1) & IT <= Ib(end);
        Spec(Rows,:) = B(IT(Rows) - Ib(1) + 1, :);
    end
end

function Spec = phoenixSpectra(Phoenix, Wave, Par)
    % Phoenix model spectra at the wavelengths Wave for the [Teff log(g)] rows of Par, by
    % linear interpolation in the Phoenix grid, in blocks of 500 spectra
    % a star outside the grid would get a NaN spectrum: use the nearest grid edge instead
    Lo  = [min(Phoenix.PhoenixTGrid) min(Phoenix.PhoenixLoggGrid)];
    Hi  = [max(Phoenix.PhoenixTGrid) max(Phoenix.PhoenixLoggGrid)];
    Out = any(Par(:,1:2) < Lo | Par(:,1:2) > Hi, 2);
    if any(Out)
        warning('ultrasat:usim:PhoenixGridEdge', ...
            '%d star(s) outside the Phoenix grid (Teff %g-%g K, log(g) %g-%g) get the spectrum at the nearest grid edge', ...
            nnz(Out), Lo(1), Hi(1), Lo(2), Hi(2));
        Par(:,1:2) = min(max(Par(:,1:2), Lo), Hi);
    end
    % hot, high-gravity models are missing from the grid (stored as all-zero spectra): a star
    % with no model at any of its surrounding grid points keeps its Teff and gets the highest
    % log(g) at which both bracketing Teff nodes have models
    Tg    = Phoenix.PhoenixTGrid(:);
    Gg    = Phoenix.PhoenixLoggGrid(:);
    Full  = squeeze(any(Phoenix.PhoenixSpec ~= 0, 1));                  % [NTeff Nlogg] models present
    Empty = interpn(Tg, Gg, double(Full), Par(:,1), Par(:,2), 'linear') < 1e-9;
    if any(Empty)
        It = discretize(Par(Empty,1), Tg);                              % the lower bracketing Teff node
        Ok = Full(It,:) & Full(It+1,:);                                 % [Nempty Nlogg]
        [~, Ilast] = max(fliplr(Ok), [], 2);
        Par(Empty,2) = Gg(numel(Gg) - Ilast + 1);
        warning('ultrasat:usim:PhoenixNoModel', ...
            '%d star(s) with no Phoenix model around their Teff/log(g) get the highest log(g) with models at their Teff', ...
            nnz(Empty));
    end
    Nsrc = size(Par,1);
    Spec = zeros(Nsrc, numel(Wave));
    for I1 = 1:500:Nsrc
        Ib = I1:min(I1+499, Nsrc);
        [Tq, Wq] = ndgrid(Par(Ib,1), Wave(:));
        Gq       = repmat(Par(Ib,2), 1, numel(Wave));
        Spec(Ib,:) = interpn(Phoenix.PhoenixWaveGrid, Phoenix.PhoenixTGrid, Phoenix.PhoenixLoggGrid, ...
                             Phoenix.PhoenixSpec, Wq, Tq, Gq);
    end
end

function T0 = reportTime(Verbosity, T0)
    % report the time spent in the current stage (if Verbosity > 0) and restart the stage timer
    if Verbosity > 0
        fprintf('%4.1f sec\n', toc(T0));
        drawnow('update');   % flush the progress lines to the Command Window
    end
    T0 = tic;
end

function N = drawCounts(Lam, Lam0, Thresh)
    % Draw the noisy counts of pixels with the expected counts Lam (Poisson below Thresh,
    % Gaussian above). Lam0 is the expected count of the plain sky, which most pixels share:
    % it is drawn for all of them at once from its tabulated cumulative distribution -- exact,
    % and much faster than poissrnd -- and only the excess Lam - Lam0 (the sources, flat-field
    % variations) is drawn with poissrnd, as a sum of Poisson variables is a Poisson variable.
    % Lam0 may also be a smooth map (vignetting): the sky is then drawn in bins of the sky
    % level 0.1% wide, each from its tabulated distribution at the bin's own level, which
    % shifts the mean sky of a pixel by at most 0.05%. Pixels with Lam0 <= 0 (e.g. a dark
    % frame with dead pixels) are drawn with poissrnd as a whole
    N  = zeros(size(Lam), 'single');
    Hi = Lam >= Thresh;
    N(Hi) = Lam(Hi) + sqrt(Lam(Hi)) .* randn(nnz(Hi), 1, 'single');
    Below = ~Hi & (Lam < Lam0);    % e.g. resampling dips under the sky level
    N(Below) = poissrnd(Lam(Below));
    Sky = ~Hi & ~Below;
    if isscalar(Lam0)
        if Lam0 > 0 && any(Sky(:))
            N(Sky) = drawSky(Lam0, nnz(Sky));
            Ex = Sky & (Lam > Lam0);
            N(Ex) = N(Ex) + poissrnd(Lam(Ex) - Lam0);
        elseif any(Sky(:))
            N(Sky) = poissrnd(Lam(Sky));
        end
    else
        NoSky = Sky & (Lam0 <= 0);
        N(NoSky) = poissrnd(Lam(NoSky));
        Sky = Sky & (Lam0 > 0);
        Step = log1p(1e-3);
        L0   = min(Lam0(Sky));
        K    = round( log(Lam0(Sky) ./ L0) ./ Step );   % the bin of each sky pixel
        Ind  = find(Sky);
        NSky = zeros(numel(Ind), 1, 'single');
        for Kb = unique(K)'
            InBin = (K == Kb);
            NSky(InBin) = drawSky(L0 .* exp(Kb .* Step), nnz(InBin));
        end
        N(Ind) = NSky;
        Ex = Sky & (Lam > Lam0);
        N(Ex) = N(Ex) + poissrnd(Lam(Ex) - Lam0(Ex));
    end
end

function N = drawSky(Lam0, Num)
    % Num Poisson counts of the expected count Lam0, from its tabulated cumulative distribution.
    % The table is built in double: in single precision it stops 1.2e-7 short of 1, and draws
    % in that gap get the table's top value, a fake single-pixel ~16-sigma spike (#1517)
    Lam0 = double(Lam0);
    Cdf = cumsum(poisspdf(0:1:ceil(Lam0 + 15.*sqrt(Lam0) + 15), Lam0));
    Cdf = Cdf(Cdf < 1 - 1e-15);
    [~, ~, Bin] = histcounts(rand(Num, 1), [0 Cdf 1]);   % edges may repeat: empty bins
    N = Bin - 1;
end

function [VigSrc, VigBkg] = vignettingMaps(Name, SizeX, SizeY, X0, Y0, CRPIX, PixSizeDeg, Rad, ObscRad)
    % The vignetting by the obscured part of the aperture, in the internal (X, Y) orientation.
    % VigSrc takes the sources, whose throughput already holds the radial obscuration curve
    % ObscRad(Rad) at the radius measured from (X0, Y0), to the 2-D map: (1-map)/(1-ObscRad(r)).
    % VigBkg is the map transmission over its tile mean. The map is fixed to the focal plane
    % and centred on the aimpoint (CRPIX): detector +X runs along its row angle, +Y along minus
    % its column angle. Both factors are 1 for 'none'.
    if strcmpi(Name, 'none')
        VigSrc = 1;
        VigBkg = 1;
        return
    end
    I = Installer;
    File = fullfile(I.getDataDir('ULTRASAT_Properties'), 'ObscurationMapELOP.mat');
    if ~isfile(File)
        error('The obscuration map %s is not found; copy it there or run with ''Vignetting'',''none'', exiting..', File);
    end
    S = load(File, 'ObscMap');
    Map    = griddedInterpolant({S.ObscMap.AngleRow, S.ObscMap.AngleCol}, S.ObscMap.Obscuration, ...
                                'cubic', 'linear');   % the tile corners lie ~0.15 deg beyond the map
    DX     = ((1:SizeX)' - CRPIX(1)) .* PixSizeDeg;  % [deg] from the aimpoint
    DY     = ((1:SizeY)  - CRPIX(2)) .* PixSizeDeg;
    Trans  = single( 1 - Map({DX, -DY}) );
    R      = min( hypot( single((1:SizeX)' - X0), single((1:SizeY) - Y0) ) .* PixSizeDeg, Rad(end) );
    VigSrc = Trans ./ (1 - interp1(single(Rad), single(ObscRad), R, 'linear'));
    VigBkg = Trans ./ mean(Trans, 'all');
end

function [Rate, MagV] = zodiModelRate(WCS, DateObs, SizeX, SizeY, X0, Y0, PixSizeDeg, UP, Rad, Wave, DeltaLambda, SAper, HC)
    % The zodiacal light count rate [e-/pix/s] of a tile: the zodiacal spectrum at the tile
    % centre (ultrasat.zodiac_bck) folded with the throughput averaged over the tile area
    RAD = 180./pi;
    [RA, Dec] = WCS.xy2sky((SizeX+1)/2, (SizeY+1)/2);                         % [deg]
    JD = celestial.time.date2jd([strrep(DateObs,'T',' ') '.000'], 'JD');
    Z  = ultrasat.zodiac_bck(RA./RAD, Dec./RAD, JD, 'Wave', Wave(:));
    MagV = Z.MagV;
    if abs(MagV - 21.5) < 1e-10   % the fill value of ultrasat.zodiac_bck_V where its table has no data
        warning('ultrasat:usim:ZodiNearSun', ...
            'The tile centre is in a direction with no zodiacal table data (near the Sun); the fill value V = 21.5 is used');
    end
    % the tile-area mean of the throughput: average the linear-interpolation weights of the
    % radius nodes over a grid of pixels (every 10th one), radii clamped to the table
    [Xg, Yg] = meshgrid(1:10:SizeX, 1:10:SizeY);
    R  = min( sqrt((Xg(:) - X0).^2 + (Yg(:) - Y0).^2) .* PixSizeDeg, Rad(end) );
    K  = discretize(R, Rad);
    Wt = (R - reshape(Rad(K),[],1)) ./ (reshape(Rad(K+1),[],1) - reshape(Rad(K),[],1));
    Wn = ( accumarray(K, 1-Wt, [numel(Rad) 1]) + accumarray(K+1, Wt, [numel(Rad) 1]) ) ./ numel(R);
    [Wq, Rq] = ndgrid(Wave(:), Rad(:));
    MeanT = interpn(UP.wavelength, Rad', UP.TotT, Wq, Rq, 'linear', 0) * Wn;  % [Nwave 1]
    PixArcsec2 = (PixSizeDeg .* 3600).^2;
    % [e-/s/pix] = sum [erg cm(-2) s(-1) A(-1) arcsec(-2)] * [A] * [cm(2)] * [arcsec(2)] / [erg / ph]
    Rate = sum( Z.Spec(:) .* MeanT .* DeltaLambda .* Wave(:) ) .* SAper .* PixArcsec2 ./ (HC .* 1e8);
end

function Empty = isEmptyCat(Cat)
    % true if the source catalog holds no sources: 0, an empty array, or an empty AstroCatalog
    if isa(Cat,'AstroCatalog')
        Empty = isempty(Cat.Catalog);
    else
        Empty = isempty(Cat) || isequal(Cat,0);
    end
end

function S = ternaryStr(Cond, A, B)
    % A if Cond, else B
    if Cond
        S = A;
    else
        S = B;
    end
end

function V = perSourceColumn(V, NumSrc, Name)
    % broadcast a scalar per-source parameter to a NumSrc x 1 column, or reshape a
    % length-NumSrc vector (a row or a column) into a column
    if numel(V) == 1
        V = V .* ones(NumSrc,1);
    elseif numel(V) == NumSrc
        V = V(:);
    else
        error('%s must hold 1 or NumSrc (=%d) values, exiting..', Name, NumSrc);
    end
end

function AP = psfObject(PSF, Scale)
    % Pack the per-source PSF stamps into one AstroPSF with the source number (the row of
    % CatData) as its third dimension 'Source', in the image orientation (rows = Y) and at
    % the oversampled scale of the stamps (Scale = ImRes). The stamps of extended objects
    % (a cell array, of different sizes) are zero-padded to the largest size, centred to
    % within half an oversampled pixel.
    % Example: Stamp = AP.getPSF('PsfArgs', {'Source', 5});
    if iscell(PSF)
        Sz   = max(cell2mat(cellfun(@(S) [size(S,1) size(S,2)], PSF(:), 'UniformOutput', false)), [], 1);
        Cube = zeros([Sz numel(PSF)]);
        for Isrc = 1:1:numel(PSF)
            [Ny, Nx] = size(PSF{Isrc});
            Oy = floor((Sz(1) - Ny)./2);
            Ox = floor((Sz(2) - Nx)./2);
            Cube(Oy+(1:Ny), Ox+(1:Nx), Isrc) = PSF{Isrc};
        end
    else
        Cube = PSF;
    end
    AP = AstroPSF;
    AP.DataPSF      = permute(Cube, [2 1 3]);   % the internal (X, Y) layout -> the image orientation
    AP.DimName      = {'Source'};
    AP.DimVals      = {1:size(Cube,3)};
    AP.InterpMethod = {'nearest'};
    AP.Scale        = [Scale Scale];
end

function V = extBroadcast(V, NumExt, Name)
    % broadcast a scalar extended-object parameter to NumExt elements,
    % or pass a length-NumExt vector through unchanged
    if numel(V) == 1
        V = repmat(V, NumExt, 1);
    elseif numel(V) ~= NumExt
        error('%s must be a scalar or have NumExt (=%d) elements, exiting..', Name, NumExt);
    else
        V = V(:);
    end
end

function Par = extSpecRow(Spec, Iext, NumExt, Npar)
    % return the Iext-th row of Npar per-object spectral parameters,
    % broadcasting a single shared row to all NumExt objects if only one row was given
    if size(Spec,1) == 1 && NumExt > 1
        Par = Spec(1,1:Npar);
    else
        if size(Spec,1) ~= NumExt
            error('ExtSpec must have NumExt (=%d) rows, or a single row to broadcast to all objects, exiting..', NumExt);
        end
        Par = Spec(Iext,1:Npar);
    end
end


function SpecPar = chunkSpecPar(Spec, Range, NumSrc, NumSrcCh)
    % return the [Teff log(g)] rows of the sources of the current chunk,
    % broadcasting a single shared row to all NumSrc sources if only one row was given.
    % NB: Range is the GLOBAL source index range of the chunk: indexing Spec with the
    % chunk-local index gives every chunk but the first the spectra of other sources.
    if size(Spec,2) < 2
        error('The source Teff/log(g) array must have 2 columns, exiting..');
    end
    if size(Spec,1) == 1
        SpecPar = repmat(Spec(1,1:2), NumSrcCh, 1);
    else
        if size(Spec,1) ~= NumSrc
            error('The size of the source Teff/log(g) array is incorrect: %d rows for %d sources, exiting..', ...
                   size(Spec,1), NumSrc);
        end
        SpecPar = Spec(Range,1:2);  % NB: Range is GLOBAL, the chunk-local index must not be used here
    end
end

function Spec = cutSpecToFOV(Spec, SpecType, Ind)
    % keep in Spec only the entries belonging to the sources inside the FOV.
    % NB: the layout of Spec depends on the spectral model -- 'tab' holds one COLUMN per
    % source (optionally followed by a shared wavelength column), the parametric models
    % hold one ROW per source -- so the cut has to be dispatched on SpecType. A single
    % spectrum (or parameter row) is broadcast to all the sources and is left uncut.
    if isa(Spec,'AstroSpec')
        if numel(Spec) > 1
            Spec = Spec(Ind);
        end
        return
    end
    NumSrc0 = numel(Ind);   % the number of sources before the cut
    switch lower(SpecType)
        case 'tab'
            if size(Spec,2) == NumSrc0 + 1      % the wavelength grid is the last column
                Spec = Spec(:,[Ind(:); true]);
            elseif size(Spec,2) == NumSrc0
                Spec = Spec(:,Ind);
            end
        case {'pickles','phoenix'}              % NumSrc x 2
            if size(Spec,1) == NumSrc0
                Spec = Spec(Ind,:);
            end
        otherwise                               % 'bb', 'pl': 1 parameter per source
            if numel(Spec) == NumSrc0
                Spec = Spec(Ind);
            end
    end
end

function SNR = crudeSNR (Stamps, Flux, Exposure, BackPerPix, Scaling, Method)
    % Estimate the S/N of sources from the very stamps that are injected into the image
    % Description: The image this simulator builds has a per-pixel variance of
    %              (source counts + BackPerPix) -- see the poissrnd/normrnd call in usim --
    %              so the matched estimator over an aperture A is
    %                   sum_A S / sqrt( sum_A S + N_A * BackPerPix ).
    %              The historical formula ('legacy' below) is that expression with the
    %              sum_A S term dropped from the variance, which is only valid in the
    %              background-limited regime; it overestimates a 60 counts/s star in a
    %              300 s exposure by a factor ~8.
    % Input:  - Stamps     : [Ny Nx Nsrc] oversampled source stamps (PSF, or a
    %                        profile-convolved object stamp), each ~ unit total flux
    %         - Flux       : [Nsrc 1] source count rates [counts/s]
    %         - Exposure   : total exposure [s]
    %         - BackPerPix : background variance [counts/pix] over the whole exposure
    %         - Scaling    : stamp oversampling factor (usim's Args.ImRes)
    %         - Method     : 'aperture' | 'optimal' | 'shot' | 'legacy', see Args.SNRMethod
    % Output: - SNR        : [Nsrc 1]
    % Author : A.M. Krassilchtchikov (Sep 2026)
    Flux   = Flux(:);
    NumSrc = numel(Flux);
    SNR    = zeros(NumSrc,1);
    if NumSrc < 1
        return
    end
    Stot = Flux .* Exposure;   % total source counts collected over the whole exposure

    switch lower(Method)
        case {'legacy','shot'}
            % the historical 50%-containment-radius aperture, kept bit-for-bit for
            % 'legacy' because callers that invert CrudeSNR rely on it being exactly
            % linear in flux (see ultrasat.ELOPsim)
            PSFeff           = 0.8;
            ContainmentLevel = 0.5;
            for Isrc = 1:1:NumSrc
                Rad = imUtil.psf.quantileRadius(Stamps(:,:,Isrc),'Level',ContainmentLevel) ./ Scaling;
                Sig = PSFeff .* Stot(Isrc);
                if strcmpi(Method,'legacy')
                    SNR(Isrc) = Sig ./ sqrt( pi .* Rad.^2 .* BackPerPix );
                else
                    SNR(Isrc) = Sig ./ sqrt( Sig + pi .* Rad.^2 .* BackPerPix );
                end
            end
        case {'aperture','optimal'}
            % work in blocks: the radius cube built below is [Ny Nx Nblock]
            MaxBlock = 2000;
            for I1 = 1:MaxBlock:NumSrc
                I2  = min(I1+MaxBlock-1, NumSrc);
                Sub = I1:1:I2;
                SNR(Sub) = snrFromStamps( stamps2det(Stamps(:,:,Sub), Scaling), ...
                                          Stot(Sub), BackPerPix, Method );
            end
        otherwise
            error('ultrasat:usim:UnknownSNRMethod', ...
                  'Args.SNRMethod = ''%s'' is not one of aperture/optimal/shot/legacy, exiting..', Method);
    end
end

function D = stamps2det (S, Scaling)
    % Resample oversampled stamps onto the detector grid by summing each Scaling x Scaling
    % block: a detector pixel integrates the flux falling on its area, so for an integer
    % factor the block sum is that integral exactly (the same reason 'box' is the only
    % correct imresize kernel for this step, cf. AstroPack issue #1296)
    [Ny, Nx, Ns] = size(S);
    if abs(Scaling - 1) < 1e-10
        D = S;
        return
    end
    if abs(Scaling - round(Scaling)) < 1e-10
        Sc = round(Scaling);
        Py = mod(-Ny, Sc);
        Px = mod(-Nx, Sc);
        if Py > 0 || Px > 0
            % pad symmetrically, so the block grid stays centred on the stamp
            Pad = zeros(Ny+Py, Nx+Px, Ns, 'like', S);
            Pad(floor(Py./2)+(1:1:Ny), floor(Px./2)+(1:1:Nx), :) = S;
            S  = Pad;
            Ny = Ny + Py;
            Nx = Nx + Px;
        end
        Ny2 = Ny ./ Sc;
        Nx2 = Nx ./ Sc;
        A = sum( reshape(S, Sc, Ny2.*Nx.*Ns), 1 );
        A = permute( reshape(A, Ny2, Nx, Ns), [2 1 3] );
        A = sum( reshape(A, Sc, Nx2.*Ny2.*Ns), 1 );
        D = permute( reshape(A, Nx2, Ny2, Ns), [2 1 3] );
    else
        % non-integer oversampling (ImRes = 47.5): imresize 'box' averages over the block,
        % so multiply the block area back in to conserve the total flux
        D = imresize(S, 1./Scaling, 'box') .* Scaling.^2;
    end
end

function SNR = snrFromStamps (P, Stot, BackPerPix, Method)
    % S/N of sources whose detector-grid stamps are P, given their total counts Stot
    [Ny, Nx, Ns] = size(P);
    Stot = reshape(Stot, 1, 1, Ns);

    % the stamps are only approximately normalised after rotation/jitter/resampling
    Norm = sum(P, [1 2]);
    Norm(Norm == 0) = 1;
    Sig  = (P ./ Norm) .* Stot;   % expected source counts in each detector pixel

    if strcmpi(Method,'optimal')
        % matched filter: the highest S/N any pixel weighting can reach, i.e. what PSF
        % fitting approaches. Reads above aperture photometry by ~10-15%.
        SNR = sqrt( sum( Sig.^2 ./ (max(Sig,0) + BackPerPix), [1 2] ) );
        SNR = SNR(:);
        return
    end

    % 'aperture': grow a circular aperture around the stamp centroid and keep the radius
    % that maximises S/N -- the aperture an observer would end up choosing
    [Yg, Xg] = ndgrid(1:1:Ny, 1:1:Nx);
    Wgt  = max(P, 0);             % resampling can ring slightly negative; ignore that here
    Wsum = sum(Wgt, [1 2]);
    Wsum(Wsum == 0) = 1;
    Cy  = sum(Wgt .* Yg, [1 2]) ./ Wsum;
    Cx  = sum(Wgt .* Xg, [1 2]) ./ Wsum;
    Rad = sqrt( (Yg - Cy).^2 + (Xg - Cx).^2 );

    RadMax  = min(Ny, Nx) ./ 2;
    NRad    = min( max(ceil(RadMax./0.5), 1), 200 );   % 0.5 px steps, capped for big stamps
    RadGrid = linspace(RadMax./NRad, RadMax, NRad);

    SNR = zeros(Ns,1);
    for Ir = 1:1:NRad
        Mask  = Rad <= RadGrid(Ir);
        SigR  = sum( Sig .* Mask, [1 2] );
        NpixR = sum( Mask, [1 2] );
        SnrR  = SigR ./ sqrt( max(SigR,0) + NpixR .* BackPerPix );
        SNR   = max(SNR, SnrR(:));
    end
end

function Share = psfStatusShare(SpecCts, Wave, WavePSF, RadTab, Rad, Status)
    % [NumSrc 2] shares of the source counts from uncertain (Status 2) and folded (Status 3)
    % lab PSFs, with the spectral sampling and the radial interpolation of imUtil.psf.specWeight
    % ('slices'); zeros if there is no status map (issue #1486)
    NumSrc = size(SpecCts,1);
    Share  = zeros(NumSrc,2);
    if isempty(Status) || NumSrc == 0
        return
    end
    Spec = interp1(Wave(:), SpecCts.', WavePSF(:), 'linear', 0);   % [NLam NumSrc]
    Spec = reshape(Spec, numel(WavePSF), NumSrc);
    Rad  = Rad(:).';
    K    = discretize(RadTab(:), Rad);
    K(isnan(K)) = numel(Rad) - 1;
    W    = (min(max(RadTab(:), Rad(1)), Rad(end)) - Rad(K).') ./ (Rad(K+1).' - Rad(K).');
    Tot  = sum(Spec, 1).';
    for Ic = 1:2
        Bad = double(Status == Ic + 1);                              % [NLam Nrad]
        Mix = Bad(:,K) .* (1 - W.') + Bad(:,K+1) .* W.';             % [NLam NumSrc]
        Share(:,Ic) = sum(Spec .* Mix, 1).' ./ Tot;
    end
    Share(~isfinite(Share)) = 0;
end
