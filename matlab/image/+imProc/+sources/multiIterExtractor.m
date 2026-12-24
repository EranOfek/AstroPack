function [Result, SourceLess, SubtractedImage] = multiIterExtractor(Obj, Args)
    % Source finding and multi-iteration PSF fitting.
    %   This function finds, fits, and subtracts sources in S/N bins,
    %   starting with the brightest stars and proceeding to the faintest.
    %   The outcome is finding more stars than regular source finding.
    %   The function includes the following heuristic step: for stars in
    %   the brightest S/N bin, extra background and noise is injected
    %   around the stars in order to avoid finding artifacts due to the
    %   finite size of the PSF / scattered light.
    % Input  : - An AstroImage object (array allowed).
    %          * ...,key,val,...
    %
    %            --- PSF / photometry method selectors ---
    %            'MethodPSF' - Method passed to imProc.psf.populatePSF as
    %                   its 'Method' argument: 'new' | 'legacy' | 'old'.
    %                   Default is 'new'.
    %            'SumMethodPSF' - Stamp combination method used inside
    %                   populatePSF/buildPSF (the 'SumMethod' key):
    %                   'median' | 'mean' | 'sigclip' | 'sigclip_mex'.
    %                   Default is 'median'.
    %            'PsfPhotMethod' - Method forwarded to
    %                   imProc.sources.psfFitPhot as 'PsfPhotMethod'.
    %                   Default is 'legacy'.
    %            'ShiftMethod' - Sub-pixel shift method forwarded to both
    %                   populatePSF and psfFitPhot. 'lanczos3' | 'fft'.
    %                   Default is 'lanczos3'.
    %
    %            --- Pre-subtraction treatment ---
    %            'ExcludeEmpty' - If true, exclude AstroImage elements
    %                   with empty images from processing (and from the
    %                   output, so the result no longer matches the input
    %                   shape). Default is false.
    %            'BitDict' - A BitDictionary object for the bit mask image.
    %                   Default is BitDictionary('BitMask.Image.Default').
    %            'JD' - Vector of JD values for the input images. If
    %                   empty, the JD is read from the header.
    %                   Default is [].
    %            'KeyJD' - Header keyword to use when reading JD; only
    %                   used if 'JD' is empty. If empty, AstroImage/julday
    %                   uses its header-config defaults. Default is [].
    %            'KeyGain' - Header keyword for the image EFFECTIVE gain
    %                   [e-/ADU]. This must be the effective gain of the
    %                   (possibly coadded) image, i.e. the factor for which
    %                   the source Poisson variance is Flux/Gain: for a mean
    %                   coadd of N frames of single-image gain g it is g*N
    %                   (imProc.stack.coadd_WRobust returns this as
    %                   EffectiveGain, and pipeline.generic.procCoadd writes
    %                   it into the GAIN keyword). Used both for the source
    %                   Poisson noise forwarded to findMeasureSources /
    %                   psfFitPhot AND for the flux->variance conversion of
    %                   the bright-star back/var injection. If the keyword is
    %                   missing, gain is set to 1. Default is 'GAIN'.
    %                   See issue #1251.
    %            'KeyNcoadd' - Header keyword for the number of coadded
    %                   images. Default is 'NCOADD'. NB: as of issue #1251
    %                   Ncoadd is NO LONGER used to scale the source noise -
    %                   the coadd factor is already carried by the effective
    %                   'Gain' above (multiplying by Ncoadd again would
    %                   double-count it). The keyword is kept only for
    %                   informational/back-compat purposes.
    %
    %            --- Background / variance estimation ---
    %            'backVarArgs' - Cell of args forwarded to
    %                   imProc.background.backVar. Default is
    %                   {'Block',[256 256], 'Method',@imUtil.background.modeVar_LogHist, ...
    %                    'MethodArgs',{{'MinVal',10, 'MaxVal',6000},{}}}.
    %            'UpdateHeaderDataBkgVar' - A logical indicating if to write
    %                   the background statistics (MEDBCK, MEDVAR, ...) into
    %                   the image header when the background is measured
    %                   here (passed to backVar as 'AddHeaderInfo').
    %                   Default is true (issue #1441).
    %            'ReCalcBackIter' - List of iteration indices k after which
    %                   the sky background and variance are re-estimated
    %                   (before the detection of iteration k+1). The sky is
    %                   measured on the input image minus everything the
    %                   extractor has added to Back so far (fitted sources,
    %                   bright-star halos), and the added terms are kept on
    %                   top of the new sky. Affects only the working copy:
    %                   the output Back/Var are not changed. Indices >= the
    %                   number of iterations are ignored. Default is [].
    %                   See issue #1095.
    %
    %            --- PSF measurement ---
    %            'ReCalcPsfIter' - Iteration indices in which to re-fit
    %                   the PSF from the data. If UseOriginalPSF=true,
    %                   there is no need to include iteration 1.
    %                   Default is [].
    %            'UseOriginalPSF' - If true, use the PSF already attached
    %                   to the input AstroImage. Setting it to false (or
    %                   listing iter 1 in ReCalcPsfIter) forces a rebuild.
    %                   Default is true.
    %            'populatePSFArgs' - Extra args forwarded verbatim to
    %                   imProc.psf.populatePSF on top of the explicit
    %                   keys also passed there. Default is
    %                   {'CropByQuantile',false, 'SuppressWidth',3, 'SmoothWings',false}.
    %            'RadiusPSF' - Half-size [pix] of the cutouts used for
    %                   PSF construction. Should be >= outer annulus.
    %                   Default is 12.
    %            'AperRadius' - Vector of aperture radii [pix] for
    %                   aperture photometry. Default is [2 4 6].
    %            'Annulus' - [Rin, Rout] of the sky background annulus
    %                   used for local background/variance estimation.
    %                   Default is [10 12].
    %            'PsfAnnulus' - [Rin, Rout] background annulus for the
    %                   PSF-star stamps (forwarded to imProc.psf.populatePSF
    %                   as its 'Annulus'), decoupled from the photometry
    %                   'Annulus'. The stamp annulus sits on the PSF star's
    %                   own wing, biasing the stamp background high and
    %                   clipping the PSF wings; a larger annulus (e.g.
    %                   [16 20] -- buildPSF enlarges the cutouts to cover
    %                   it) lowers the per-stamp background and preserves
    %                   the wings. Empty (default) -> use 'Annulus'
    %                   (legacy behavior, bit-identical).
    %            'MomentsMethod' - Implementation used for moment
    %                   measurements inside findMeasureSources:
    %                   'legacy' | 'mex'. Default is 'mex'.
    %            'AperPhotMethod' - Implementation used for aperture
    %                   photometry inside findMeasureSources:
    %                   'simple' | 'interp'. Default is 'interp'.
    %            'PhotBackNoMoat' - If true, the sources found in iterations
    %                   >1 are measured (moments, apertures, PSF fit) with
    %                   the Back without the models of the earlier
    %                   iterations. These models are subtracted from the
    %                   Image and also added to Back, so (Image-Back) has a
    %                   negative hole around every source already found.
    %                   The hole suppresses detections on the subtraction
    %                   residuals, and detection always uses it. If the
    %                   measurement uses it too (false), sources next to a
    %                   brighter one get negative FLUX_APER and a too low
    %                   FLUX_PSF (issue #1553).
    %                   Default is false.
    %            'BrightAnnulusFlux' - Sources with FLUX_APER_<last radius>
    %                   above this value get the background of their
    %                   aperture photometry from the wider annulus
    %                   'BrightAnnulus' (issue #1514): the light of a
    %                   bright star in 'Annulus' biases the background
    %                   high. Changes BACK_ANNULUS and the FLUX_APER,
    %                   FLUXERR_APER, MAG_APER, MAGERR_APER columns only
    %                   (not STD_ANNULUS, the moments, or the PSF fit,
    %                   which does not use the annulus).
    %                   Default is Inf (off).
    %            'BrightAnnulus' - [Rin, Rout] of the wider annulus [pix].
    %                   Default is [40 50].
    %            'MomPar' - Extra key/val cell forwarded to the moments
    %                   step of findMeasureSources (in addition to the
    %                   per-iteration MomRadius value). Default is {}.
    %            'MomRadius' - Vector of radii [pix] used for moment
    %                   measurements at each iteration. If scalar it is
    %                   replicated to Niter. Recommended ~1.7*FWHM (for
    %                   LAST that is ~3.8). Used by MomentsMethod='legacy'.
    %                   Default is [4].
    %            'ThresholdPSF' - S/N threshold used to select stars for
    %                   PSF construction. Default is 100.
    %            'RangeSN' - [SNmin, SNmax] PSF-filter S/N window for
    %                   stars used by PSF construction.
    %                   Default is [50 1000].
    %            'PsfRefXY' - Two column matrix of [X,Y] pixel positions of
    %                   real stars (e.g., Gaia). If given, only sources at
    %                   these positions are used as PSF stars; see 'RefXY' of
    %                   imUtil.psf.buildPSF (issue #1514). The same positions
    %                   are used for all the images. Default is [] (not used).
    %            'InitPsf' - Function handle producing the initial-guess
    %                   PSF model used by populatePSF.
    %                   Default is @imUtil.kernel2.gauss.
    %            'InitPsfArgs' - Cell of arguments to InitPsf.
    %                   Default is {[0.1; 1.5]}.
    %            'ConvFunExtendedPSF' - Function handle producing an
    %                   extended-wing PSF kernel convolved with the
    %                   empirical PSF and appended as an extra detection
    %                   template. Set to [] to disable. Default is
    %                   @imUtil.kernel2.sersic.
    %            'ConvFunExtendedPSF_Args' - Args cell for
    %                   ConvFunExtendedPSF. Default is {[1 2 1]}.
    %
    %            --- PSF fitting ---
    %            'psfFitPhotArgs' - Extra args forwarded to
    %                   imProc.sources.psfFitPhot. Default is {}.
    %            'suppressEdgesArgs' - Args forwarded to
    %                   imUtil.psf.suppressEdges for tapering the PSF
    %                   edges. Default is
    %                   {'Fun',@imUtil.kernel2.cosbell, 'FunPars',[9 10], 'Norm',true}.
    %            'UsePSFInterpolant' - If true, build the per-source
    %                   shifted PSF via image interpolation
    %                   (imUtil.trans.shift_interp) rather than using the
    %                   FFT-shifted templates returned by psfFitPhot.
    %                   Default is false.
    %            'FitRadius' - Vector of PSF-fit radii [pix], one per
    %                   iteration. Scalar inputs are replicated to Niter.
    %                   Default is [3].
    %            'MaxIter' - Maximum number of PSF-fit iterations per
    %                   source. Default is 8.
    %            'mexCutout' - Use the MEX image-cutout routines where
    %                   available. Default is true.
    %            'CleanSN' - Minimum PSF-fit S/N for a detection to be
    %                   retained in the final catalog. If empty, no
    %                   cleaning is applied. Default is 4.
    %            'KeyCleanSN' - Catalog column name read for the CleanSN
    %                   filter. Default is 'SN'.
    %            'CleanSNRealNoise' - If true, 'CleanSN' is a limit in units
    %                   of the real noise of a PSF flux: it is multiplied by
    %                   the ratio of the real to the assumed noise, measured
    %                   by imUtil.sources.psfNoiseFactor. In images with
    %                   correlated noise (references) the assumed noise is
    %                   too low, and many noise peaks pass the limit (issue
    %                   #1578). The S/N in the catalog is not changed; the
    %                   limit and the ratio are written to the header (SNLIMIT,
    %                   SNFACTOR).
    %                   Default is false.
    %            'psfNoiseFactorArgs' - A cell array of additional arguments
    %                   to pass to imUtil.sources.psfNoiseFactor.
    %                   Default is {}.
    %            'MaxSubtractFluxRatio' - Guard against PSF-fit divergence
    %                   (imUtil.sources.psfPhotCube's internalCalcChi2 only
    %                   floors its flux-estimator denominator at machine
    %                   epsilon, and a diverged fit's formal FluxErr
    %                   reflects fit geometry, not whether the fitted
    %                   position/model actually matches the data -- so it
    %                   can look deceptively well-constrained). A source is
    %                   excluded from this iteration's subtraction model if
    %                   its fitted |Flux| exceeds this factor times
    %                   max(the source's own FLUX_XYPEAK, a background-
    %                   noise floor). A real source's FLUX_PSF/FLUX_XYPEAK
    %                   ratio is typically a few tens for this class of
    %                   PSF; observed divergent fits exceeded a ratio of
    %                   1000. Default is 200.
    %
    %            --- Source detection ---
    %            'FindWithEmpiricalPSF' - If true, run source detection
    %                   with the empirical PSF templates; if false, use
    %                   the analytic PSF defined by 'PsfFunPar'.
    %                   Default is true.
    %                   NB: the main (photometry) PSF built internally is
    %                   WingsMethod='empirical' (see imProc.psf.populatePSF),
    %                   for accurate flux calibration. The matched-filter
    %                   detection template above uses a separate wing splice
    %                   from the same core, WingsMethod='analytic' with
    %                   Alpha=2 (imUtil.psf.buildPSF's BuildDetectionPSF
    %                   option) - the only value validated safe against the
    %                   #1103 bogus-detection-ring artifact. See issue #1178.
    %            'PsfFunPar' - Parameters of the analytic PSF model used
    %                   when FindWithEmpiricalPSF=false.
    %                   Default is {[0.1;1.0;1.5]}.
    %            'Threshold' - Vector of S/N thresholds (sigma) for the
    %                   multi-iteration extraction. Its length sets the
    %                   number of iterations (brightest -> faintest).
    %                   Default is [500 50 5].
    %            'ColCell' - Cell of column names requested from
    %                   imProc.sources.findMeasureSources and stored in
    %                   the AstroCatalog. Default is
    %                   {'XPEAK','YPEAK', 'X1','Y1','X2','Y2','XY',...
    %                    'SN','BACK_IM','VAR_IM', 'BACK_ANNULUS','STD_ANNULUS',...
    %                    'FLUX_APER','FLUXERR_APER','MAG_APER','MAGERR_APER','FLUX_XYPEAK'}.
    %            'ColNamesX' - X column-name dictionary used for flag
    %                   retrieval. Default is AstroCatalog.DefNamesX
    %                   (set to 'X1' to speed things up).
    %            'ColNamesY' - As ColNamesX for Y.
    %                   Default is AstroCatalog.DefNamesY.
    %
    %            --- Source cleaning and mask ---
    %            'RemoveEdgeDist' - Distance from image edges [pix]
    %                   within which sources are removed. NaN disables
    %                   removal. Default is 0.
    %            'FlagCR' - Flag/remove cosmic rays during source
    %                   detection/cleaning. Default is true.
    %            'maskCR_Args' - Extra args to imProc.mask.maskCR.
    %                   Default is {}.
    %            'FlagDiffXY' - Flag sources with inconsistent X/Y
    %                   positions (centroid vs. peak). Default is true.
    %            'maskDiffXY_Args' - Extra args to
    %                   imProc.mask.xpeak_x1_diff. Default is {}.
    %
    %            --- Bright-star back/var inflation ---
    %            'AddBackNoise' - Inject extra background/variance around
    %                   very bright sources in the first iteration in
    %                   order to suppress spurious detections in the PSF
    %                   wings. Default is true.
    %            'ScatteredLightFrac' - Fraction of bright-star flux used
    %                   to construct the legacy scattered-light map
    %                   (MethodBS='old'). Default is 0.05.
    %            'MethodBS' - Algorithm used to add scattered light /
    %                   noise around bright sources:
    %                   'unipsf' - the BS_Prof radial profile, only beyond
    %                       the PSF stamp (RadiusPSF), scaled to the star's
    %                       light at BS_AnnulusR above the local level at
    %                       BS_FarAnnulusR, for stars whose light there
    %                       exceeds BS_TrigNsigma times its noise (no flux
    %                       constant, so the same for all coadd types);
    %                   'prof' - the same profile from the star's center,
    %                       for stars with FLUX_APER_4-FLUX_APER_3>3e3,
    %                       scaled by that light/3e3 (made for PSF stamps
    %                       of 5-7 px radius);
    %                   'old' - heuristic Lorentzian+circular convolution;
    %                   'none'.
    %                   Default is 'unipsf'.
    %            'BS_AnnulusR' - Annulus [pix] of the star's light that
    %                   sets the halo amplitude (MethodBS='unipsf').
    %                   Default is [10 12].
    %            'BS_SkyAnnulusR' - Annulus [pix] for the noise
    %                   (MethodBS='unipsf'). Default is [16 20].
    %            'BS_FarAnnulusR' - Annulus [pix] of the local level around
    %                   the star (MethodBS='unipsf'). The star's own light
    %                   there is corrected with BS_Prof. In a dense field the
    %                   light of the other stars is about the same at
    %                   BS_AnnulusR and here, so it cancels (issue #1470).
    %                   Default is [40 50].
    %            'BS_TrigNoise' - Noise of the light at BS_AnnulusR for the
    %                   trigger (MethodBS='unipsf'):
    %                   'local' - the larger of the variance-map noise and
    %                       the scatter of the same measurement at 2000
    %                       random positions, which includes the light of
    %                       unresolved stars (issue #1470);
    %                   'white' - from the variance map only.
    %                   Default is 'local'.
    %            'BS_TrigNsigma' - The halo is added if the light at
    %                   BS_AnnulusR exceeds this times the noise of its
    %                   median (MethodBS='unipsf'). Default is 3.
    %            'BS_CoreSat' - For stars with a saturated peak, add the
    %                   profile also inside the PSF stamp, where the PSF
    %                   cannot model the flat core (MethodBS='unipsf').
    %                   Default is true.
    %            'BS_ReMeasureBack' - If true, the smooth halo light which
    %                   Back already contains is subtracted from it when the
    %                   halo model is added, so that it is not counted twice
    %                   (MethodBS='unipsf', AddExtraBack=true; issue #1578).
    %                   More faint sources are found, and also more noise
    %                   peaks if the noise of the image is correlated.
    %                   Default is false.
    %            'BS_ReMeasureBackArgs' - Arguments of
    %                   imProc.background.backVar for 'BS_ReMeasureBack'. Use
    %                   the ones with which Back was measured. Default is
    %                   {'Method','backBertinLowerRMS', 'MethodArgs',{}}.
    %            'BS_R' - Radii grid [pix] used to sample the bright-star
    %                   radial profile when MethodBS='prof'.
    %                   Default is (0:1:1500)+0.1.
    %            'BS_Par' - Parameter vector forwarded to BS_Prof.
    %                   Default is [0.57111 -4.1984 4.7473].
    %            'BS_Prof' - Function handle BS_Prof(BS_Par, BS_R) giving
    %                   the bright-star radial profile, or a numeric
    %                   profile vector. The profile is normalized to a
    %                   reference flux of 1e5 inside the function.
    %                   Default is @(Par,R) 10.^polyval(Par,log10(R)).
    %                   Flattened below r=1 ('prof' adds it from the
    %                   star's center).
    %            'BS_PL' - Power-law index used to scale the radial
    %                   profile with the source flux relative to 1e5
    %                   (FluxNorm = (Flux/1e5)^BS_PL). Default is 1.5.
    %
    %            --- Catalog column names ---
    %            'ColRA' - Output catalog column name for J2000 RA.
    %                   Default is 'RA'.
    %            'ColDec' - Output catalog column name for J2000 Dec.
    %                   Default is 'Dec'.
    %            'ColPITER' - Column name storing the extraction
    %                   iteration index of each source.
    %                   Default is 'MITER'.
    %            'ColSNIter1' - Column name storing, for every source, the
    %                   S/N of the first-iteration matched-filter image
    %                   (detection template, before any subtraction), taken
    %                   as the maximum within 1 pixel of XPEAK/YPEAK.
    %                   For sources with MITER>1, SN_ITER1/SN > ~2 marks a
    %                   likely residual of a PSF-subtracted extended source
    %                   (e.g., a galaxy): the original image there is
    %                   dominated by the subtracted source, not by the new
    %                   one (issue #1113). Do not apply it to MITER=1, where
    %                   SN includes the source noise and the ratio of bright
    %                   stars exceeds 1. If empty, the column is not added.
    %                   Default is 'SN_ITER1'.
    %            'RedoUpIter' - If non-empty, run an additional bright-
    %                   sources-only refinement step using iterations up
    %                   to this index. The brightest catalog is then
    %                   updated with aperture & PSF photometry on the
    %                   faint-subtracted image. Default is [].
    %            'ColPsfFlux' - Catalog column for PSF flux (updated by
    %                   the RedoUpIter refinement). Default is 'FLUX_PSF'.
    %            'ColPsfFluxErr' - As above for PSF flux error.
    %                   Default is 'FLUXERR_PSF'.
    %            'ColPsfMag' - PSF magnitude column. Default is 'MAG_PSF'.
    %            'ColPsfMagErr' - PSF magnitude-error column.
    %                   Default is 'MAGERR_PSF'.
    %            'ColPsfSN' - PSF-fit S/N column. Default is 'SN'.
    %            'ColPsfChi2' - Reduced chi-square column of the PSF fit
    %                   (chi^2/d.o.f.). Default is 'PSF_CHI2DOF'.
    %            'ColFlux' - Base name for aperture-flux columns;
    %                   numeric suffixes are appended per aperture radius
    %                   (e.g. FLUX_APER_1, ...). Default is 'FLUX_APER'.
    %            'ColFluxErr' - Base name for aperture-flux-error columns.
    %                   Default is 'FLUXERR_APER'.
    %            'ColMag' - Base name for aperture-magnitude columns.
    %                   Default is 'MAG_APER'.
    %            'ColMagErr' - Base name for aperture-magnitude-error
    %                   columns. Default is 'MAGERR_APER'.
    %
    %            --- Photometric calibration ---
    %            'ZP' - Photometric zero point used for converting fluxes
    %                   to luptitude-like magnitudes in PSF and aperture
    %                   photometry. Default is 25.
    %
    %            --- Miscellaneous ---
    %            'AddSkyCoo' - Add RA, Dec sky coordinates to the final
    %                   catalog using the AstroImage WCS, if present.
    %                   Default is true.
    %            'CreateNewObj' - If true, operate on a deep copy of the
    %                   input AstroImage stack; if false, modify the
    %                   input in-place. Default is false.
    %            'Verbose' - Print progress / diagnostics to the console.
    %                   Default is false.
    %            'WriteDs9Regions' - Write DS9 region files with the
    %                   extracted sources at each iteration.
    %                   Default is false.
    %            'AddSrcStat2Header' - Write source-extraction summary
    %                   keywords (NSTARS, M_CHI2D) into the image header.
    %                   Default is true.
    %            'KeyNsrc' - Header keyword used for the number of
    %                   extracted sources when AddSrcStat2Header=true.
    %                   Default is 'NSTARS'.
    %            'KeyMedChi2Dof' - Header keyword used for the median
    %                   PSF-fit reduced chi-square. Default is 'M_CHI2D'.
    %
    %            --- Streak detection ---
    %            'SearchStreaks' - Search for streaks in the first
    %                   iteration. Default is false.
    %            'detectStreaksLSDArgs' - Extra args to
    %                   imUtil.streaks.detectStreaksLSD. Default is {}.
    %
    %            --- Performance ---
    %            'UseMex' - Use MEX routines where available.
    %                   Default is false.
    %
    % Output : - (Result) An AstroImage array, same size as the input
    %            Obj, in which the Image, Back, Var, PSF and CatData
    %            properties are updated by the multi-iteration PSF source
    %            extraction.
    %          - (SourceLess) An AstroImage array containing copies of
    %            the input images with the final (last-iteration)
    %            source-subtracted images stored in the Image property.
    %            Returned only if requested (nargout>1).
    %          - (SubtractedImage) A numeric cube of size [Ny, Nx, Niter]
    %            containing, for each processed AstroImage, the
    %            subtracted image after each iteration of the algorithm.
    %            Returned only if requested (nargout>2).
    %
    % Author : Eran Ofek (2025 Nov)
    % Example: [AI1,AI2] = imProc.sources.multiIterExtractor(AI);
    %          AI1 = imProc.sources.multiIterExtractor(AI, 'Threshold',[300 30 5]);
    %          AI1 = imProc.sources.multiIterExtractor(AI, 'MethodBS','old', 'AddBackNoise',true);

    arguments
        Obj 

        Args.SumMethodPSF              = 'median';
        Args.MethodPSF                 = 'new';
        Args.ShiftMethod               = 'fft'; % 'lanczos3' | 'fft' (issue #1258)

        Args.PsfPhotMethod             = 'legacy';

        % pre subtraction treatment
        Args.ExcludeEmpty              = false;  % if true, will not keep the shape
        Args.BitDict                   = BitDictionary('BitMask.Image.Default');
        Args.JD                        = [];
        Args.KeyJD                     = [];
        Args.Gain                      = [];   % EFFECTIVE gain [e-/ADU] (g*N for a mean coadd of N frames); if empty or non-finite read from KeyGain header. See issues #1251, #1175.
        Args.KeyGain                   = 'GAIN';
        Args.KeyNcoadd                 = 'NCOADD';  % informational only; no longer scales the noise (issue #1251)

        % background and variance measurement:
        Args.backVarArgs               = {'Block',[256 256], 'Method',@imUtil.background.modeVar_LogHist, 'MethodArgs',{{'MinVal',10, 'MaxVal',6000},{}}};
        Args.UpdateHeaderDataBkgVar    = true;
        Args.ReCalcBackIter            = []; % list of iterations k after which to re-estimate the sky (working copy only; issue #1095)

        % measure PSF
        Args.ReCalcPsfIter             = [];  % Index of iterations in which to re-calc PSF; if UseOriginalPSF=true, then no need to set this to 1.
        Args.UseOriginalPSF logical    = true;   % use the PSF already attached to the input AstroImage
        Args.populatePSFArgs cell      = {'CropByQuantile',false, 'SuppressWidth',3, 'SmoothWings',false}; % {'CropByQuantile',true,'Quantile',0.5}
        Args.WingsMethod       (1,:) char = 'analytic';  % wing model of the MAIN (photometry/
                                                % subtraction) PSF, forwarded to populatePSF:
                                                % 'analytic' (uniPSF default: power-law wings,
                                                % exponent via populatePSFArgs 'WingsPowerLaw') |
                                                % 'empirical' (legacy production) | 'cosbell'.
                                                % 'analytic' + BuildDetectionPSF=false = the
                                                % uniPSF scheme (same core+analytic-wing
                                                % PSF for discovery AND fluxes) - the default.
                                                % Legacy two-PSF production recipe (escape hatch):
                                                %   Legacy2PSF = {'WingsMethod','empirical', ...
                                                %     'BuildDetectionPSF',true, 'PsfAnnulus',[10 12], ...
                                                %     'populatePSFArgs',{'CropByQuantile',false, ...
                                                %     'SuppressWidth',3, 'SmoothWings',false, ...
                                                %     'WingsPowerLaw',2, 'EllipticalWings',false, ...
                                                %     'SkipEllipticityFallback',false}};
        Args.BuildDetectionPSF logical = false; % build the separate flat-winged detection-PSF slice
                                                % (Purpose=2; the legacy two-PSF scheme). Default
                                                % FALSE = uniPSF: detection runs on the SAME
                                                % truthful photometry PSF; getPSF's 'Purpose'
                                                % request is then a documented no-op.
        Args.WingProfile               = [];  % precomputed visit-level wing shape(s) from imProc.psf.visitWingProfile
                                              % (struct with .Radius/.Value/.Success; scalar, or one per input
                                              % object). Forwarded to imProc.psf.populatePSF: with
                                              % WingsMethod='empirical' the wing SHAPE is shared while each
                                              % epoch keeps its own core (removes per-epoch wing-estimation
                                              % noise from the PSF normalization). Empty (default) -> legacy
                                              % per-image wing calibration.
        Args.RadiusPSF                 = 12;
        Args.AperRadius                = [3, 5, 6, 7];
        Args.Annulus                   = [10 12];
        Args.PsfAnnulus                = [16 20];  % [Rin, Rout] background annulus for the PSF-star stamps
                                              % (imProc.psf.populatePSF), decoupled from the photometry
                                              % 'Annulus'. The stamp annulus sits on the PSF star's own
                                              % wing, so a larger radius ([16 20], the uniPSF default;
                                              % buildPSF enlarges the cutouts to cover it) lowers the
                                              % per-stamp background and preserves the wings. [] -> use
                                              % Args.Annulus (legacy single-annulus behavior).
        Args.MomentsMethod             = 'mex';  %'legacy'|'mex'
        Args.AperPhotMethod            = 'interp';  % 'simple'|'interp'
        Args.PhotBackNoMoat(1,1) logical = false;  % measure iterations >1 on Back without the models of the earlier iterations (issue #1553)
        Args.BrightAnnulusFlux         = Inf;      % aperture background from BrightAnnulus for sources above this aperture flux; Inf - off (issue #1514)
        Args.BrightAnnulus             = [40 50];  % [Rin, Rout] of the annulus for the sources above BrightAnnulusFlux
        Args.momentsArgs cell          = {}; % pass-through to imUtil.sources.moments (MomentsMethod='mex'): e.g. 'SigmaWidth','MaxRadiusM2','HalfSize','TruncateSigma'. Default {} = moments.m defaults (tuned for LAST ~2px FWHM). For an oversampled PSF (e.g. PAST) scale SigmaWidth/MaxRadiusM2/HalfSize to the PSF size, else the weighted centroid and 2nd moments truncate the PSF.
        Args.MomPar                    = {};
        Args.MomRadius                 = [4];  % [pix] for each iteration % recommended MomRadius = 1.7 * FWHM ~ 3.8 (for LAST!) - used in MomentsMethod='legacy'

        Args.ThresholdPSF              = 100;
        Args.RangeSN                   = [50 1000];
        Args.PsfRefXY                  = [];         % [X,Y] of real stars for the PSF star selection (issue #1514)
        Args.InitPsf                   = @imUtil.kernel2.gauss
        Args.InitPsfArgs cell          = {[0.1; 1.5]}; %{[0.1;1.0;1.5]};  
        Args.ConvFunExtendedPSF        = []; %@imUtil.kernel2.sersic;
        Args.ConvFunExtendedPSF_Args   = {[0.5 2 1]}; 
        
        
        % PSF fitting
        
        Args.psfFitPhotArgs            = {};
        %Args.suppressEdgesArgs         = {'Fun',@imUtil.kernel2.cosbell, 'FunPars', [9, 10], 'Norm', true};
        Args.UsePSFInterpolant         = false;
        Args.FitRadius                 = [3];% PSF fit radius at each iteration
        Args.MaxIter                   = 8;
        Args.mexCutout                 = true;
        Args.CleanSN                   = 4;  % remove sources below this SN (PSF fitting S/N).
        Args.KeyCleanSN                = 'SN';
        Args.CleanSNRealNoise(1,1) logical = false;  % CleanSN in units of the real noise of a PSF flux (issue #1578)
        Args.psfNoiseFactorArgs cell   = {};
        Args.MaxSubtractFluxRatio      = 200; % reject a source from this iteration's subtraction model if |Res.Flux| > this * max(FLUX_XYPEAK, noise floor) -- guards against psfFitPhot divergence corrupting the image for later iterations

        % source detection:        
        Args.FindWithEmpiricalPSF logical = true;
        Args.PsfFunPar cell            = {[0.1;1.0;1.5]};  % search for sources                 
        Args.Threshold                 = [500 50 5]; % [50 16.5 5]; % in sigma, this also specifies the # of iterations   
        Args.ColCell cell              = {'XPEAK','YPEAK',...
                                          'X1', 'Y1',...
                                          'X2','Y2','XY',...
                                          'SN','BACK_IM','VAR_IM',...
                                          'BACK_ANNULUS', 'STD_ANNULUS', ...
                                          'FLUX_APER', 'FLUXERR_APER',...
                                          'MAG_APER', 'MAGERR_APER',...
                                          'FLUX_XYPEAK'};
        Args.ColNamesX                 = AstroCatalog.DefNamesX;
        Args.ColNamesY                 = AstroCatalog.DefNamesY;
        

        % source cleaning and mask
        Args.RemoveEdgeDist            = 0;  % NaN for non removal
        Args.FlagCR                    = true;
        Args.maskCR_Args               = {};
        Args.FlagDiffXY                = true;
        Args.maskDiffXY_Args           = {};

        % add back/var noise -  Bright stars increase back/var
        Args.AddBackNoise              = true;
        Args.ScatteredLightFrac = 0.05;

        
        % Column names to add the catalog
        Args.ColRA                     = 'RA';
        Args.ColDec                    = 'Dec';
        Args.ColPITER                  = 'MITER';  % column name for the iteration index of the PSF multi-iteration
        Args.ColSNIter1                = 'SN_ITER1'; % column name for the first-iteration matched-filter S/N (issue #1113); empty - not added

        % cleaning of the subtracted image:        
        %Args.RemoveMasked              = false;  % the input AI.Mask should be filled, but seems like this filter does not influence the result much ? 
        %Args.RemovePSFCore             = false;  % not decided if this is useful and correct

        Args.RedoUpIter = [];
        

        Args.ColPsfFlux        = 'FLUX_PSF';
        Args.ColPsfFluxErr     = 'FLUXERR_PSF';
        Args.ColPsfMag         = 'MAG_PSF';
        Args.ColPsfMagErr      = 'MAGERR_PSF';
        Args.ColPsfSN          = 'SN';
        Args.ColPsfChi2        = 'PSF_CHI2DOF';
        Args.ColFlux           = 'FLUX_APER';
        Args.ColFluxErr        = 'FLUXERR_APER';
        Args.ColMag            = 'MAG_APER';
        Args.ColMagErr         = 'MAGERR_APER'
        
        Args.ZP                = 25;
        % Flux->magnitude conversion for all MAG_* columns produced here and
        % by the called extractors: 'lup' - convert.luptitude | 'mag' -
        % convert.magnitude (NaN for non-positive flux).
        Args.MagType char {mustBeMember(Args.MagType, {'lup','mag'})} = 'lup';

       
        % miscellaneous:
        %Args.DeleteInputCatalog        = true;  % delete the catalog property from the input AI stack 
        Args.AddSkyCoo                 = true;  % add RA, Dec from the AstroImage WCS if it is present 
        Args.CreateNewObj              = false;   
        %Args.SaveSourcelessImage logical= false; % save the cleaned sourceless image as the second result
        Args.Verbose                   = false;  
        Args.WriteDs9Regions           = false;
        Args.AddSrcStat2Header         = true;
        Args.KeyNsrc                   = 'NSTARS';
        Args.KeyMedChi2Dof             = 'M_CHI2D';  % median of CHI2DOF over all stars 
        

        Args.SearchStreaks                 = false;
        Args.detectStreaksLSDArgs          = {};

        % --- Phase 2 of the single-PSF scheme: bright-star halo into Back/Var ---
        Args.BrightWingBack logical = false;  % add each bright star's wing/halo model into
                                              % Back and Var beyond the subtraction stamp
                                              % (via SourceImage, so the existing bookkeeping
                                              % applies it), and add a model-uncertainty
                                              % variance floor (BWB_ResidualFrac) inside it.
                                              % Kills the residual-wing plateau at its root and
                                              % makes the S/N map honest about subtraction
                                              % residuals near bright stars. Default false
                                              % (production path untouched).
        Args.BWB_MinFlux       = 1e5;         % FLUX_APER_3 threshold for "bright" stars
        Args.BWB_AnnulusR      = [10 12];     % data annulus [pix] anchoring the halo amplitude
                                              % (imUtil.sources.mex.fluxAtRadius on the
                                              % pre-subtraction image, minus local Back)
        Args.BWB_MaxR          = 100;         % halo extent [pix]
        Args.BWB_ResidProfile  = [2e-2 2e-2 2e-2 2e-2 8e-3 4e-3 2.5e-3 1.5e-3 1.0e-3 6e-4 5e-4 4e-4 3.5e-4];
                                              % residual-sigma radial profile, as FRACTION OF THE
                                              % STAR'S PEAK, on integer radii r = 0..numel-1.
                                              % Per bright star, (BWB_ResidScale * Profile(r) *
                                              % Peak)^2 is ADDED TO VAR within that radius - the
                                              % model-uncertainty floor that makes the S/N map
                                              % honest about subtraction residuals near cores.
                                              % Default measured on LAST subtracted images
                                              % (field 1677, r=3..12; held flat inside r<3).
        Args.BWB_ResidScale    = 1;           % overall multiplier of BWB_ResidProfile
        Args.BWB_FallbackAlpha = 5;           % halo power-law index when no visit-level wing
                                              % profile is available (WingProfile empty or
                                              % Success=false, e.g. fallback crops)
        Args.BWB_InnerCut      = [];          % inner radius [pix] of the applied halo. The
                                              % spliced PSF's edge taper rolls the SUBTRACTION
                                              % model off from ~RadiusPSF-3 to RadiusPSF, so the
                                              % real wing is only partially subtracted there -
                                              % a systematic positive residual annulus (measured:
                                              % variant-only detections ringing at r=9-11 on the
                                              % dense field). Empty (default) -> RadiusPSF-3, so
                                              % the halo covers the taper zone; RadiusPSF
                                              % restores the original stamp-edge cut.

        % --- one-PSF scheme: core/wing split routing of the subtraction model ---
        Args.SplitWingRouting logical = false; % subtract only the CORE (r<=splice) part of each
                                              % source's model from the image; route the WING part
                                              % (r>splice, smootherstep seam over 3 pix) to Back/Var
                                              % ONLY. The standard bookkeeping enters the full model
                                              % on both sides (Image-= / Back+=), leaving
                                              % (I-B) = -2*model inside the stamp - a "moat" that is
                                              % harmless for clipped wings but swallows real close
                                              % companions (r=8-10 pix) when the wings are truthful
                                              % (the one-PSF model). Splitting keeps re-detection
                                              % suppression for the core, while beyond the splice the
                                              % real wing light stays in the image and the model wing
                                              % sits in Back, so (I-B)~0 and companions survive.
                                              % "The image loses only cores; the background owns all
                                              % wings." Default false = legacy full-model routing.
        Args.SWR_SpliceFrac    = 3e-3;        % peak fraction defining the splice radius on the
                                              % photometry PSF (same convention as the wingsFix
                                              % WingsThreshold); used when SWR_SpliceRadius is empty
        Args.SWR_SpliceRadius  = [];          % [pix] fixed core/wing splice radius; empty ->
                                              % imUtil.psf.radiusAtFraction(PSF, SWR_SpliceFrac)
                                              % per image (falls back to full-model routing if the
                                              % radius is not finite)

        % Bright stars back/var adjustment:
        Args.BS_R     = (0:1:1500)+0.1;
        Args.BS_BackMaxR  = 1501;
        Args.BS_Par   = [0.57111      -4.1984       4.7473];
        Args.BS_Prof  = @(Par, R) 10.^polyval(Par,log10(R));
        Args.BS_PL    = 1.0;
        Args.MethodBS = 'unipsf';
        Args.BS_ColFlux = 'FLUX_APER_4';
        Args.BS_AnnulusR    = [10 12];  % MethodBS='unipsf': annulus [pix] of the star's light that sets the halo amplitude
        Args.BS_SkyAnnulusR = [16 20];  % MethodBS='unipsf': annulus [pix] for the noise
        Args.BS_FarAnnulusR = [40 50];  % MethodBS='unipsf': annulus [pix] of the local level around the star (issue #1470)
        Args.BS_TrigNoise   = 'local';  % MethodBS='unipsf': trigger noise, 'local' (includes unresolved stars) | 'white' (issue #1470)
        Args.BS_TrigNsigma  = 3;        % MethodBS='unipsf': halo added if the annulus light > N x the noise of its median
        Args.BS_CoreSat     = true;     % MethodBS='unipsf': for saturated stars, add the profile also inside the PSF stamp
        Args.BS_ReMeasureBack(1,1) logical = false;  % MethodBS='unipsf': do not count the smooth halo light twice in Back (issue #1578)
        Args.BS_ReMeasureBackArgs cell     = {'Method','backBertinLowerRMS', 'MethodArgs',{}};
        Args.IsBackSub   = false;   % If true, the bright-star VarFactor is the analytic 1/(Gain*NcoaddFactor); if false it is estimated empirically as Var/Back (both = 1/effective-gain). See issue #1251.
        Args.AddExtraBack   = true;
        Args.AddExtraVar    = true;
        Args.NcoaddFactor   = 1;    % optional tuning multiplier on the analytic bright-star VarFactor (IsBackSub=true); default 1. No longer the coadd count (issue #1251).

        Args.UseMex                        = false;


        %--- Extednded PSF ---
        Args.PopExtended               = false;
        Args.ExtendedSize              = [1501 1501];
        Args.Alpha                     = 1;
    end

    % PSF-stamp background annulus defaults to the photometry annulus, so the
    % legacy single-Annulus behavior is preserved when PsfAnnulus is not set.
    if isempty(Args.PsfAnnulus)
        Args.PsfAnnulus = Args.Annulus;
    end

    %Args.BS_R = Args.BS_R(Args.BS_R<Args.BS_MaxR);

    if isa(Args.BS_Prof, 'function_handle')
        BS_RadProf = Args.BS_Prof(Args.BS_Par, Args.BS_R);
        %loglog(R,10.^polyval([Par],log10(R)))
        
        Ibsr = find(Args.BS_R<1, 1, 'last'); %min(Args.AperRadius),1,'last');
        BS_RadProf(1:Ibsr-1) = BS_RadProf(Ibsr);
        %Fbs = BS_RadProf>1e6;
        %BS_RadProf(Fbs) = 1e6;
    else
        BS_RadProf = Args.BS_Prof;
    end
    MaxRadius = ceil(max(Args.BS_R));
    
    % check consistency
    % if numel(Args.Threshold) > numel(Args.MomRadius) || numel(Args.Threshold) > numel(Args.FitRadius)
    %     error('The length of Args.Threshold does must comply with that of Args.MomRadius');
    % end
    Niter = numel(Args.Threshold);
    Nobj  = numel(Obj);

    % repair some parameters if needed: 
    Args.MomRadius = Args.MomRadius(:).*ones(Niter,1);
    Args.FitRadius = Args.FitRadius(:).*ones(Niter,1);
    
    % create a new object if requested  
    if Args.CreateNewObj
        Result = Obj.copy;
    else
        Result = Obj;
    end
     
    % exclude objects with empty images
    if Args.ExcludeEmpty
        FlagEmptyImage = Result.isemptyProperty('Image');
        Result         = Result(~FlagEmptyImage);
    end

    if isempty(Args.JD)
        JD = Result.julday('KeyJD',Args.KeyJD);
    else
        JD = Args.JD;
    end
    
    % measure background and variance if it is missing
    FlagBack = Result.isemptyProperty('Back') | Result.isemptyProperty('Var');
    if any(FlagBack)
        % redo everything - will keep the shape
        Result = imProc.background.backVar(Result, 'AddHeaderInfo', Args.UpdateHeaderDataBkgVar, Args.backVarArgs{:});
    end
    
    % measure PSF if it does not exist or if the user requested to re-calc
    % NB: if the input catalog is empty, the catalog struct need for PSF measurements
    % will be generated inside imUtil.psf.constructPSF by imUtil.sources.findSources 
    % at Threshold > 20 sigma, but the object's catalog property will not be populated
    FlagPSF = Result.isemptyPSF | ~Args.UseOriginalPSF; 
    if any(FlagPSF)
        % redo everything - keep the shape:
        [Result] = imProc.psf.populatePSF(Result,...
                                                   Args.populatePSFArgs{:},...
                                                   'Method',Args.MethodPSF,...
                                                   'SumMethod',Args.SumMethodPSF,...
                                                   'ShiftMethod', Args.ShiftMethod,...
                                                   'RadiusPSF',Args.RadiusPSF,...
                                                   'Annulus',Args.PsfAnnulus,...
                                                   'WingProfile',Args.WingProfile,...
                                                   'ThresholdPSF',Args.ThresholdPSF,...
                                                   'RefXY',Args.PsfRefXY,...
                                                   'RangeSN',Args.RangeSN,...
                                                   'InitPsf',Args.InitPsf,...
                                                   'InitPsfArgs',Args.InitPsfArgs,...
                                                   'RePopulatePSF',true,...
                                                   'PopExtended',Args.PopExtended,...
                                                   'ExtendedSize',Args.ExtendedSize,...
                                                   'WingsMethod',Args.WingsMethod,...
                                                   'BuildDetectionPSF',Args.BuildDetectionPSF,...
                                                   'Alpha',Args.Alpha);
    end
    


    % delete the object's input catalog 
    % if the catalog is not removed, it may conflict with the new ones 
    FlagPopCat = Result.sizeCatalog>0;
    if any(FlagPopCat)
        Result(FlagPopCat).deleteProp('CatData');
    end
    
    % Define AstroImage of subtracted sources
    if nargout>1
        ExtraOutput = true;
    else
        ExtraOutput = false;
    end
    if ExtraOutput
        SourceLess = AstroImage(size(Result));   
    end

    % get GAIN and NCOADD
    Keys = Result.getStructKey({Args.KeyGain, Args.KeyNcoadd});
    

    % find and measure sources using multi-iteration PSF fitting    
    FWHM = nan(Nobj,1);
    for Iobj=1:1:Nobj
        if Args.Verbose
            fprintf('Image %d of %d \n',Iobj,Nobj);
        end    
        %Result(Iobj).Table = [];
        FWHM(Iobj) = Result(Iobj).PSFData.fwhm;
      
        % a non-finite Gain argument (e.g., an unknown coadd gain) falls
        % back to the header, as it would make every flux error NaN (issue #1175)
        if isempty(Args.Gain) || ~all(isfinite(Args.Gain))
            if isnan(Keys(Iobj).(Args.KeyGain))
                Gain = 1;
            else
                Gain = Keys(Iobj).(Args.KeyGain);
            end
        else
            Gain = Args.Gain;
        end
        if isnan(Keys(Iobj).(Args.KeyNcoadd))
            Ncoadd = 1;
        else
            Ncoadd = Keys(Iobj).(Args.KeyNcoadd);
        end
        


        % PSFTemplate = Args.InitPsf(Args.InitPsfArgs{:});
        % PSFTemplate = repmat(single(0), )

        
        % we need a deep copy here, otherwise, the initial image is not kept in the AI!
        AI              = Result(Iobj).copy;                                    % this AI will be iterated for each Obj 
        AI.CatData      = [];
        %AI.Table        = [];
        Cat             = AstroCatalog([1 Niter]);                              % catalogs produced at each iter, merged afterwards

        % sky part of AI.Back/AI.Var; the rest is added by the iterations
        % (kept only when a sky re-estimation is requested, issue #1095)
        if any(Args.ReCalcBackIter < Niter)
            BackSky = AI.Back;
            VarSky  = AI.Var;
        end
        
        SizeImage       = size(AI.ImageData.Image);

        if Args.UseMex
            % SourceImage     = zeros(SizeImage(1), SizeImage(2), Niter, 'like',AI.ImageData.Data);    % source image after each iteration
            % SumSourceImage  = zerso(SizeImage(1), SizeImage(2), 'like',AI.ImageData.Data);    % source image after each iteration
            % if ExtraOutput
            %     SubtractedImage = zeros(SizeImage(1), SizeImage(2), Niter, 'like',AI.ImageData.Data);    % subtracted image after each iteration
            % end

            %ClassI = class(AI.ImageData.Data);
            % FROM SOME reasons using zeros or allocateUninit fails the
            % function.
            SourceImage     = repmat(single(0), SizeImage(1), SizeImage(2), Niter);    % source image after each iteration
            %SumSourceImage  = repmat(single(0), SizeImage(1), SizeImage(2));    % source image after each iteration
            if ExtraOutput
                SubtractedImage = repmat(single(0), SizeImage(1), SizeImage(2), Niter);    % subtracted image after each iteration
            end 

            
            %SourceImage     = tools.array.mex.allocateUninit([SizeImage(1), SizeImage(2), Niter], ClassI);    % source image after each iteration
            %SumSourceImage  = tools.array.mex.allocateUninit([SizeImage(1), SizeImage(2)], ClassI);    % source image after each iteration
            %if ExtraOutput
            %    SubtractedImage = tools.array.mex.allocateUninit([SizeImage(1), SizeImage(2), Niter], ClassI);    % subtracted image after each iteration
            %end
        else
            %ClassI = class(AI.ImageData.Data);
            SourceImage     = repmat(single(0), SizeImage(1), SizeImage(2), Niter);    % source image after each iteration
            %SumSourceImage  = repmat(single(0), SizeImage(1), SizeImage(2));    % source image after each iteration
            if ExtraOutput
                SubtractedImage = repmat(single(0), SizeImage(1), SizeImage(2), Niter);    % subtracted image after each iteration
            end 

            % SourceImage     = zeros(SizeImage(1), SizeImage(2), Niter, 'like',AI.ImageData.Data);    % source image after each iteration
            % SumSourceImage  = zerso(SizeImage(1), SizeImage(2), 'like',AI.ImageData.Data);    % source image after each iteration
            % if ExtraOutput
            %     SubtractedImage = zeros(SizeImage(1), SizeImage(2), Niter, 'like',AI.ImageData.Data);    % subtracted image after each iteration
            % end
        end

        % Detection-purpose PSF slice: if the PSF was built with
        % BuildDetectionPSF=true, this is the analytic/Alpha=2 wing splice
        % validated safe against the #1103 bogus-detection-ring artifact
        % (see imUtil.psf.buildPSF). If not (e.g. an object populated
        % without that option), getPSF's 'Purpose' request is a no-op and
        % this is just the plain PSF, same as before.
        DetectionPSFStamp = AI.PSFData.getPSF('PsfArgs',{'Purpose',2});
        SizePSF = size(DetectionPSFStamp);

        % Phase-2 halo profile for this object (visit wing shape, power-law
        % extended; zeroed inside the subtraction stamp to avoid double
        % counting with the stamp model that is already added to Back/Var).
        if Args.BrightWingBack
            if isempty(Args.WingProfile)
                WingProfBWB = [];
            else
                WingProfBWB = Args.WingProfile(min(Iobj, numel(Args.WingProfile)));
            end
            if isempty(Args.BWB_InnerCut)
                BWB_CutR = Args.RadiusPSF - 3;   % cover the stamp-edge taper zone
            else
                BWB_CutR = Args.BWB_InnerCut;
            end
            [BWB_Prof, BWB_ShapeAnchor] = i_buildHaloProfile(WingProfBWB, ...
                Args.BWB_MaxR, BWB_CutR, mean(Args.BWB_AnnulusR), Args.BWB_FallbackAlpha);
        end
        SNIter1 = [];   % first-iteration S/N map, per object (issue #1113)
        SNFactor = 1;   % real / assumed noise of a PSF flux, per object (issue #1578)
        if isempty(AI.PSFData.DataPSF)
            % No PSF - do not look for stars!
            % See issue #963 - consider calling findMeasureSources

        else
            for Iiter=1:1:Niter     
    
                if Iiter==1
                    SearchStreaks = Args.SearchStreaks;
                else
                    SearchStreaks = false;
                end
                % Back for the measurement of the new sources: without the
                % models of the earlier iterations, which are already
                % subtracted from the image (issue #1553). Empty - use Back.
                UsePhotBack = Args.PhotBackNoMoat && Iiter>1;
                if UsePhotBack
                    BackDet  = AI.BackData.Image;
                    BackPhot = BackDet - sum(SourceImage(:,:,1:Iiter-1),3);
                else
                    BackPhot = [];
                end

                % find sources (without background recalculation) with the empirical PSF or with a set of Gaussians                     
                % in each case the sources identified as CRs are removed from the catalog
                % NB: 1. If 'Psf' is provided, this parameter overrides the PsfFun input argument
                %     2. When a PSF stamp is used for source detection, the output catalog does not contain SN_3, just SN_1 and SN_2!                
                if Args.FindWithEmpiricalPSF                   
                    
                    if Iiter==1
                        
                        if ~isempty(Args.ConvFunExtendedPSF)
                            ConvExtended = Args.ConvFunExtendedPSF(Args.ConvFunExtendedPSF_Args{:}, SizePSF);
                            PSFTemplate = repmat(single(0), [SizePSF, 3]);
                            PSFTemplate(:,:,3) = conv2(DetectionPSFStamp, ConvExtended, 'same');
                        else
                            PSFTemplate = repmat(single(0), [SizePSF, 2]);
                        end

                        PSFTemplate(:,:,1) = Args.InitPsf(Args.InitPsfArgs{1}(1),size(AI.PSF)); % a narrow delta-like PSF for CR rejection
                        PSFTemplate(:,:,2) = DetectionPSFStamp; % detection-purpose PSF (see above)
                        
                        % check the information content overlap between the PSF
                        % and extended PSF:
                        % tools.math.filter.infoOverlapFilters(squeeze(PSFTemplate(:,:,3)),squeeze(PSFTemplate(:,:,2)))
    
                        %PSFTemplate = AI.PSF; % the empirical PSF
                        
                    end
    
                    [AI,Streaks] = imProc.sources.findMeasureSources(AI,'MeasureBackIm',BackPhot,'Threshold', Args.Threshold(Iiter),'ReCalcBack',false,...
                                                              'RemoveEdgeDist',Args.RemoveEdgeDist,...
                                                              'MomPar',{'MomRadius',Args.MomRadius(Iiter)},...
                                                              'AperRadius',Args.AperRadius,...
                                                              'Annulus',Args.Annulus,...
                                                              'MomentsMethod',Args.MomentsMethod,...
                                                              'AperPhotMethod',Args.AperPhotMethod,...
                                                              'momentsArgs',Args.momentsArgs,...
                                                              'Psf',PSFTemplate,...
                                                              'FlagCR',Args.FlagCR,'maskCR_Args',Args.maskCR_Args,...
                                                              'FlagDiffXY',Args.FlagDiffXY, 'maskDiffXY_Args',Args.maskDiffXY_Args,...
                                                              'ColCell',Args.ColCell,...
                                                              'ColNamesX',Args.ColNamesX,...
                                                              'ColNamesY',Args.ColNamesY,...
                                                              'BitDict',Args.BitDict,...
                                                              'Gain',Gain,...
                                                              'JD',JD(Iobj),...
                                                              'ZP',Args.ZP,...
                                                              'MagType',Args.MagType,...
                                                              'SearchStreaks',SearchStreaks,...
                                                              'detectStreaksLSDArgs',Args.detectStreaksLSDArgs);
                   
                    ColSN = 'SN_2';   
                    if Iiter==1
                        Result(Iobj).Streaks = Streaks;
                    end
                    %clear PSFTemplate
                else
                    [AI,Streaks] = imProc.sources.findMeasureSources(AI,'MeasureBackIm',BackPhot,'Threshold', Args.Threshold(Iiter),'ReCalcBack',false,...
                                                              'RemoveEdgeDist',Args.RemoveEdgeDist,...
                                                              'MomPar',{'MomRadius',Args.MomRadius(Iiter)},...
                                                              'AperRadius',Args.AperRadius,...
                                                              'Annulus',Args.Annulus,...
                                                              'MomentsMethod',Args.MomentsMethod,...
                                                              'AperPhotMethod',Args.AperPhotMethod,...
                                                              'momentsArgs',Args.momentsArgs,...
                                                              'PsfFunPar',Args.PsfFunPar,...
                                                              'FlagCR',Args.FlagCR,...
                                                              'maskCR_Args',Args.maskCR_Args,...
                                                              'FlagDiffXY',Args.FlagDiffXY,...
                                                              'maskDiffXY_Args',Args.maskDiffXY_Args,...
                                                              'ColCell',Args.ColCell,...
                                                              'BitDict',Args.BitDict,...
                                                              'JD',JD(Iobj),...
                                                              'ZP',Args.ZP,...
                                                              'MagType',Args.MagType,...
                                                              'SearchStreaks',SearchStreaks,...
                                                              'detectStreaksLSDArgs',Args.detectStreaksLSDArgs);
                   
                    if Iiter==1
                        Result(Iobj).Streaks = Streaks;
                    end
                    ColSN = 'SN_2';
                end % if Args.FindWithEmpiricalPSF

                % background of the bright stars from a wider annulus (issue #1514)
                if isfinite(Args.BrightAnnulusFlux)
                    if isempty(BackPhot)
                        ImageBS = AI.ImageData.Image - AI.BackData.Image;
                    else
                        ImageBS = AI.ImageData.Image - BackPhot;
                    end
                    AI.CatData = i_brightAnnulusBack(AI.CatData, ImageBS, Gain, Args);
                end

                % first-iteration S/N map of the detection template (the SN_2
                % layer), kept to test later-iteration sources (issue #1113)
                if Iiter==1 && ~isempty(Args.ColSNIter1)
                    if Args.FindWithEmpiricalPSF
                        TemplateIter1 = PSFTemplate(:,:,2);
                    else
                        TemplateIter1 = imUtil.kernel2.gauss(Args.PsfFunPar{:});
                        TemplateIter1 = TemplateIter1(:,:,min(2, size(TemplateIter1,3)));
                    end
                    SNIter1 = imUtil.filter.filter2_snBank(AI.ImageData.Image, AI.BackData.Image, AI.VarData.Image, TemplateIter1);
                end
                
                NumSrc = height(AI.CatData.Catalog);
                
                if Args.Verbose
                    fprintf('Iter. %d: S/N > %d, mean bkg = %.0f, mean var = %.0f, Nobj: %d\n',...
                                        Iiter,Args.Threshold(Iiter),mean(AI.Back,'all','omitnan'),mean(AI.Var,'all','omitnan'),NumSrc);
                end            
                % insert a column with iteration number into the source catalog
                %AI.CatData = insertCol(AI.CatData, repmat(Iiter,1,NumSrc)', Inf, 'ITER', {''});
                
                % measure the PSF (if we believe that the PSF is flux-dependent?) or use the previous one 
                ReCalcPSF = any(Args.ReCalcPsfIter==Iiter);
                if ReCalcPSF
                    %|| isempty(AI.PSF)
                    % per-object wing-profile slice (scalar serves all; array
                    % is indexed by this object's position, clipped at end)
                    if isempty(Args.WingProfile)
                        WingProfIter = [];
                    else
                        WingProfIter = Args.WingProfile(min(Iobj, numel(Args.WingProfile)));
                    end
                    AI = imProc.psf.populatePSF(AI,Args.populatePSFArgs{:},...
                                                    'Method',Args.MethodPSF,...
                                                    'Annulus',Args.PsfAnnulus,...
                                                    'RefXY',Args.PsfRefXY,...
                                                    'WingProfile',WingProfIter,...
                                                    'WingsMethod',Args.WingsMethod,...
                                                    'BuildDetectionPSF',Args.BuildDetectionPSF);
                end
                
                % PSF photometry
                if UsePhotBack
                    AI.BackData.Image = BackPhot;
                end
                %[Iobj Nobj]
                [AI, Res] = imProc.sources.psfFitPhot(AI,'ColSN',ColSN,...
                                                         'Gain',Gain,...
                                                         'FitRadius',Args.FitRadius(Iiter),...
                                                         'MaxIter',Args.MaxIter,...
                                                         'ZP',Args.ZP,...
                                                         'MagType',Args.MagType,...
                                                         'UseMex',Args.UseMex,...
                                                         'PsfPhotMethod',Args.PsfPhotMethod,...
                                                         'ShiftMethod',Args.ShiftMethod,...
                                                         Args.psfFitPhotArgs{:});  % produces PSFs shifted to RoundX, RoundY, so there is no need to Recenter
                if UsePhotBack
                    % the next detection uses the Back with all the models
                    AI.BackData.Image = BackDet;
                end

                % the real noise of a PSF flux, before the noise peaks found in
                % the last iteration are subtracted (issue #1578)
                if Args.CleanSNRealNoise && Iiter==Niter
                    SNFactor = i_noiseFactor(AI, [Cat(1:Iiter-1), AI.CatData], Args);
                end

                % Guard against PSF-fit divergence before it is baked into
                % this iteration's subtraction model and corrupts the image
                % for later iterations (see Args.MaxSubtractFluxRatio doc).
                if ~isempty(Res) && ~isempty(Res.Flux)
                    PeakFluxRef    = AI.CatData.getCol('FLUX_XYPEAK');
                    NoiseFloor     = sqrt(median(AI.Var(:), 'omitnan'));
                    ImplausibleFit = abs(Res.Flux(:)) > Args.MaxSubtractFluxRatio .* max(abs(PeakFluxRef(:)), NoiseFloor);
                    if any(ImplausibleFit)
                        Res.Flux(ImplausibleFit) = 0;
                    end
                end

                % use either a) interpolation (experimental) or b) FFT shift (obtained above as Res.ShiftedPSF) + edge suppression
                if Args.UsePSFInterpolant
                    ShiftedPSF = imUtil.trans.shift_interp(AI.PSFData.Data, Res.DX, Res.DY, 'Norm',true);
                    
                else
                    if isempty(Res)
                        ShiftedPSF = [];
                    else
                        ShiftedPSF = Res.ShiftedPSF;
                    end
                    % already done in PSF construction
                    %ShiftedPSF = imUtil.psf.suppressEdges(Res.ShiftedPSF, Args.suppressEdgesArgs{:}); 
                end            
        
                % subtract the newly found and measured sources:
                % 1. construct a source image
                % 2. subtract the source image from the current image
                SWR_WingLayer = [];   % wing part of the model when SplitWingRouting (Back/Var only)
                if isempty(ShiftedPSF)
                    % deals with no stars found in iteration
                    SourceImage(:,:,Iiter) = zeros(SizeImage, 'single');
                else

                    [CubePSF, XY]                = imUtil.art.createSourceCube(ShiftedPSF, [Res.RoundY Res.RoundX], Res.Flux, ...
                                                                                'Recenter', false,'FixPSFWings',false);

                    %CubePSF = imUtil.psf.mex.cosbellTaper(CubePSF,[9 11]);
                    %SourceImage(:,:,Iiter)       = imUtil.art.addSources(zeros(SizeImage, 'single'), permute(CubePSF,[2,1,3]),XY,...
                    %                                                            'Oversample',[],'Subtract',false);

                    % Core/wing split of the model cube (see Args.SplitWingRouting):
                    % core weight 1 below the splice radius, smootherstep down to 0
                    % over 3 pix (the wingsFix seam convention). SourceImage gets
                    % only the core part; the wing part is rendered separately and
                    % added to Back/Var at the bookkeeping site below.
                    if Args.SplitWingRouting
                        if isempty(Args.SWR_SpliceRadius)
                            SWR_R = imUtil.psf.radiusAtFraction(AI.PSFData.getPSF, Args.SWR_SpliceFrac);
                        else
                            SWR_R = Args.SWR_SpliceRadius;
                        end
                        if isfinite(SWR_R)
                            [NyCu, NxCu, ~] = size(CubePSF);
                            [XgCu, YgCu] = meshgrid(1:NxCu, 1:NyCu);
                            RCu   = hypot(XgCu - (NxCu+1)/2, YgCu - (NyCu+1)/2);
                            tCu   = min(max((RCu - SWR_R)./3, 0), 1);
                            Wcore = 1 - (tCu.^3 .* (tCu.*(tCu.*6 - 15) + 10));
                            SourceImage(:,:,Iiter) = imUtil.art.addSources(zeros(SizeImage, 'single'), CubePSF.*Wcore, XY,...
                                                                                'Oversample',[],'Subtract',false);
                            SWR_WingLayer          = imUtil.art.addSources(zeros(SizeImage, 'single'), CubePSF.*(1-Wcore), XY,...
                                                                                'Oversample',[],'Subtract',false);
                        else
                            % no splice radius measurable -> legacy full-model routing
                            SourceImage(:,:,Iiter) = imUtil.art.addSources(zeros(SizeImage, 'single'), CubePSF, XY,...
                                                                                'Oversample',[],'Subtract',false);
                        end
                    else
                        SourceImage(:,:,Iiter)   = imUtil.art.addSources(zeros(SizeImage, 'single'), CubePSF, XY,...
                                                                                'Oversample',[],'Subtract',false);
                    end

                    % Phase 2: add bright-star halos into SourceImage. The
                    % existing bookkeeping then does the rest: the halo is
                    % subtracted from the working image AND added to
                    % Back/Var, so the residual wing plateau beyond the
                    % subtraction stamp is removed from (I-B) and its noise
                    % floor is honest. Amplitude is anchored on the DATA
                    % (annulus median minus local Back) so it is robust to
                    % saturated cores.
                    if Args.BrightWingBack && Iiter==1
                        ColDataB = AI.CatData.getColMulti({'XPEAK','YPEAK','FLUX_APER_3','FLUX_XYPEAK'});
                        SelB = isfinite(ColDataB(:,3)) & ColDataB(:,3) > Args.BWB_MinFlux & ...
                               isfinite(ColDataB(:,1)) & isfinite(ColDataB(:,2));
                        if any(SelB) && BWB_ShapeAnchor > 0
                            Xb = ColDataB(SelB,1);
                            Yb = ColDataB(SelB,2);
                            FluxAtR = imUtil.sources.mex.fluxAtRadius(AI.ImageData.Image, ...
                                          [Xb, Yb], Args.BWB_AnnulusR);
                            IndB    = sub2ind(size(AI.BackData.Image), ...
                                          max(min(round(Yb), size(AI.BackData.Image,1)),1), ...
                                          max(min(round(Xb), size(AI.BackData.Image,2)),1));
                            WingLev = FluxAtR(:) - double(AI.BackData.Image(IndB));
                            OkB = isfinite(WingLev) & WingLev > 0;
                            if any(OkB)
                                % Route the halo to Back/Var ONLY - not into
                                % SourceImage. The SourceImage path subtracts
                                % from the image AND adds to Back, leaving a
                                % -1x wing moat in (I-B) even for a perfect
                                % model (intentional for cores, wrong for the
                                % halo: it suppresses real companions sitting
                                % on the wing). With Back-only routing the
                                % real wing in I and the model in B cancel:
                                % (I-B) is flat, companions unaffected,
                                % residual deviations covered by the Var terms.
                                AmpB = WingLev(OkB) ./ BWB_ShapeAnchor;
                                HaloInc = imUtil.art.mex.addBrightSourceProfile( ...
                                    zeros(SizeImage, 'single'), single(Xb(OkB)), single(Yb(OkB)), ...
                                    single(AmpB), single(Args.BWB_MaxR.*ones(nnz(OkB),1)), ...
                                    single(BWB_Prof));
                                AI.BackData.Image = AI.BackData.Image + HaloInc;
                                AI.VarData.Image  = AI.VarData.Image  + HaloInc./Gain; % (Ncoadd.*Gain);  % Issue: #1251 - Removing Ncoadd
                            end

                            % residual-variance floor: subtraction residuals
                            % near a bright star's core scale with its PEAK
                            % (measured: ~2e-2 of peak at r=3 down to ~4e-4
                            % at r=12). Add (Profile(r)*Peak)^2 to Var so a
                            % residual bump is ~1 sigma of known model error
                            % rather than a many-sigma "detection". Var-only:
                            % must NOT enter SourceImage/Back.
                            % Saturation-immune scale: FLUX_XYPEAK is CLIPPED
                            % at saturation, under-scaling the floor for
                            % exactly the brightest hosts. Estimate the true
                            % peak from the (unclipped) measured wing level
                            % via the PSF's own peak-to-anchor-ring ratio,
                            % and take the larger of the two.
                            PeakB = ColDataB(SelB,4);
                            PsfPh = AI.PSFData.getPSF;   % photometry PSF (unit sum)
                            [NyPp, NxPp] = size(PsfPh);
                            [XgPp, YgPp] = meshgrid(1:NxPp, 1:NyPp);
                            RBpp  = round(hypot(XgPp-(NxPp+1)/2, YgPp-(NyPp+1)/2));
                            RingA = median(PsfPh(RBpp == round(mean(Args.BWB_AnnulusR))), 'omitnan');
                            if isfinite(RingA) && RingA > 0
                                Cpk = max(PsfPh(:)) ./ RingA;
                                PeakW = WingLev .* Cpk;   % true-peak estimate from the wing
                                Better = isfinite(PeakW) & PeakW > PeakB;
                                PeakB(Better) = PeakW(Better);
                            end
                            OkP   = isfinite(PeakB) & PeakB > 0;
                            if any(OkP)
                                ResProf2 = (Args.BWB_ResidScale .* Args.BWB_ResidProfile(:).').^2;
                                NresR    = numel(ResProf2) - 1;
                                VarInc = imUtil.art.mex.addBrightSourceProfile( ...
                                    zeros(SizeImage, 'single'), single(Xb(OkP)), single(Yb(OkP)), ...
                                    single(PeakB(OkP).^2), single(NresR.*ones(nnz(OkP),1)), ...
                                    single(ResProf2));
                                AI.VarData.Image = AI.VarData.Image + VarInc;
                            end
                        end
                    end

                    % add wings around bright stars
                    % if Iiter==1
                    %     ColData = AI.CatData.getColMulti({'XPEAK','YPEAK','FLUX_APER_3'});
                    %     % 
                    %     MinFluxFlag = ColData(:,3)>1e5;
                    %     X = ColData(MinFluxFlag,1);
                    %     Y = ColData(MinFluxFlag,2);
                    %     FluxAtR = imUtil.sources.mex.fluxAtRadius(AI.ImageData.Data, [X, Y], [10 12]);
                    %     [~,Ir]  = min(abs(Args.BS_R-10));
                    %     FluxNorm = FluxAtR./BS_RadProf(Ir);
                    %     SourceImage(:,:,Iiter) = imUtil.art.mex.addBrightSourceProfile(SourceImage(:,:,Iiter), X, Y, FluxNorm, Args.BS_BackMaxR.*ones(size(FluxNorm)), BS_RadProf);
                    % 
                    % end

                    %!!!!
                    %if Iiter>1
                    %SumSourceImage = SumSourceImage + SourceImage(:,:,Iiter);
                    %end
                end
                %!!!!
                %if Iiter>1
                Subtracted                   = AI.ImageData.Image - SourceImage(:,:,Iiter);  
                AI.Image                     = Subtracted; % replace the image with the subtracted image
                %end
                
                % optionaly set pixels with Mask > 0 to the background values (in practice this does not influence the result?)
                %if Args.RemoveMasked
                %    Ind = AI.Mask > 0;                
                %    Subtracted(Ind) = AI.Back(Ind);
                %end
    
                % NOT CLEAR WHAT IS THIS FOR?
                % optionaly set pixels with reconstructed source PSFs to the background values 
                %if Args.RemovePSFCore
                %    Ind = SourceImage(:,:,Iiter) > 0;
                %    Subtracted(Ind) = AI.Back(Ind); % need to be tested and improved to operate only on a 3x3 (5x5?) pixel core
                %end              
                            
                Cat(Iiter)                   = AI.CatData; 
                

                % add PITER to catalog
                Nsrc = size(Cat(Iiter).Catalog, 1);
                Cat(Iiter).insertCol(Iiter.*ones(Nsrc,1),Inf, Args.ColPITER,'');
                
                
                
                if ExtraOutput
                    SubtractedImage(:,:,Iiter)   = Subtracted; % populate the array of subtracted images 
                end
    
                % add local variance from the sources revealed at all the previous iterations
                % This is not enough - for bright stars the PSF is more
                % extended and the star edges are not subtracted
                
                %!!!!
                %AI.VarData.Image  = AI.VarData.Image  + SumSourceImage./(Ncoadd.*Gain);
                %AI.BackData.Image = AI.BackData.Image + SumSourceImage;  

                AI.VarData.Image  = AI.VarData.Image  + SourceImage(:,:,Iiter)./Gain; %(Ncoadd.*Gain);  % Issue: #1251
                AI.BackData.Image = AI.BackData.Image + SourceImage(:,:,Iiter);
                % (Phase-2 residual-variance floor is injected per bright
                % star in the Iiter==1 block above - it scales with the
                % star's PEAK, not with the local model value.)

                % SplitWingRouting: the wing part of the model was NOT
                % subtracted from the image (only the core in SourceImage
                % above); it enters Back/Var here so the real wing light in
                % the image and the model wing in Back cancel in (I-B), and
                % the wing's Poisson noise stays counted in Var.
                if Args.SplitWingRouting && ~isempty(SWR_WingLayer)
                    AI.BackData.Image = AI.BackData.Image + SWR_WingLayer;
                    AI.VarData.Image  = AI.VarData.Image  + SWR_WingLayer./(Ncoadd.*Gain);
                end

                % if Iiter==1
                %     if Args.IsBackSub
                %         VarFactor = 1./(Ncoadd.*Args.NcoaddFactor);
                %     else
                %         % Image is NOT background subtracted
                %         % can estimate the VarFactor empirically
                %         VarFactor   = (AI.VarData.Data(1)./AI.BackData.Data(1)).^2; %   <1./(Ncoadd.*Gain) or use AI.VarData.Data(1)./AI.BackData.Data(1)>
                %     end
                %     AI.VarData.Image  = imUtil.art.mex.addBrightSourceProfile(AI.VarData.Data, X, Y, FluxNorm.*VarFactor, 1501.*ones(size(FluxNorm)), BS_RadProf); %./Args.BS_Ncoadd;
                % end

                %!!!!
                %Args.AddBackNoise = false;
                if Iiter==1 && Args.AddBackNoise
                    % Add noise/back around bright sources
                    %GK = imUtil.kernel2.gauss(FWHM);
                    %AI.Var  = conv2(AI.Var, GK, 'same'); 

                    
                    switch Args.MethodBS
                        case 'prof'


                            % Add noise/back around bright sources
                            %tic;
                            % normalize such that its correct for a source
                            % with flux of 10^5:
                            %BS_RadProf = io.files.load2('/home/eran/LAST_BrightStar_RadialProfile.mat');
        
                            ColData = AI.CatData.getColMulti({'XPEAK','YPEAK','FLUX_APER_3','FLUX_APER_4'});
                            % 
                            FluxAnnulus = ColData(:,4) - ColData(:,3);
                            %MinFluxFlag = ColData(:,3)>1e5;
                            MinFluxFlag = FluxAnnulus>3e3; 
                            X = ColData(MinFluxFlag,1);
                            Y = ColData(MinFluxFlag,2);
                            %Flux = ColData(MinFluxFlag,3);
                            %FW   = (Result(Iobj).PSFData.fwhm./3.0).^(-2); % try to take into account PSF and saturation...
                            %FluxNorm = FW.*(Flux./1e5).^Args.BS_PL;
                            FluxNorm = FluxAnnulus(MinFluxFlag)./3e3;
                            % 
                            MaxRadiusF = repmat(MaxRadius,size(X));
                            

                            %When the image is background subtracted this
                            %has no meaning
                            % This has meaning only when gain=1.
                            if Args.IsBackSub
                                VarFactor = 1./(Gain.*Args.NcoaddFactor); % 1./((Ncoadd-3).*Args.NcoaddFactor);   % Issue: #1251
                            else
                                % Image is NOT background subtracted
                                % can estimate the VarFactor empirically
                                VarFactor   = (AI.VarData.Data(1)./AI.BackData.Data(1)); %.^2; % Issue: #1251 
                            end
                            %VarFactor   = 1./(20.*Ncoadd.*Gain);
                            if Args.AddExtraBack
                                AI.BackData.Data = imUtil.art.mex.addBrightSourceProfile(AI.BackData.Data, X, Y, FluxNorm, Args.BS_BackMaxR.*ones(size(MaxRadiusF)), BS_RadProf);
                            end
                            if Args.AddExtraVar
                                AI.VarData.Data  = imUtil.art.mex.addBrightSourceProfile(AI.VarData.Data, X, Y, FluxNorm.*VarFactor, MaxRadiusF, BS_RadProf); %./Args.BS_Ncoadd;
                            end
        
                            %toc

                        case 'unipsf'
                            % The 'prof' halo matched to the uniPSF stamp: the
                            % same stored profile, added only beyond the PSF
                            % stamp (complement of the stamp's edge taper from
                            % RadiusPSF-3), scaled to the star's light at
                            % BS_AnnulusR minus the sky, and triggered by that
                            % light in units of its noise (no constant in flux
                            % units, so the same for all coadd types).
                            % Saturated stars (BS_CoreSat) also get the profile
                            % inside the stamp, where the PSF cannot model the
                            % flat core.
                            ColData = AI.CatData.getColMulti({'XPEAK','YPEAK'});
                            Ok = isfinite(ColData(:,1)) & isfinite(ColData(:,2));
                            X  = ColData(Ok,1);
                            Y  = ColData(Ok,2);
                            Rh = 0:Args.BS_BackMaxR;
                            if isa(Args.BS_Prof, 'function_handle')
                                Shape = Args.BS_Prof(Args.BS_Par, max(Rh, 1));
                                ShapeAnchor = Args.BS_Prof(Args.BS_Par, mean(Args.BS_AnnulusR));
                                ShapeFar    = Args.BS_Prof(Args.BS_Par, mean(Args.BS_FarAnnulusR));
                            else
                                Shape = interp1(Args.BS_R, BS_RadProf, max(Rh, 1), 'linear', 'extrap');
                                ShapeAnchor = interp1(Args.BS_R, BS_RadProf, mean(Args.BS_AnnulusR));
                                ShapeFar    = interp1(Args.BS_R, BS_RadProf, mean(Args.BS_FarAnnulusR));
                            end
                            Tt = min(max((Rh - (Args.RadiusPSF-3))./3, 0), 1);
                            Taper = Tt.^3.*(Tt.*(Tt.*6 - 15) + 10);   % 0 inside the stamp -> 1 beyond it
                            % Image is PSF-subtracted and Back holds the sky + the
                            % subtracted models, so Image+Back = original + sky
                            % The star's light at BS_AnnulusR above the local level at
                            % BS_FarAnnulusR, corrected for its own light there. In a
                            % dense field the light of the other stars cancels (issue #1470).
                            ImB      = AI.ImageData.Image + AI.BackData.Image;
                            FarRatio = ShapeFar./ShapeAnchor;
                            WingAt   = @(XY) (double(imUtil.sources.mex.fluxAtRadius(ImB, XY, Args.BS_AnnulusR)) - ...
                                              double(imUtil.sources.mex.fluxAtRadius(ImB, XY, Args.BS_FarAnnulusR)))./(1 - FarRatio);
                            WingLev  = WingAt([X, Y]);
                            VarAtR   = imUtil.sources.mex.fluxAtRadius(AI.VarData.Image, [X, Y], Args.BS_SkyAnnulusR);
                            Nann     = pi.*(Args.BS_AnnulusR(2).^2 - Args.BS_AnnulusR(1).^2);
                            NoiseMed = 1.25.*sqrt(double(VarAtR(:)))./sqrt(Nann);
                            if strcmpi(Args.BS_TrigNoise, 'local')
                                % the same measurement at random positions: its scatter
                                % includes the light of unresolved stars
                                Margin = max(Args.BS_FarAnnulusR) + 10;
                                RS     = RandStream('mt19937ar', 'Seed',1);
                                XYr    = [Margin + rand(RS,2000,1).*(SizeImage(2) - 2.*Margin), ...
                                          Margin + rand(RS,2000,1).*(SizeImage(1) - 2.*Margin)];
                                WingR  = WingAt(XYr);
                                NoiseMed = max(NoiseMed, tools.math.stat.rstd(WingR(isfinite(WingR))));
                            end
                            Trig     = isfinite(WingLev(:)) & WingLev(:) > Args.BS_TrigNsigma.*NoiseMed;

                            if Args.IsBackSub
                                VarFactor = 1./(Gain.*Args.NcoaddFactor);   % Issue: #1251
                            else
                                % median over the image, not a single pixel
                                VarFactor = median(AI.VarData.Image(:)./AI.BackData.Image(:), 'omitnan');
                            end
                            if any(Trig)
                                X = X(Trig);
                                Y = Y(Trig);
                                FluxNorm = WingLev(Trig)./ShapeAnchor;
                                HaloInc = imUtil.art.mex.addBrightSourceProfile(zeros(SizeImage, 'single'), ...
                                    single(X), single(Y), single(FluxNorm), single(Args.BS_BackMaxR.*ones(size(X))), single(Shape.*Taper));
                                if Args.BS_CoreSat && ~isempty(AI.MaskData.Image)
                                    [~, SatDec] = AI.MaskData.Dict.name2bit('Saturated');
                                    Ip    = sub2ind(SizeImage, min(max(round(Y),1),SizeImage(1)), min(max(round(X),1),SizeImage(2)));
                                    IsSat = bitand(uint32(AI.MaskData.Image(Ip)), uint32(SatDec)) > 0;
                                    if any(IsSat)
                                        Ic = 1:Args.RadiusPSF+1;
                                        HaloInc = imUtil.art.mex.addBrightSourceProfile(HaloInc, ...
                                            single(X(IsSat)), single(Y(IsSat)), single(FluxNorm(IsSat)), ...
                                            single(Args.RadiusPSF.*ones(nnz(IsSat),1)), single(Shape(Ic).*(1 - Taper(Ic))));
                                    end
                                end
                                if Args.AddExtraBack
                                    AI.BackData.Image = AI.BackData.Image + HaloInc;
                                    if Args.BS_ReMeasureBack
                                        % Back was measured with the halos in the image: subtract
                                        % their smooth light, which HaloInc adds again (issue #1578)
                                        AI.BackData.Image = AI.BackData.Image - imProc.background.haloBackExcess( ...
                                            AI.ImageData.Image, HaloInc, 'backVarArgs',Args.BS_ReMeasureBackArgs);
                                    end
                                end
                                if Args.AddExtraVar
                                    AI.VarData.Image  = AI.VarData.Image + HaloInc.*VarFactor;
                                end
                            end

                        case 'old'
                            % tic;
                            % hueristic algorithm /problematic and requires
                            % fine tunning
                            LK = imUtil.kernel2.lorentzian(4,[101 101]);
                            CK = imUtil.kernel2.circ(ceil(2.*FWHM(Iobj)),[15 15]);
                            CK = CK./max(CK,[],'all');
                            EdgesVarMap = repmat(single(0), SizeImage);
                            ColData = AI.CatData.getCol({'XPEAK','YPEAK',Args.BS_ColFlux});
                            LinIndex = imUtil.image.sub2ind_fast(SizeImage,ColData(:,2), ColData(:,1));
                            %LinIndex = imUtil.image.mex.sub2ind_mex(SizeImage, ColData(:,2), ColData(:,1));
                            %LinIndex = sub2ind(SizeImage, AI.CatData.Table.YPEAK, AI.CatData.Table.XPEAK);
                            %EdgesVarMap(LinIndex) = AI.CatData.Table.FLUX_APER_3;

                            MinFluxFlag = ColData(:,3)>1e5;
                            EdgesVarMap(LinIndex) = ColData(:,3).*Args.ScatteredLightFrac.*max(1, log10(ColData(:,3)./1e5)).*MinFluxFlag;
                            %AI.Back(AI.Image>5000) = 5000;
                            ConvBright = conv2(EdgesVarMap, LK, 'same');
                            ConvCore   = conv2(EdgesVarMap, CK, 'same')./Args.ScatteredLightFrac;
                            AI.VarData.Image  = AI.VarData.Image  + ConvBright./Gain + ConvCore; %(Ncoadd.*Gain) + ConvCore;  % Issue: #1251
                            AI.BackData.Image = AI.BackData.Image + ConvBright + ConvCore;
                            % toc
                        case 'none'
                            % do nothing
                        
                        otherwise
                            error('Uknown BrightStarsAlgo option');
                    end

                end % if Iiter==1 && Args.AddBackNoise
                
    
                % write region files with extracted objects 
                if Args.WriteDs9Regions
                    writeDS9region(AI, Args);
                end

                % re-estimate the sky for the next iteration (issue #1095):
                % measure it on the input image minus all the terms added to
                % Back so far, then put these terms back on top of the new sky
                if any(Args.ReCalcBackIter==Iiter) && Iiter<Niter
                    AddBack  = AI.Back - BackSky;
                    AddVar   = AI.Var  - VarSky;
                    SkyAI    = AstroImage({Result(Iobj).Image - AddBack});
                    SkyAI.HeaderData = AI.HeaderData;
                    [SkyAI, FailedSky] = imProc.background.backVar(SkyAI, Args.backVarArgs{:}, 'ReCalc',true,...
                                                                   'AddHeaderInfo',Args.UpdateHeaderDataBkgVar);
                    if isempty(FailedSky)
                        BackSky    = SkyAI.Back;
                        VarSky     = SkyAI.Var;
                        AI.Back    = BackSky + AddBack;
                        AI.Var     = VarSky  + AddVar;
                        AI.HeaderData = SkyAI.HeaderData;
                    elseif Args.Verbose
                        fprintf('Iter. %d: sky re-estimation failed - keeping the previous sky\n', Iiter);
                    end
                end

    
                % Yes - this is needed
                % Should be replaced with a cleaner way...
                AI.CatData = []; 
    
            end % for Iiter=1:1:Niter    
        end % if isempty(AI.PSFData.DataPSF)
        
        if ~isempty(Args.RedoUpIter)
            if Niter<=Args.RedoUpIter
                error('Niter is <= RedoUpIter - does not make sense');
            end
            % yet another iteration for the bright sources only
            SubImageFaint = Result(Iobj).ImageData.Image - sum(SourceImage(:,:,(Args.RedoUpIter+1):end),3) - Result(Iobj).BackData.Image;
            
            % merge the Catalogs
            CatBright = Cat(1:Args.RedoUpIter).merge;
            CatFaint  = Cat((Args.RedoUpIter+1):end).merge;
            % do aper phot only on bright stars
            BrightXY = CatBright.getXY;

            % See alos:
            % R=imProc.sources.aperPhot(AI);

            % perform only aperture photometry on brightest sources
            [Cube, RoundXbright, RoundYbright] = imUtil.cut.image2cutouts(SubImageFaint, BrightXY(:,1), BrightXY(:,2), Args.RadiusPSF, 'mexCutout',Args.mexCutout, 'Circle',false);

            % imUtil.sources.aperPhotCube takes X and Y as POSITIONAL
            % arguments (Cube, X, Y, Args), where X/Y are the source positions
            % within the stamp - they drive the sub-pixel recentering. Omitting
            % them made 'AperRad' be swallowed as X and the radius vector as Y,
            % so AperRad silently kept its own default [2,4,5]: the photometry
            % was done at the wrong radii, and the resulting Naper mismatch
            % broke the replaceCol below whenever numel(AperRadius)~=3.
            % Same stamp-centre convention as imProc.sources.psfFitPhot
            % (HalfSize+1 + X - RoundX) and imUtil.image.moment2.
            StampCenterAper = Args.RadiusPSF + 1;
            Xstamp = BrightXY(:,1) - RoundXbright(:) + StampCenterAper;
            Ystamp = BrightXY(:,2) - RoundYbright(:) + StampCenterAper;
            % sources with an undefined position sit at the stamp centre
            IsNanXY         = isnan(Xstamp) | isnan(Ystamp);
            Xstamp(IsNanXY) = StampCenterAper;
            Ystamp(IsNanXY) = StampCenterAper;

            ResAperBright = imUtil.sources.aperPhotCube(Cube, Xstamp, Ystamp, 'AperRad',Args.AperRadius, 'AnnulusRad',Args.Annulus);

            PsfHalfSize = (size(Result(Iobj).PSFData.Data,1)-1)./2;
            [Cube] = imUtil.cut.image2cutouts(SubImageFaint, BrightXY(:,1), BrightXY(:,2), PsfHalfSize, 'mexCutout',Args.mexCutout, 'Circle',false);
            ResPsfBright  = imUtil.sources.psfPhotCube(Cube, 'FitRadius',Args.FitRadius(1),...
                                                               'PSF',Result(Iobj).PSFData.Data,...
                                                               'MaxIter',Args.MaxIter,...
                                                               'ZP',Args.ZP,...
                                                               'MagType',Args.MagType,...
                                                               Args.psfFitPhotArgs{:});


            % insert aper phot data to catalog of Cat(1:Args.RedoUpIter)
             
            Naper      = numel(Args.AperRadius);
            ColFlux    = tools.cell.cellNumericSuffix(Args.ColFlux, (1:Naper));
            ColFluxErr = tools.cell.cellNumericSuffix(Args.ColFluxErr, (1:Naper));
            ColMag     = tools.cell.cellNumericSuffix(Args.ColMag, (1:Naper));
            ColMagErr  = tools.cell.cellNumericSuffix(Args.ColMagErr, (1:Naper));

            % order of elements in ColsToAdd and FluxMagData must be
            % consistent!
            ColsToAdd  = [ColFlux, ColFluxErr, ColMag, ColMagErr, Args.ColPsfFlux, Args.ColPsfMag, Args.ColPsfMagErr, Args.ColPsfSN, Args.ColPsfChi2];
            %[C1{1:Naper.*2}] = deal('');
            %[C2{1:Naper.*2}] = deal('mag');
            %ColUnits         = [C1, C2];

            if strcmp(Args.MagType, 'mag')
                MagAperBright = convert.magnitude(ResAperBright.AperPhot, 10.^(0.4.*Args.ZP));
                MagPsfBright  = convert.magnitude(ResPsfBright.Flux,      10.^(0.4.*Args.ZP));
            else
                MagAperBright = convert.luptitude(ResAperBright.AperPhot, 10.^(0.4.*Args.ZP));
                MagPsfBright  = convert.luptitude(ResPsfBright.Flux,      10.^(0.4.*Args.ZP));
            end

            % FLUXERR_APER is a RELATIVE quantity (dF/F) in this pipeline -
            % aperPhotCube returns the ABSOLUTE error, so divide by the flux
            % (this block used to write the absolute error, violating the
            % convention). Non-positive flux -> NaN (issue #1135).
            FluxErrAperBright = ResAperBright.AperPhotErr./ResAperBright.AperPhot;
            FluxErrAperBright(~(ResAperBright.AperPhot>0)) = NaN;
            MagErrAperBright = 1.086.*FluxErrAperBright;
            MagErrPsfBright  = 1.086./ResPsfBright.SNm;
            if strcmp(Args.MagType, 'mag')
                % the magnitudes are NaN for non-positive flux - the error
                % columns must follow them (both are divided by the flux, so
                % they would otherwise come out negative).
                MagErrAperBright(~(ResAperBright.AperPhot>0)) = NaN;
                MagErrPsfBright(~(ResPsfBright.Flux>0))       = NaN;
            end

            FluxMagData = [ResAperBright.AperPhot,...
                           FluxErrAperBright,...
                           MagAperBright,...
                           MagErrAperBright,...
                           ResPsfBright.Flux,...
                           MagPsfBright,...
                           MagErrPsfBright,...
                           ResPsfBright.SNm,...
                           ResPsfBright.Chi2./ResPsfBright.Dof];


            % update also Chi2?
             
            CatBright.replaceCol(FluxMagData, ColsToAdd);
            
            Result(Iobj).CatData.Catalog = [CatBright.Catalog; CatFaint.Catalog];
            Result(Iobj).CatData.ColNames = CatBright.ColNames;
        else
            % merge the catalogs of objects extracted at all the iterations
            Result(Iobj).CatData = merge(Cat);
        end % if ~isempty(Args.RedoUpIter)

        % merge does not keep the JD set by findMeasureSources - set it again (issue #555)
        Result(Iobj).CatData.JD = JD(Iobj);

        % Propagate the mask of the working copy back into the output.
        % The iterations are carried out on AI, a deep copy taken above, so
        % every bit set while extracting - the cosmic-ray flags among them -
        % was discarded together with AI, while the catalog it produced was
        % kept (issue #1331). Bits are OR-ed in, never cleared, so the bits
        % the input arrived with are preserved.
        if ~isemptyImage(AI, 'Mask')
            if isemptyImage(Result(Iobj), 'Mask')
                Result(Iobj).MaskData = AI.MaskData.copy;
            else
                Result(Iobj).MaskData.Data = bitor(Result(Iobj).MaskData.Data, ...
                                    cast(AI.MaskData.Data, 'like', Result(Iobj).MaskData.Data));
            end
        end

        % first-iteration S/N at each source position (issue #1113)
        if ~isempty(Args.ColSNIter1) && ~isempty(SNIter1) && ~isempty(Result(Iobj).CatData.ColNames)
            XYPeak = Result(Iobj).CatData.getColMulti({'XPEAK','YPEAK'});
            Result(Iobj).CatData.insertCol(i_maxNearPos(SNIter1, XYPeak(:,1), XYPeak(:,2)), Inf, Args.ColSNIter1, '');
        end




        

        
        

        % remove sources on edge
        % mask CR
        % remove CR

        % remove bad sources
            % % works only for Gaussian PSF
            % if Args.FlagCR && ~isemptyImage(Obj(Iobj), 'Mask')
            %     Result(Iobj) = imProc.mask.maskCR(Result(Iobj), Args.maskCR_Args{:});
            % end
            % if Args.FlagDiffXY
            %     Result(Iobj) = imProc.mask.xpeak_x1_diff(Result(Iobj), Args.maskDiffXY_Args{:});
            % end
            % 
            % if Args.RemoveBadSources
            %     [Result(Iobj)] = imProc.sources.cleanSources(Result(Iobj), 'SigmaPSF',Args.PsfFunPar{1}(1:2),...
            %                                                                'ColNamsSN',{'SN_1','SN_2'},...
            %                                                                'RemoveBadSources',Args.RemoveBadSources,...
            %                                                                'CreateNewObj',false);
            % end
               

        % The following block should be done only if there is a PSF and
        % star was found
        if ~isempty(Result(Iobj).CatData.ColNames)
            % Clean sources with low S/N
            % a catalog with no sources has no SN column (nothing to clean)
            if ~isempty(Args.CleanSN) && size(Result(Iobj).CatData.Catalog,1)>0
                SNclean = Result(Iobj).CatData.getCol(Args.KeyCleanSN);
                FlagSN = SNclean>Args.CleanSN.*SNFactor;
                Result(Iobj).CatData.Catalog = Result(Iobj).CatData.Catalog(FlagSN,:);
            end

            % record the limit and the noise ratio, as they differ from image to image
            if ~isempty(Args.CleanSN) && Args.CleanSNRealNoise
                Result(Iobj).HeaderData.replaceVal('SNLIMIT', Args.CleanSN.*SNFactor, 'Comment',{'Lowest S/N of the sources in the catalog'});
                Result(Iobj).HeaderData.replaceVal('SNFACTOR', SNFactor, 'Comment',{'Real / assumed noise of a PSF flux'});
            end

            % add RA, Dec from the object's WCS if it is present
            % (skipped for a catalog with no sources)
            if Args.AddSkyCoo && ~isempty(Result(Iobj).WCS) && Result(Iobj).WCS.Success && size(Result(Iobj).CatData.Catalog,1)>0
                XY        = Result(Iobj).CatData.getXY();
                [RA, Dec] = Result(Iobj).WCS.xy2sky(XY(:,1), XY(:,2));
                % xy2sky returns deg (its default); an empty unit label is
                % read as radians by spherical matching (e.g. photometricZP)
                Result(Iobj).CatData = insertCol(Result(Iobj).CatData, RA, Inf, Args.ColRA, {'deg'});
                Result(Iobj).CatData = insertCol(Result(Iobj).CatData, Dec, Inf, Args.ColDec, {'deg'});
                Result(Iobj).CatData.sortrows(Args.ColDec);    
            end        
    
            % add header keywords
            % This is done by imProc.header.writeStat2Header
            % if ~isempty(Args.AddSrcStat2Header)
            %     Nsrc = Result(Iobj).CatData.sizeCatalog;
            %     Result(Iobj).HeaderData.insertKey({Args.KeyNsrc, Nsrc, ''});
            % 
            %     % median CHI2_DOF
            %     Chi2Dof = Result(Iobj).CatData.getCol('PSF_CHI2DOF');
            % 
            %     MedChi2Dof = median(Chi2Dof,'all','omitnan');
            %     Result(Iobj).HeaderData.insertKey({Args.KeyMedChi2Dof, MedChi2Dof, ''});
            % end
    
            % save a copy of the AI object with the image replaced by the final subtracted image
            if ExtraOutput
                SourceLess(Iobj)       = Result(Iobj).copy;
                SourceLess(Iobj).Image = SubtractedImage(:,:,Niter); % or just  = Subtracted ?
            end        


            
        else
            % no catalog - skip
        end % if ~isempty(Result(Obj).CatData.ColNames)

        if Args.Verbose
            fprintf('Total %d objects extracted \n',height(Result(Iobj).CatData.Catalog));
        end
    end  % for Iobj=1:1:Nobj
    % Find diffraction spikes?    
    % Cleaning?     
end

%------------------------------------------------

function writeDS9region(AI, Args)
    % help function for writing ds9 region file

    RegName = sprintf('~/%s_it%d.reg',AI.getStructKey('OBJECT').OBJECT,Iiter);
    if     Iiter == 1
        Clr = 'blue';
    elseif Iiter == 2
        Clr = 'red';
    elseif Iiter == 3
        Clr = 'green';
    end
    DS9_new.regionWrite([AI.CatData.getCol('X') AI.CatData.getCol('Y')],...
                        'FileName',RegName,'Color',Clr,'Marker','o','Size',1,'Width',4,'Precision','%.2f','PrintIndividualProp',0);

end


function Val = i_maxNearPos(Map, X, Y)
    % Maximum of Map in the 3x3 pixel neighbourhood of each (X,Y), clipped
    % at the image edges; NaN for non-finite positions (issue #1113)
    [Ny, Nx] = size(Map);
    Val  = nan(numel(X), 1);
    Good = isfinite(X) & isfinite(Y);
    Xr   = round(X(Good));
    Yr   = round(Y(Good));
    ValG = -Inf(numel(Xr), 1);
    for Dx=-1:1:1
        for Dy=-1:1:1
            Ind  = sub2ind([Ny Nx], min(max(Yr+Dy,1),Ny), min(max(Xr+Dx,1),Nx));
            ValG = max(ValG, double(Map(Ind)));   % max ignores NaN
        end
    end
    ValG(isinf(ValG)) = NaN;
    Val(Good) = ValG;
end


function [ProfApplied, ShapeAnchor] = i_buildHaloProfile(WingProf, MaxR, CutR, Ranchor, FallbackAlpha)
    % Bright-star halo radial profile on the integer grid r = 0..MaxR
    % (imUtil.art.mex.addBrightSourceProfile convention: element I+1 =
    % radius I). Shape comes from the visit-level wing profile when
    % available (log-interp inside its measured range, power-law extension
    % fitted on its outer half beyond it), else a pure r^-FallbackAlpha
    % power law. ProfApplied is zeroed for r <= CutR (the subtraction-stamp
    % radius) to avoid double counting with the stamp model that the
    % iteration bookkeeping already adds to Back/Var. ShapeAnchor is the
    % (un-zeroed) shape value at Ranchor, used to scale the profile to the
    % star's measured wing level; the overall normalization of the shape is
    % arbitrary (it cancels in the amplitude ratio).
    R = 0:MaxR;
    UseVisit = ~isempty(WingProf) && isstruct(WingProf) ...
               && isfield(WingProf, 'Success') && WingProf(1).Success ...
               && numel(WingProf(1).Radius) >= 3;
    if UseVisit
        PR = double(WingProf(1).Radius(:));
        PV = double(WingProf(1).Value(:));
        SelOut = PR >= max(PR(1), PR(end)./2);
        if nnz(SelOut) >= 2
            Pfit = polyfit(log10(PR(SelOut)), log10(PV(SelOut)), 1);
        else
            Pfit = [-FallbackAlpha, log10(PV(end)) + FallbackAlpha.*log10(PR(end))];
        end
        Shape = zeros(1, MaxR+1);
        In  = R >= PR(1) & R <= PR(end);
        Shape(In)  = exp(interp1(PR, log(PV), R(In), 'linear'));
        Ext = R > PR(end);
        Shape(Ext) = 10.^polyval(Pfit, log10(R(Ext)));
        Shape(R < PR(1)) = PV(1);   % flat inward (below the anchor; unused in practice)
    else
        Shape    = zeros(1, MaxR+1);
        Shape(2:end) = R(2:end).^(-FallbackAlpha);
        Shape(1) = Shape(2);
    end
    ShapeAnchor = interp1(R, Shape, min(max(Ranchor, 0), MaxR));
    % Apply the COMPLEMENT of the PSF stamp's edge taper: the subtraction
    % model carries Edge(r)=1-S(t) of the wing across the taper zone
    % [CutR, CutR+TaperW] (addEmpiricalWings2PSF smootherstep), so the halo
    % must add exactly the unmodeled fraction S(t) there - adding the full
    % shape double-counts and digs a (I-B) suppression moat that was
    % measured to swallow real companions at r=8-12. Beyond the stamp the
    % model carries nothing and the full shape applies.
    TaperW = 3;
    t = min(max((R - CutR)./TaperW, 0), 1);
    S = t.^3 .* (t.*(t.*6 - 15) + 10);      % 0 at CutR -> 1 at CutR+TaperW
    ProfApplied = Shape .* S;
end


function Cat = i_brightAnnulusBack(Cat, ImageBS, Gain, Args)
    % Aperture photometry of the bright sources with the background of a wider annulus (issue #1514)
    % Input  : - An AstroCatalog with the columns of findMeasureSources.
    %          - The background-subtracted image of the measurement.
    %          - The gain used for the flux errors.
    %          - The arguments of multiIterExtractor.
    % Output : - The catalog, with BACK_ANNULUS and the aperture columns of the
    %            sources above Args.BrightAnnulusFlux updated. Sources with no
    %            valid pixels in the wider annulus are not changed.
    % Author : Dana Kovaleva (Dec 2026)

    Naper   = numel(Args.AperRadius);
    ColFlux = tools.cell.cellNumericSuffix('FLUX_APER', 1:Naper);
    if isemptyCatalog(Cat) || ~all(ismember([ColFlux, {'X1','Y1','BACK_IM','BACK_ANNULUS'}], Cat.ColNames))
        return
    end

    Flux = Cat.getCol(ColFlux);
    Ind  = find(Flux(:,end) > Args.BrightAnnulusFlux);
    if isempty(Ind)
        return
    end

    XY      = Cat.getCol({'X1','Y1'});
    Back    = Cat.getCol({'BACK_IM','BACK_ANNULUS'});
    BackNew = nan(size(Back,1), 1);
    BackNew(Ind) = double(imUtil.sources.mex.fluxAtRadius(ImageBS, double(XY(Ind,:)), Args.BrightAnnulus));
    Ind     = Ind(isfinite(BackNew(Ind)));

    % the background change per pixel, relative to the annulus already subtracted
    Delta   = BackNew(Ind) - (Back(Ind,2) - Back(Ind,1));
    FluxOld = Flux(Ind,:);
    FluxNew = FluxOld - Delta.*pi.*(Args.AperRadius(:).').^2;

    Cat = i_setRows(Cat, 'BACK_ANNULUS', Ind, Back(Ind,1) + BackNew(Ind));
    Cat = i_setRows(Cat, ColFlux, Ind, FluxNew);

    % relative error: the annulus noise is kept, the source noise follows the flux
    ColErr = tools.cell.cellNumericSuffix('FLUXERR_APER', 1:Naper);
    ColMagErr = tools.cell.cellNumericSuffix('MAGERR_APER', 1:Naper);
    for Col = {ColErr, ColMagErr; 1, 1.086}
        if all(ismember(Col{1}, Cat.ColNames))
            Err    = Cat.getCol(Col{1})./Col{2};
            ErrNew = sqrt(max((Err(Ind,:).*FluxOld).^2 + (max(FluxNew,0) - max(FluxOld,0))./Gain, 0))./FluxNew;
            ErrNew(~(FluxNew>0)) = NaN;
            Cat    = i_setRows(Cat, Col{1}, Ind, ErrNew.*Col{2});
        end
    end

    ColMag = tools.cell.cellNumericSuffix('MAG_APER', 1:Naper);
    if all(ismember(ColMag, Cat.ColNames))
        if strcmp(Args.MagType, 'mag')
            Mag = convert.magnitude(FluxNew, 10.^(0.4.*Args.ZP));
        else
            Mag = convert.luptitude(FluxNew, 10.^(0.4.*Args.ZP));
        end
        Cat = i_setRows(Cat, ColMag, Ind, Mag);
    end
end


function Cat = i_setRows(Cat, ColNames, Ind, Val)
    % Replace the values of some rows in the given columns of a catalog
    ColInd = Cat.colname2ind(ColNames);
    Cat.Catalog(Ind, ColInd) = Val;
end

function Factor = i_noiseFactor(AI, Cat, Args)
    % Ratio of the real to the assumed noise of a PSF flux in the last iteration
    % Input  : - An AstroImage before the subtraction of the sources of the
    %            last iteration.
    %          - An array of AstroCatalog with the sources of all iterations.
    %          - The arguments of multiIterExtractor.
    % Output : - The ratio (at least 1; 1 if it can not be measured).

    % positions and S/N of the sources of all iterations
    XYS = zeros(0,3);
    for Icat=1:numel(Cat)
        if size(Cat(Icat).Catalog,1)>0
            XYS = [XYS; Cat(Icat).getColMulti({'XPEAK','YPEAK',Args.KeyCleanSN})]; %#ok<AGROW>
        end
    end

    % the PSF flux is measured with the last fit radius and the background ring of the photometry
    Factor = imUtil.sources.psfNoiseFactor(AI.ImageData.Image, AI.VarData.Image, AI.PSFData.getPSF, XYS(:,1:2), XYS(:,3), ...
                    'LimitSN',Args.CleanSN, 'FitRadius',Args.FitRadius(end), 'Annulus',Args.Annulus, Args.psfNoiseFactorArgs{:});
    if ~(Factor>1)
        Factor = 1;
    end
end
