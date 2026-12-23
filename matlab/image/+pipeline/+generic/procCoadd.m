function [Coadd,ResultCoadd]=procCoadd(AllSI, Args)
    % Coadd a list of processed images, estimate background and find sources in the coadd images.
    %   The function works on 2-D array of of AstroImage objects in whichmas
    %   one dimension (default is 1) corresponds to the epoch and the other
    %   to the field (i.e., different field). Each field will be coadded,
    %   so the result is a vector of AstroImage objects which length equal
    %   to the number of fields.
    %   
    %   This is a basic generic pipeline conducting the following steps:
    %   1. Register the images of each field using their existing WCS and
    %      imProc.transIm.imwarp
    %   2. Coadd the images of each field using imProc.stack.coadd
    %   3. Measure background of coadd images using imProc.background.background
    %   4. Mask pixels dominated by source noise using imProc.mask.maskSourceNoise
    %   5. Find and measure sources using imProc.sources.findMeasureSources
    %   6. AStrometry of the coadd images using imProc.astrometry.astrometryRefine
    %   7. Photometric ZP of the coadd images using imProc.calib.photometricZP
    %   8. Match the coadd catalogs against the catsHTM MergedCat using
    %       imProc.match.match_catsHTMmerged
    % Input  : - A 2-D array of AstroImage objects in which
    %            one dimension (default is 1) corresponds to the epoch and the other
    %            to the field (i.e., different field). Each field will be coadded,
    %            so the result is a vector of AstroImage objects which length equal
    %            to the number of fields.
    %          * ...,key,val,..
    %            'EpochDim' - Dimension (1 or 2) of the epoch axis in the
    %                   input AstroImage object. Default is 1.
    %
    %            'WCS' - Reference WCS (must have Success=true).
    %                   Default is [].
    %            'coaddArgs' - A cell array of arguments to pass to the 
    %                   imProc.stack.coadd function.
    %                   default is {'StackArgs',{'MeanFun',@mean, 'StdFun',@tools.math.stat.nanstd, 'Nsigma',[3 3], 'MaxIter',2}};
    %            'backgroundArgs' - A cell array of arguments to pass to
    %                   the imProc.background.background function.
    %                   Default is {}.
    %            'BackSubSizeXY' - A value to pass to the SubSizeXY of the
    %                   background function (i.e., the sub images size in
    %                   which the background is calculated.
    %                   Default is [128 128].
    %            'findMeasureSourcesArgs' - A cell array of arguments to
    %                   pass to the imProc.sources.findMeasureSources
    %                   Default is {}.
    %            'ZP' - Zero point of the photometry to pass to the findMeasureSources
    %                   and psfPhotCube functions.
    %                   Default is 25.
    %            'ColCell' - A cell array of 'ColCell' argument to pass to
    %                   findMeasureSources. This indicate the columns
    %                   output of the source finding routine.
    %                   Default is {'XPEAK','YPEAK',...
    %                                'X1', 'Y1',...
    %                                'X2','Y2','XY',...
    %                                'SN','BACK_IM','VAR_IM',...  
    %                                'BACK_ANNULUS', 'STD_ANNULUS', ...
    %                                'FLUX_APER', 'FLUXERR_APER',...
    %                                'MAG_APER', 'MAGERR_APER',...
    %                                'FLUX_CONV', 'MAG_CONV', 'MAGERR_CONV'};
    %            'Threshold' - Detection threshold for source finding.
    %                   Default is [500 50 5].
    %            'astrometryRefineArgs' - A cell array of arguments to pass
    %                   to imProc.astrometry.astrometryRefine
    %                   Default is {}.
    %            'Scale' - Pixel scale of detector.
    %                   Default is 1.25 arcsec/pix.
    %            'Tran' - A Tran2D object to use for the astrometric solution.
    %                   Default is Tran2D('poly3')
    %            'CatName' - catsHTM astrometric catalog to use for the
    %                   astrometric solution.
    %                   Default is 'GAIADR3'
    %            'AddColor' - Attach the Gaia colour BP_RP to the coadd
    %                   catalog (issue #1289), via astrometryRefine.
    %                   Default is false.
    %            'AddColorArgs' - Extra arguments for imProc.cat.addColor.
    %                   Default is {}.
    %            'AddColorRefCat' - The Gaia reference for the colour, per
    %                   sub image (see the same argument of
    %                   imProc.astrometry.astrometryRefine): 'astrometric',
    %                   [] (addColor searches), or an AstroCatalog array
    %                   with an element per sub image - e.g., the raw
    %                   Gaia cones kept by the astrometry (issue #1348); an
    %                   empty element makes addColor search.
    %                   Default is 'astrometric'.
    %            'PsfRefStars' - A logical indicating if to use only sources
    %                   at the positions of the Gaia stars of 'AddColorRefCat'
    %                   as PSF stars of the coadd. This removes the false
    %                   sources in the halo of a very bright star (issue
    %                   #1514). If 'AddColorRefCat' is not an AstroCatalog, or
    %                   is empty for a sub image, Gaia is searched
    %                   ('PsfRefCatName'). A sub image without WCS is
    %                   processed without this selection.
    %                   Default is false.
    %            'PsfRefCatName' - catsHTM catalog searched by 'PsfRefStars'
    %                   for a sub image with no catalog in 'AddColorRefCat'.
    %                   Default is 'GAIADR3'.
    %            'PsfRefMaxMag' - Faint G magnitude limit of the Gaia stars
    %                   used by 'PsfRefStars'. The halo of a bright star
    %                   raises also the S/N of faint real stars, and faint
    %                   stars add chance matches. Default is 18.
    %            'MinFracIsolated' - Minimum fraction of the reference
    %                   catalog sources that must survive the neighboors
    %                   rejection. In a crowded field a deep reference
    %                   catalog is left with almost no isolated sources;
    %                   when the fraction is not met the faint limit of the
    %                   magnitude range is brightened automatically.
    %                   Set to [] to disable.
    %                   The step in which the faint limit is brightened, and
    %                   the brightest limit which may be selected, are
    %                   'AdaptMagStep' (0.5 mag) and 'AdaptMaxDeltaMag' (5 mag) of
    %                   imProc.cat.getAstrometricCatalog; together they also
    %                   bound the number of trials. The faint limit is only
    %                   ever brightened, so a supplied magnitude range -
    %                   e.g., one already corrected for the exposure time -
    %                   is never deepened or replaced.
    %                   See imProc.cat.getAstrometricCatalog.
    %                   Default is 0.5.
    %            'photometricZPArgs' - A cell array of arguments to pass to
    %                   the imProc.calib.photometricZP function.
    %                   Default is {}.
    %            'ReturnRegisteredAllSI' - If true, then the 1st input argument
    %                   AllSI will be modified and contain the registered
    %                   images.
    %                   Default is true.
    %            'CoaddLessFrac' - A fraction of images. If the fraction of
    %                   images in the coadd of a specific pixel is smaller than
    %                   this value, then the 'CoaddLessImages' bit in the bit mask image
    %                   will be flagged.
    %                   Default is 0.6.
    %            'BitName_CoaddLess' - The bit name in the bit mask image
    %                   containing the coadd less images.
    %                   Default is 'CoaddLessImages'.
    %            'CorrectVarByNcoadd' - StackMethod 'wrobust' only: scale
    %                   the coadd variance, which is measured on the coadd
    %                   and reflects the typical number of epochs, by the
    %                   number of epochs in each pixel: Var*Nref/CoaddN,
    %                   where Nref is the median of CoaddN (issue #1166).
    %                   Default is true.
    %            'UNIQSEC' - The UNIQSEC [Xmin Xmax Ymin Ymax] of the sub
    %                   images (i.e., their unique, non overlapping,
    %                   sections in their own frame), either a single line
    %                   applied to all the fields, or a line per field.
    %                   If not empty, then the Overlap bit propagated from
    %                   the single epoch masks (and smeared by the
    %                   registration shifts) is dropped from the coadd mask
    %                   and re-set according to the coadd own geometry
    %                   (EXCLSEC when given, this section otherwise). This
    %                   is done before the source extraction, so that the
    %                   coadd catalog FLAGS follow the coadd geometry.
    %                   Also used (with 'AddPrimary') to add the 'primary'
    %                   ownership column to the coadd catalog.
    %                   Default is [] (i.e., keep the propagated bit).
    %            'EXCLSEC' - The EXCLSEC [Xmin Xmax Ymin Ymax] of the sub
    %                   images: their exclusive (single-coverage) sections
    %                   in their own frame, same format as 'UNIQSEC'.
    %                   If not empty, the Overlap bit is re-set outside
    %                   this section instead of outside UNIQSEC, so that
    %                   the bit marks the full overlap region in all the
    %                   crops covering it (issue #1180), and the ownership
    %                   is recorded in the catalog 'primary' column.
    %                   Default is [].
    %            'BitName_Overlap' - The bit name of the overlap region.
    %                   Used only when 'UNIQSEC' or 'EXCLSEC' is not empty.
    %                   Default is 'Overlap'.
    %            'AddPrimary' - A logical indicating if to add the
    %                   'primary' ownership column to the coadd catalog
    %                   (via imProc.cat.addPrimary): 1 if the source exact
    %                   X,Y is inside the field UNIQSEC, 0 otherwise.
    %                   Used only when 'UNIQSEC' is not empty and sources
    %                   are extracted.
    %                   Default is true.
    %            'HighBackNsigma' - If not empty, then will remove images
    %                   with high background. This is the number of sigmas
    %                   of the background above the median images
    %                   background, to remove.
    %                   Default is 3.
    %
    %            'MatchedS' - An optional MatchedSources object containing
    %                   the matched sources of the ind the individual
    %                   object (element per image field).
    %                   If given, then the the x/y shift between the images
    %                   will be calculated from this input, and will be
    %                   used in the imProc.transIm.imwarp function.
    %                   If empty, then will use the WCS for transformation.
    %                   Default is [].
    %            'ColX' - Column name in the input MatchedS MatchedSources that
    %                   will be used to calculate the X shift between the images.
    %                   Default is 'X1'.
    %            'ColY' - The same as 'ColX', but for the Y axis.
    %                   Default is 'Y1'.
    %            'DeleteBackBeforeCoadd' - Delete Back property from input
    %                   AstroImage object. Default is false.
    %            'DeleteVarBeforeCoadd' - Delete Var property from input
    %                   AstroImage object. Default is false.
    %            'AddGlobalMotion' - A logical indicating if to add a
    %                   keywords to the header of the coadd images that
    %                   contains information on the mean X and Y motion
    %                   between the images.
    %                   Default is true.
    %            'constructPSFArgs' - A cell array of arguments to pass to
    %                   imProc.psf.populatePSF
    %                   Default is {}.
    %            'psfFitPhotArgs' - A cell array of arguments to pass to
    %                   imProc.sources.psfFitPhot
    %                   Default is {}.
    %
    %            'CoaddMatchMergedCat' - A logical indicating if to add a
    %                   MergedCat column to the catalog of sources in the coadd
    %                   image. If true, then each source will be matched
    %                   against the catsHTM MergedCat catalog and a bit
    %                   mask of catalogs in which the source appear will be
    %                   added to the catalog.
    %                   Default is true.
    %            'MergedCat' - An optional AstroCatalog Merged catalog of all the images
    %                   to coadd. If not empty, then will copy columns
    %                   specified in 'Col2copy' from the MergedCat to the
    %                   catalogs in the coadd images.
    %                   The number of elements shold be equal to the numbre
    %                   of coadd images.
    %                   Default is [].
    %            'Col2copy' - A cell array of columns to copy from the
    %                   the MergedCat input argument to the catalog of the
    %                   coadd image.
    %                   Default is {'Nobs'}.
    %            'UseMex' - Default is false.
    % Output : - A vector of AstroImage object containing the coadd images.
    %            One image per field.
    %          - A structure array containing information regarding the
    %            coaddition process. The 'RegisteredBy' field records the
    %            registration route per field: 'shift' (by the supplied
    %            ShiftXY), 'wcs' (no ShiftXY supplied), or 'wcs-fallback'
    %            (ShiftXY supplied but unusable for this field - empty,
    %            non-finite, or row-mismatched; issue #1162).
    %            The 'CoaddSkipped' field is true for a field which had
    %            fewer than MinNumCoadd good epochs (and not all of its
    %            epochs good), so that no coadd was made for it (issue #1318).
    % Author : Eran Ofek (Jun 2023)
    % Example: 
   
    arguments
        AllSI
        Args.DefScale                         = 1.25; % Default scale if WCS is empty
        Args.EpochDim                         = 1;
        Args.JD                               = [];
        Args.IsGood                           = [];
        Args.MinNumCoadd                      = 10;
        Args.ShiftXY                          = [];  % if empty, then, register by WCS. May be a struct array (element per field) with the shifts in PropShiftXY; a field whose resolved shifts are empty, non-finite, or row-mismatched falls back to WCS registration, recorded in ResultCoadd.RegisteredBy (issue #1162).
        Args.WCS                              = [];
        Args.PropShiftXY                      = 'ShiftXY';
        Args.IsShiftXYfiltered                = true;
        Args.UseMultiIterPSF                  = true;
        % --- registration ---
        Args.registerArgs                     = {};
        Args.DataProp                         = {'ImageData','BackData','VarData','MaskData'};
        Args.SubBack                          = true;  % subtract background before coaddition. false is useful for visit coaddition; for general coaddition use true.
                                                        % NOTE: StackMethod='proper' ALWAYS subtracts the background - imProc.stack.coadd_Proper is
                                                        % called with a hardcoded 'SubBack',true regardless of this flag (proper coaddition requires it).
                                                        % This flag therefore controls only the 'wrobust'/'sigmaclip' channels, and SetBackTo0 (below)
                                                        % still follows THIS flag. The 'IsBackSub' value forwarded to imProc.sources.multiIterExtractor is
                                                        % this flag OR StackMethod proper/rproper (issue #1394): a proper coadd is background-subtracted by
                                                        % construction, and telling the extractor otherwise makes its empirical bright-star VarFactor negative.
        Args.EqualizeBack                     = false; % wrobust with SubBack=false only: before coaddition bring all images to the same (median) sky level,
                                                        % keeping the sky in the coadd. Avoids the low pixels left by the rejection when the sky changes
                                                        % during a visit (issue #1355). See imProc.stack.coadd_WRobust.
        
        Args.SetBackTo0                       = true; % if SubBack=true and SetBackTo0 then set back to 0.
        %Args.ReMeasureBackVar                 = true; % if SetBackT0=false and this is true than remeasure back and var
        Args.ReMeasureBack                    = true;
        %Args.ReMeasureVar                     = true; % now it is always remeasured during coadd_WRobust  
        %Args.PropagateVar                     = false; % propagate variance from coaddition.

        %Args.UseShift logical                 = true;
        %Args.UseInterp2 logical               = true;
        %Args.interp2affineArgs cell           = {};
        %Args.interp2wcsArgs cell              = {};

        %--- stacking ---
        Args.BackVarFromHeader                = false;
        Args.KeyBack                          = 'MEDBCK'; % Header keyword name from which to get the background.
        Args.KeyVar                           = 'MEDVAR'; % Header keyword name from which to get the variance.
        Args.StackMethod                      = 'wrobust'; %'sigmaclip';  
        Args.ZP                               = [];  % [] - equal weights; use 'PH_ZP' for ref images.
        Args.ZP0                              = 25;  % the ZP that used to convert inst. mag to mag.
        Args.coadd_WRobustArgs                = {};
        Args.coadd_ProperArgs                 = {};
        Args.StackArgs                        = {'MeanFun',@tools.math.stat.nanmean, 'StdFun', @tools.math.stat.std_mad, 'Nsigma',[2 2]};
        
        Args.coaddArgs cell                   = {'StackArgs',{'MeanFun',@mean, 'StdFun',@tools.math.stat.nanstd, 'Nsigma',[3 3], 'MaxIter',2}};
        
        % Gain handling (unified; issue #1251):
        %   Gain    - the INPUT single-image gain [e-/ADU] of the frames
        %             being coadded. [] (default) -> read the mean over the
        %             input images from header KeyGain (->1 if the keyword is
        %             missing). Scalar -> use that value for all inputs. Used
        %             by every StackMethod to derive the OUTPUT effective gain
        %             (wrobust: imProc.stack.coadd_WRobust's weighted
        %             EffectiveGain; proper/sigmaclip: Gain.*MeanN).
        %   KeyGain - header keyword: (a) source of the input gain when
        %             Gain=[], and (b) destination for the OUTPUT effective
        %             gain (written when UpdateGain=true).
        %   (Replaces the former InputMeanGain + Gain/KeyGain split.)
        %   KeyReadNoise - header keyword of the read noise [e-]. When
        %             UpdateGain=true it is rewritten for the coadd as
        %             mean input READNOI * sqrt(OutputGain/InputGain), i.e.
        %             READNOI/GAIN stays the read noise in coadd ADU. Not
        %             updated for StackMethod 'proper'/'rproper', whose
        %             effective gain does not obey this relation.
        Args.Gain                             = [];
        Args.KeyGain                          = 'GAIN';
        Args.KeyReadNoise                     = 'READNOI';
        % output gain (and read noise):
        Args.UpdateGain                       = true;

        %Args.backgroundArgs cell              = {};
        %Args.BackSubSizeXY                    = [128 128];
        Args.backVarArgs                      = {'Method',@imUtil.background.modeVar_LogHist, 'Block',[256 256]}
        Args.backVarIndivArgs                 = {}; % if empty use the same as backVarArgs   {'Method',@imUtil.background.modeVar_LogHist, 'Block',[256 256]}
        %Args.PoissVar                         = false;  % Assume Poisson noise for coadd image Var
        %Args.RN2                              = 12;  % RN^2 for Poissnon noise var calculation

        Args.findMeasureSourcesArgs cell      = {};
        Args.maskCR_Args                      = {};
        Args.ColCell cell                     = {'XPEAK','YPEAK',...
                                                 'X1', 'Y1',...
                                                 'X2','Y2','XY',...
                                                 'SN','BACK_IM','VAR_IM',...  
                                                 'BACK_ANNULUS', 'STD_ANNULUS', ...
                                                 'FLUX_APER', 'FLUXERR_APER',...
                                                 'MAG_APER', 'MAGERR_APER',...
                                                 'FLUX_CONV', 'MAG_CONV', 'MAGERR_CONV'};
        Args.Threshold                        = [500 50 5];
        %Args.BS_Ncoadd                        = 1;
        Args.AddBackNoise                     = true;
        Args.BS_BackMaxR                      = 1501;
        Args.AddExtraBack                     = true;
        Args.AddExtraVar                      = true;
        %Args.NcoaddFactor                     = 1;
        Args.CleanSN                          = 4;
       

        Args.multiIterExtractorArgs           = {};
        Args.FlagCR                           = true;
        Args.AperRadius                       = [3, 5, 6, 7];
        Args.Annulus                          = [10 12];
        Args.MomentsMethod                    = 'mex';  %'legacy'|'mex'
        Args.AperPhotMethod                   = 'simple'; %'interp';  % 'simple'|'interp'

        Args.PsfPhotMethod                    = '2DGN'; %'legacy';
        Args.ShiftMethod                      = 'lanczos3'; % 'lanczos3' | 'fft'

        Args.RefineAstrometry                 = true;
        Args.astrometryRefineArgs cell        = {};
        Args.MinFracIsolated                  = 0.5;   % minimum fraction of isolated reference sources - see imProc.cat.getAstrometricCatalog
        Args.Scale                            = 1.25;
        Args.Tran                             = Tran2D('poly3');
        Args.CatName                          = 'GAIADR3';
        Args.AddColor logical                 = false;  % attach the Gaia colour BP_RP to the coadd catalog (issue #1289) - passed on to astrometryRefine
        Args.AddColorArgs                     = {};     % extra args for imProc.cat.addColor
        Args.PsfRefStars logical              = false;  % coadd PSF only from sources at Gaia positions - issue #1514
        Args.PsfRefCatName                    = 'GAIADR3'; % searched by PsfRefStars if the sub image has no catalog in AddColorRefCat
        Args.PsfRefMaxMag                     = 18;     % [G mag] faint limit of the Gaia stars used by PsfRefStars
        Args.AddColorRefCat                   = 'astrometric'; % 'astrometric' | [] | AstroCatalog per sub image (issue #1348)

        Args.fitPhotCalibTransArgs            = {};
        Args.ReturnRegisteredAllSI logical    = true; % false;  % if true it means that AllSI will be modified and contain the registered images
          
        Args.CoaddLessFrac                    = 0.6; % if number of imagesx in pix is below this frac, than open the CoaddLessImages bit - empty - ignore
        Args.BitName_CoaddLess                = 'CoaddLessImages';

        Args.UNIQSEC                          = [];  % UNIQSEC of the sub images, line per field; if not empty, reset the Overlap bit of the coadd + add the 'primary' catalog column
        Args.EXCLSEC                          = [];  % exclusive (single-coverage) sections, line per field; if not empty, the Overlap bit is reset outside them (the full overlap region; issue #1180) instead of outside UNIQSEC
        Args.BitName_Overlap                  = 'Overlap';
        Args.AddPrimary logical               = true; % add the 'primary' ownership column to the coadd catalog (needs a non-empty UNIQSEC)

        Args.RefineSearchRadius               = 3;
        Args.FindStars                        = true;
        Args.PhotCalibSimple                  = true;  % execute simple photometric calibration
        Args.photometricZPArgs                = {}; 
        Args.photometricZP_UpdateMagCols      = false;
        Args.PhotCalibTrans                   = true;  % execute transmission fit calibratio

        Args.AddLimMag                        = false;
        Args.LimMagArgs                       = {};
        Args.AddBackMag                       = false;
        Args.KeyZP                            = 'PT_ZP';
        Args.BackMagArgs                      = {};

        %Args.RemoveHighBackImages logical     = true;   % remove images which background differ from median back by 'HighBackNsigma' sigma
        Args.HighBackNsigma                   = 3;
        
        Args.MatchedS                         = [];
        Args.ColX                             = 'X1';   % used for shift estimate
        Args.ColY                             = 'Y1';
        
        Args.DeleteBackBeforeCoadd logical    = false;
        Args.DeleteVarBeforeCoadd logical     = false;

        Args.AddGlobalMotion logical          = true;
        Args.constructPSFArgs cell            = {};
        Args.psfFitPhotArgs cell              = {};

        Args.CoaddMatchMergedCat logical      = true;
        Args.MergedCat                        = [];
        Args.Col2copy cell                    = {'Nobs'};  % cell array of columns to copy from MergedCat to Coadd
        Args.AddMaskSrcNoise                  = true;
        Args.MinFracNepoch                    = [];  % if fraction of caood images is below this, then set pixel to NaN.
        Args.BitNameNaN                       = 'NaN';
        Args.CorrectVarByNcoadd               = true;

        Args.WriteStatHeader                  = true;

        Args.UseMex                           = false;

        Args.MatchMethod                      = 'old'; % 'old'|'mex'
    end
    
    
    if isempty(Args.backVarIndivArgs)
        Args.backVarIndivArgs = Args.backVarArgs;
    end

    if Args.EpochDim==2
        % transpose in order to make the epochs in the 1st dimension
        AllSI = AllSI.';
    end
    [Nepoch, Nfields]  = size(AllSI);

    % Resolve the INPUT single-image gain once (issue #1251): use the
    % supplied scalar, else the mean of the input-image KeyGain headers,
    % falling back to 1 when the keyword is missing. This single value feeds
    % every StackMethod branch below.
    if isempty(Args.Gain)
        InGainKeys = AllSI.getStructKey(Args.KeyGain);
        InGain     = mean([InGainKeys.(Args.KeyGain)], 'all', 'omitnan');
        if isempty(InGain) || ~isfinite(InGain)
            InGain = 1;
        end
    else
        InGain = Args.Gain;
    end
    % the INPUT read noise [e-]: mean of the input-image KeyReadNoise
    % headers; NaN (-> the coadd keyword is left as is) if missing.
    InReadNoiseKeys = AllSI.getStructKey(Args.KeyReadNoise);
    InReadNoise     = mean([InReadNoiseKeys.(Args.KeyReadNoise)], 'all', 'omitnan');
    if isempty(InReadNoise)
        InReadNoise = NaN;
    end

    % get JD
    if isempty(Args.JD)
        JD = julday(AllSI(:,1));
    else
        JD = Args.JD;
    end
    

    if Args.BackVarFromHeader
        % Get Back/Var from header, therefore no need to register Back/Var
        DataProp = setdiff(Args.DataProp, {'BackData','VarData'});
    else
        DataProp = Args.DataProp;
    end


    % merge catalogs % note that the merging works only on columns of AllSI !!!
    % In principle mergeCatalogs can work on all sub images simoultanouly
    % however, if one of the ephocs in one of the sub images is missing
    % then it will fail.
    % To avoid this problem we are calling imProc.match.mergeCatalogs in a
    % loop
    
    % continue only for fields for which all visits astrometry is good
    if isempty(Args.IsGood)
        Args.IsGood = imProc.astrometry.isSuccessWCS(AllSI);
    end
    

    %FlagGoodAstrometry = all(imProc.astrometry.isSuccessWCS(AllSI));
    %if ~all(FlagGoodAstrometry)
    %    warning('Some sub images have bad astrometry');
    %end
   
    
    % delete Back and Var before coaddition
    if Args.DeleteBackBeforeCoadd
        AllSI.deleteProp('Back');
    end
    if Args.DeleteVarBeforeCoadd
        AllSI.deleteProp('Var');
    end
    
    % coadd images
    %Nfields = numel(MatchedS);
    
    % check if all sub images has equal size
    % if so preallocate memory for cube
    [SizeSI, SizeSJ] = sizeImage(AllSI);
    if numel(unique(SizeSI))==1 && numel(unique(SizeSJ))==1
        % all sub images have equal size
        %%% FFU: in order for this to work the PreAllocCube must be an handle object...
        PreAllocCube = []; %ImageComponent({zeros(Nepoch, SizeSI(1), SizeSJ(1), 'like',AllSI(1).Image)});
    else
        PreAllocCube = [];
    end
        
    ResultCoadd = struct('WMeanJD',cell(Nfields,1), 'IndivMidJD',cell(Nfields,1), 'CoaddN',cell(Nfields,1), 'AstrometricFit',cell(Nfields,1), 'ZP',cell(Nfields,1), 'PhotCat',cell(Nfields,1), 'TransFit',cell(Nfields,1), 'RegisteredBy',cell(Nfields,1), 'CoaddSkipped',cell(Nfields,1));

    % resolve the Overlap bit index once, before the loop over the fields.
    % The bit is re-set outside the exclusive section (EXCLSEC) when given,
    % so that it marks the full overlap region in all the crops covering it
    % (issue #1180); outside UNIQSEC (the older, asymmetric policy) otherwise.
    OverlapBitInd = [];
    OverlapSEC    = Args.EXCLSEC;
    if isempty(OverlapSEC)
        OverlapSEC = Args.UNIQSEC;
    end
    if ~isempty(OverlapSEC)
        if isempty(AllSI(1,1).MaskData.Dict)
            OverlapBitDict = BitDictionary('BitMask.Image.Default');
        else
            OverlapBitDict = AllSI(1,1).MaskData.Dict;
        end
        OverlapBitInd = OverlapBitDict.name2bit(Args.BitName_Overlap);
        if size(OverlapSEC,1)~=1 && size(OverlapSEC,1)~=Nfields
            error('The Overlap section (EXCLSEC/UNIQSEC) must contain either a single line or a line per field');
        end
    end
    if ~isempty(Args.UNIQSEC) && size(Args.UNIQSEC,1)~=1 && size(Args.UNIQSEC,1)~=Nfields
        error('UNIQSEC must contain either a single line or a line per field');
    end

    Coadd       = AstroImage([Nfields, 1]);  % ini Coadd AstroImage
    for Ifields=1:1:Nfields
        
        FlagGood = Args.IsGood(:,Ifields);
        Ngood = sum(FlagGood);  % number of good epochs per field
        ResultCoadd(Ifields).CoaddSkipped = false;
        if Ngood>=Args.MinNumCoadd || Ngood==Nepoch
            % coadd images Args.MinNumCoadd
            
            IfirstGood = find(FlagGood, 1, 'first');
            ResultCoadd(Ifields).IndivMidJD = JD(FlagGood);
            
            %(MidJD(1) + MidJD(end)).*0.5;
           
        
            % Resolve the per-field ShiftXY first, then pick the
            % registration branch on the RESOLVED value (issue #1162):
            % lcUtil.positionDrift leaves the ShiftXY field EMPTY for a
            % crop whose MatchedSources has fewer than MinEpoch epochs,
            % and an empty/NaN shift matrix used to crash (or silently
            % corrupt) imProc.transIm.register. A shift matrix is usable
            % only when it is non-empty, all-finite, and has exactly one
            % row per registered image (register silently REUSES its last
            % row for extra images, misregistering them). Otherwise fall
            % back to registration by WCS.
            if isstruct(Args.ShiftXY)
                if Ifields <= numel(Args.ShiftXY)
                    ShiftXY = Args.ShiftXY(Ifields).(Args.PropShiftXY);
                else
                    ShiftXY = [];
                end
            else
                ShiftXY = Args.ShiftXY;
            end
            if ~isempty(ShiftXY) && ~Args.IsShiftXYfiltered
                ShiftXY = ShiftXY(FlagGood,:);
            end
            UseShiftXY = ~isempty(ShiftXY) && all(isfinite(ShiftXY(:))) && ...
                         size(ShiftXY,1) == Ngood;
            % The fallback is RECORDED, not warned: no console output by
            % default. ResultCoadd(Ifields).RegisteredBy is 'shift',
            % 'wcs' (caller passed no ShiftXY), or 'wcs-fallback' (caller
            % passed ShiftXY but this field's resolved shifts are
            % unusable); pipelineI counts the fallbacks into
            % Status.NbadShiftXY and PipelineDemon writes them to its
            % log / the systemd journal.
            if UseShiftXY
                ResultCoadd(Ifields).RegisteredBy = 'shift';
            elseif isempty(Args.ShiftXY)
                ResultCoadd(Ifields).RegisteredBy = 'wcs';
            else
                ResultCoadd(Ifields).RegisteredBy = 'wcs-fallback';
            end

            if UseShiftXY
                % register images by the resolved ShiftXY
                RegisteredImages = imProc.transIm.register(AllSI(FlagGood,Ifields), ShiftXY,...
                                                       'WCS',AllSI(IfirstGood,Ifields).WCS,...
                                                       Args.registerArgs{:},...
                                                       'DataProp',DataProp);
            else
                if isempty(Args.WCS)
                    % register by the WCS of the first good image - the
                    % same target as the ShiftXY branch. Passed as the
                    % AstroImage, not its AstroWCS: register's AstroWCS
                    % branch is unimplemented and needs the image size
                    % (issues #1162, #1353)
                    RegisteredImages = imProc.transIm.register(AllSI(FlagGood,Ifields), AllSI(IfirstGood,Ifields),...
                                                           Args.registerArgs{:},...
                                                           'DataProp',DataProp);
                else
                    RegisteredImages = imProc.transIm.register(AllSI(FlagGood,Ifields), Args.WCS,...
                                                           Args.registerArgs{:},...
                                                           'DataProp',DataProp);
                end
            end

            % Add Back/Var from header into Back/Var properties
            if Args.BackVarFromHeader
                [RegisteredImages] = imProc.background.populateBackVarFromHeader(AllSI(FlagGood,Ifields), RegisteredImages);
            end

            % use sigma clipping...
            % 1. NOTE that the mean image is returned so that the effective gain
            % is now Gain/Nimages
            % 2. RegisteredImages has no header so no JD...

            %Args.StackMethod = 'sigmaclip';            
            switch Args.StackMethod
                case 'wrobust'
                    % Effective Ncoadd - remove 3 for min.max rejection +
                    % mean calc...
                    NcoaddEff = numel(RegisteredImages); %max(1, numel(RegisteredImages)-3);
                    % RegisteredImages contains also the Back and Var
                    % Ncoadd is Nimages-3 because of one dof for mode
                    % estimation, and 2 fir min/max rejection
                    [Coadd(Ifields), ResultCoadd(Ifields).CoaddN, MidJD, EffectiveGain] = imProc.stack.coadd_WRobust(RegisteredImages, 'SubBack',Args.SubBack, 'EqualizeBack',Args.EqualizeBack,...
                                                            'ZP',Args.ZP, 'ZP0',Args.ZP0, Args.coadd_WRobustArgs{:},...
                                                            'AddBack', Args.ReMeasureBack, 'backArgs',Args.backVarIndivArgs, 'backVarArgs',Args.backVarArgs, ...
                                                            'Gain',InGain,...
                                                            'Ncoadd',NcoaddEff);
                        
                   
                case 'proper'
                    [Coadd(Ifields), ResultCoadd(Ifields).CoaddN, MidJD, EffectiveGain] = imProc.stack.coadd_Proper(RegisteredImages, 'SubBack',true,...
                                                                                 'ZP',Args.ZP, 'ZP0',Args.ZP0, Args.coadd_ProperArgs{:},...
                                                                                 'AddBack',Args.ReMeasureBack, 'backArgs',Args.backVarIndivArgs, 'backVarArgs',Args.backVarArgs,...
                                                                                 'Gain',InGain, 'ProperMethod','fft');
                case 'rproper'
                    [Coadd(Ifields), ResultCoadd(Ifields).CoaddN, MidJD, EffectiveGain] = imProc.stack.coadd_Proper(RegisteredImages, 'SubBack',true,...
                                                                                 'ZP',Args.ZP, 'ZP0',Args.ZP0, Args.coadd_ProperArgs{:},...
                                                                                 'AddBack',Args.ReMeasureBack, 'backArgs',Args.backVarIndivArgs, 'backVarArgs',Args.backVarArgs,...
                                                                                 'Gain',InGain, 'ProperMethod','robust');
                        
                case 'sigmaclip'
                    % obsolete channel
                    [Coadd(Ifields), ResultCoadd(Ifields).CoaddN, ~, MidJD, SumExpTime] = imProc.stack.coadd(RegisteredImages, Args.coaddArgs{:},...
                                                                                                 'Cube',PreAllocCube,...
                                                                                                 'StackMethod',Args.StackMethod,...
                                                                                                 'StackArgs',{'MeanFun',@tools.math.stat.nanmean, 'Nsigma',[2 2]});
                    % no effective gain: the mean-coadd gain InGain*MeanN is
                    % used below (issue #1175)
                    EffectiveGain = NaN;
                otherwise
                    error('Unknown StackMethod option');
            end
            ResultCoadd(Ifields).WMeanJD = MidJD;

            if ~isempty(Args.MinFracNepoch)
                MinNc  = min(ResultCoadd(Ifields).CoaddN(:));
                MinNepochThreshold = Nepoch.*Args.MinFracNepoch;
                if MinNc<MinNepochThreshold
                    FlagLow = ResultCoadd(Ifields).CoaddN<MinNepochThreshold;
                    Coadd(Ifields).ImageData.Data(FlagLow) = NaN;
                    Coadd(Ifields).MaskData = maskSet(Coadd(Ifields).MaskData, FlagLow, Args.BitNameNaN, 1);
                end
            end


            % Background and Variance
            if Args.SetBackTo0 && Args.SubBack
                Coadd(Ifields).BackData.Data = zeros(size(Coadd(Ifields).ImageData.Data), 'like',Coadd(Ifields).ImageData.Data);
            end



            % if Args.ReMeasureBack
            %     Coadd(Ifields) = imProc.background.backVar(Coadd(Ifields), 'ReCalc',true, Args.backVarArgs{:});                
            % end

            MeanN = mean(ResultCoadd(Ifields).CoaddN(:));
            if Args.CorrectVarByNcoadd && strcmp(Args.StackMethod, 'wrobust')
                % The measured Var reflects the typical number of epochs per
                % pixel: scale it by the number of epochs in each pixel
                % (issue #1166).
                Nref = median(ResultCoadd(Ifields).CoaddN(:), 'omitnan');
                Flag = ResultCoadd(Ifields).CoaddN>0;
                Coadd(Ifields).VarData.Data(Flag) = Coadd(Ifields).VarData.Data(Flag) .* (Nref./ResultCoadd(Ifields).CoaddN(Flag));
            end

            if isnan(EffectiveGain)
                % sigmaclip does not return an effective gain: scale the
                % resolved input gain by the mean coadd count (issue #1251).
                % coadd_Proper returns NaN only when no input has a finite
                % variance; this mean-coadd gain is then on the wrong scale
                % for the unit-variance proper coadd (issue #1175).
                if any(strcmp(Args.StackMethod, {'proper','rproper'}))
                    warning('procCoadd: coadd_Proper returned no effective gain (no finite input variance); using InGain*MeanN, which is wrong in scale for a proper coadd (issue #1175)');
                end
                Gain = InGain.*MeanN;
            else
                % wrobust/proper/rproper: coadd_WRobust and coadd_Proper
                % already returned the effective output gain.
                Gain = EffectiveGain;
            end
            if Args.UpdateGain
                % write the OUTPUT effective gain into the KeyGain keyword
                Coadd(Ifields).HeaderData.replaceVal(Args.KeyGain, Gain);
                % and the matching read noise [e-]. For a weighted mean with
                % weights w (sum(w)=1) the read noise variance in coadd ADU is
                % RN^2*sum(w.^2)/InGain^2 and Gain=InGain/sum(w.^2), hence
                % RN_out = RN_in*sqrt(Gain/InGain) (RN*sqrt(N) for N equal
                % weights).
                if isfinite(InReadNoise) && ~any(strcmp(Args.StackMethod, {'proper','rproper'}))
                    Coadd(Ifields).HeaderData.replaceVal(Args.KeyReadNoise, InReadNoise.*sqrt(Gain./InGain));
                end
            end
            

            % In some cases the first image of the stack is rejected, so
            % the 'DATEOBS' in the resulting Coadd may be not the same 
            % in all the subimages. Here we correct it taking the date from the first Proc image:
            % HERE RegisteredImages contains only good images - so the next
            % line should be irrelevant
            %Coadd(Ifields).HeaderData.setVal('DATEOBS',AllSI(1,1).HeaderData.getVal('DATEOBS'));


            %--- source detection ---


            % Background
            %Coadd(Ifields) = imProc.background.background(Coadd(Ifields), Args.backgroundArgs{:},...
            %                                                              'SubSizeXY',Args.BackSubSizeXY);
            
            % This is already done in imProc.stack.coadd_*
            %Coadd(Ifields)  = imProc.background.backVar(Coadd(Ifields), Args.backVarArgs{:}, 'ReCalc',true);


            % Mask Source noise dominated pixels
            if Args.AddMaskSrcNoise
                Coadd(Ifields) = imProc.mask.maskSourceNoise(Coadd(Ifields), 'Factor',1, 'CreateNewObj',false);
            end
         

            % Mask pixels with less than X% of the images
            if ~isempty(Args.CoaddLessFrac)
                NregIm = numel(RegisteredImages);
                FlagCoaddLess = squeeze(ResultCoadd(Ifields).CoaddN<(NregIm.*Args.CoaddLessFrac));
                maskSet(Coadd(Ifields).MaskData, FlagCoaddLess, Args.BitName_CoaddLess, 1, 'CreateNewObj',false);  %, 'DefBitDict',Args.DefBitDict);
            end

            % The Overlap bit propagated from the dithered single epoch masks is
            % smeared by the registration shifts. Drop it and set it according to
            % the coadd own geometry - before the source extraction, so that the
            % coadd catalog FLAGS follow the same geometry.
            if ~isempty(OverlapSEC)
                Isec = min(Ifields, size(OverlapSEC,1));
                Coadd(Ifields).MaskData.Data = imUtil.mask.setCoaddOverlap(Coadd(Ifields).MaskData.Data,...
                                                    OverlapSEC(Isec,:), 'BitInd',OverlapBitInd);
            end

            %Ifields
            if Args.FindStars
                % Pass the resolved Gain (not the raw EffectiveGain): for
                % StackMethod 'sigmaclip' EffectiveGain is NaN and would
                % propagate into all FLUXERR/MAGERR columns; Gain falls
                % back to header-GAIN * MeanN in that case (issues #1134, #1175).
                % IsBackSub must say whether the COADD is background
                % subtracted, and a proper coadd is subtracted by
                % construction, whatever the SubBack policy flag says. With
                % IsBackSub=false the extractor's empirical bright-star
                % VarFactor, Var(1)/Back(1), is negative on such a coadd and
                % subtracts a halo profile from the variance map, creating a
                % blind zone and a ring of false detections around every
                % bright star (issue #1394).
                PsfRefArgs = {};
                if Args.PsfRefStars
                    if isa(Args.AddColorRefCat, 'AstroCatalog')
                        PsfRefCat = Args.AddColorRefCat(Ifields);
                    else
                        PsfRefCat = AstroCatalog;   % empty - searched
                    end
                    PsfRefArgs = {'PsfRefXY', i_refStarsXY(Coadd(Ifields), PsfRefCat, Args.PsfRefMaxMag, Args.PsfRefCatName)};
                end
                [Coadd(Ifields)] = imProc.sources.multiIterExtractor(Coadd(Ifields), ...
                                                    Args.multiIterExtractorArgs{:},...
                                                    PsfRefArgs{:},...
                                                    'Gain',Gain,...
                                                    'FlagCR',Args.FlagCR,...
                                                    'maskCR_Args',Args.maskCR_Args,...
                                                    'AperRadius',Args.AperRadius,...
                                                    'Annulus',Args.Annulus,...
                                                    'MomentsMethod',Args.MomentsMethod,...
                                                    'AperPhotMethod',Args.AperPhotMethod,...
                                                    'PsfPhotMethod',Args.PsfPhotMethod,...
                                                    'ShiftMethod',Args.ShiftMethod,...
                                                    'Threshold',Args.Threshold,...
                                                    'AddBackNoise',Args.AddBackNoise,...
                                                    'AddSkyCoo',false,...
                                                    'IsBackSub',Args.SubBack || any(strcmp(Args.StackMethod, {'proper','rproper'})),...
                                                    'BS_BackMaxR',Args.BS_BackMaxR,...
                                                    'AddExtraBack',Args.AddExtraBack,...
                                                    'AddExtraVar',Args.AddExtraVar,...
                                                    'CleanSN',Args.CleanSN,...
                                                    'UpdateHeaderDataBkgVar',false,...
                                                    'UseMex',Args.UseMex);
            end

            % ownership column (issue #1180): primary=1 for the sources whose
            % exact X,Y is inside the field unique section, 0 for the copies
            % in the overlapping neighbours. The Overlap FLAGS bit marks the
            % full overlap region symmetrically, so de-duplication of the
            % concatenated crop catalogs uses this column.
            if Args.AddPrimary && ~isempty(Args.UNIQSEC) && Coadd(Ifields).CatData.sizeCatalog>0
                IsecU = min(Ifields, size(Args.UNIQSEC,1));
                imProc.cat.addPrimary(Coadd(Ifields), Args.UNIQSEC(IsecU,:), 'CreateNewObj',false);
            end

            % the corners (RA1..DEC4) are written by astrometryRefine for the CCDSEC
            % keyword: a coadd of inputs without it (e.g., the stitched epochs of a
            % reference) gets the full image as its CCDSEC (issue #1499)
            if any(isnan(Coadd(Ifields).HeaderData.getVal('CCDSEC', 'ReadCCDSEC',true)))
                [Ny, Nx] = size(Coadd(Ifields).Image);
                Coadd(Ifields).HeaderData.replaceVal('CCDSEC', sprintf('[%d %d %d %d]', 1, Nx, 1, Ny));
            end

            % prelimnary astrometry by copying the WCS
            %Coadd(Ifields).WCS = RegisteredImages(1).WCS.copy; %AllSI(IfirstGood,Ifields).WCS.copy;
            % astrometry / refine
            if Args.RefineAstrometry && Coadd(Ifields).CatData.sizeCatalog>0
                if isa(Args.CatName, 'AstroCatalog')
                    AstrometricCat = Args.CatName(Ifields);
                else
                    AstrometricCat = Args.CatName;
                end
                if isa(Args.AddColorRefCat, 'AstroCatalog')
                    ColorRefCat = Args.AddColorRefCat(Ifields);
                else
                    ColorRefCat = Args.AddColorRefCat;
                end
                
                % This part also add the RA/Dec coordinates [deg] to the
                % catalog:
                % if isempty(Args.WCS)
                %     WCSpointer = AllSI(IfirstGood,Ifields).WCS;
                % else
                %     WCSpointer = Args.WCS;
                % end
                    
                [ResultCoadd(Ifields).AstrometricFit, Coadd(Ifields), AstrometricCat] = imProc.astrometry.astrometryRefine(Coadd(Ifields), Args.astrometryRefineArgs{:},...
                                                                                                    'WCS',RegisteredImages(1).WCS,...
                                                                                                    'EpochOut',MidJD,...
                                                                                                    'Scale',Args.Scale,...
                                                                                                    'SearchRadius',Args.RefineSearchRadius,...
                                                                                                    'CatName',AstrometricCat,...
                                                                                                    'Tran',Args.Tran,...
                                                                                                    'MatchMethod',Args.MatchMethod,...
                                                                                                    'MinFracIsolated',Args.MinFracIsolated,...
                                                                                                    'AddColor',Args.AddColor,...
                                                                                                    'AddColorArgs',Args.AddColorArgs,...
                                                                                                    'AddColorRefCat',ColorRefCat,...
                                                                                                    'CreateNewObj',false);
                
                %ResultCoadd(Ifields).MidMidJD = MidMidJD;
                Coadd(Ifields).WCS.Success = ResultCoadd(Ifields).AstrometricFit.Success;
            end

            if Args.FindStars
                % add PSF FWHM to header - after astrometry, beacuse WCS is needed
                imProc.psf.fwhm(Coadd(Ifields), 'AddMorphology',true, 'AddErr',true, 'UseLegacy',false, 'DefScale',Args.DefScale);
            end
            
           

            % Need to check that the astrometry suceeded
            if Args.PhotCalibSimple && Coadd(Ifields).WCS.Success
           
                % photometric calibration
                % change to PSF phot...
                %CatColNameMag            = 'MAG_APER_3';
                %CatColNameMagErr   = 'MAGERR_APER_3';
                [Coadd(Ifields), ResultCoadd(Ifields).ZP, ResultCoadd(Ifields).PhotCat] = imProc.calib.photometricZP(Coadd(Ifields),...
                                                                                                            'CreateNewObj',false,...
                                                                                                            'MagZP',Args.ZP0,...
                                                                                                            'CatName',AstrometricCat,...
                                                                                                            'UpdateMagCols',Args.photometricZP_UpdateMagCols,...
                                                                                                            'MinFracIsolated',Args.MinFracIsolated,...
                                                                                                            Args.photometricZPArgs{:});
            end

            if Args.PhotCalibTrans && Coadd(Ifields).WCS.Success
                [Coadd, PC, ResultCoadd(Ifields).TransFit] = imProc.calib.fitPhotCalibTrans(Coadd, Args.fitPhotCalibTransArgs{:}, 'Verbose',false, 'AddMagErr', false); % 8.7s for all in loop
            end

            % write stat data to header: Nstars, PSF, Scale, Rotation,...
            % background, var: written as part of the background estimation
            %ProcessingStep = 431;
            if Args.WriteStatHeader
                Coadd(Ifields) = imProc.header.writeStat2Header(Coadd(Ifields), 'WriteBack',false);
            end

            if Args.AddLimMag
                [Coadd(Ifields)] = imProc.calib.limmag(Coadd(Ifields), Args.LimMagArgs{:});
            end
            if Args.AddBackMag
                [Coadd(Ifields)] = imProc.calib.backmag(Coadd(Ifields), 'KeyZP',Args.KeyZP, ...
                                                        'IsBackSub',Args.SubBack || any(strcmp(Args.StackMethod, {'proper','rproper'})), Args.BackMagArgs{:});
            end


        else
            % Too few good epochs - no coadd for this field. Recorded, not
            % warned (issue #1318): pipelineI counts these fields into
            % Status and PipelineDemon writes them to its log.
            ResultCoadd(Ifields).CoaddSkipped = true;
        end % if Ngood>=Args.MinNumCoadd || Ngood==Nepoch
    end % for Ifields=1:1:Nfields
    

    

end

function XY = i_refStarsXY(AI, RefCat, MaxMag, CatName)
    % Pixel positions of the reference catalog stars inside an image (issue #1514)
    % Input  : - A single element AstroImage with a WCS.
    %          - A single element AstroCatalog with RA/Dec and phot_g_mean_mag.
    %            If empty, the catalog is searched.
    %          - Faint limit of phot_g_mean_mag.
    %          - Name of the catsHTM catalog to search.
    % Output : - Two column matrix of [X,Y], or [] if there is no WCS.
    % Author : Dana Kovaleva (Dec 2026)

    XY = [];
    if imProc.astrometry.isSuccessWCS(AI)
        [SizeY, SizeX] = size(AI.Image);
        if isemptyCatalog(RefCat)
            % no catalog, e.g., the astrometry of some epochs failed
            [CRA, CDec] = AI.WCS.xy2sky([SizeX.*0.5; 1; SizeX], [SizeY.*0.5; 1; SizeY], 'OutUnits','rad');
            Radius      = max(celestial.coo.sphere_dist_fast(CRA(1), CDec(1), CRA(2:3), CDec(2:3)));
            RefCat      = catsHTM.cone_search(CatName, CRA(1), CDec(1), 1.05.*Radius, 'RadiusUnits','rad', 'OutType','AstroCatalog');
        end
        [RA, Dec] = getLonLat(RefCat, 'deg');
        [X, Y]    = AI.WCS.sky2xy(RA, Dec, 'InUnits','deg');
        Flag      = X>=1 & X<=SizeX & Y>=1 & Y<=SizeY & RefCat.getCol('phot_g_mean_mag')<MaxMag;
        XY        = [X(Flag), Y(Flag)];
    end
end
