function [AD, Info] = flagCandidates(AD, Args)
    % Measure, flag and calibrate the transient candidates of each (New, Ref) pair.
    %   As in pipelineII (section 8, after the matching to known objects):
    %   1. AstroDiff.measureTransients - the candidate measurements (it uses
    %      the Gaia colors written by the star matching, so it runs after
    %      pipeline.last.transients.matchKnown).
    %   2. AstroDiff.flagNonTransients - the FLAGS_TRANSIENT bits.
    %      Optionally ('PSFHardLimNoTemplate'), the New PSF hard limit of
    %      the PSFShape filter is then applied also in the pairs without a
    %      PSF-residual template, where flagNonTransients skips it (issue
    %      #1583): the limit depends on the New only.
    %   3. Optionally ('AddMeta'), the meta data columns, inserted before
    %      SCORE: MOUNT, CAM, CROPID, OBJECT (the field ID, without its dot
    %      extension), N_FWHM, R_FWHM, N_LIMMAG, R_LIMMAG, LIMMAG, ZP, N_ZP,
    %      R_ZP, N_PH_COL1, R_PH_COL1, N_EXPTIME, R_EXPTIME.
    %   4. Optionally, AstroDiff.calibrateTransients.
    %   Moved from pipeline.last.pipes.pipelineII (section 8).
    % Input  : - An AstroDiff (e.g., AstroZOGY) object array, with the
    %            candidates found (imProc.sub.findCandidates) and
    %            matched (pipeline.last.transients.matchKnown).
    %          * ...,key,val,...
    %            'measureTransientsArgs' - A cell array of arguments to pass
    %                   to AstroDiff.measureTransients. Default is {}.
    %            'FilterConfigFile' - The 'ConfigFile' argument of
    %                   AstroDiff.flagNonTransients. Default is ''.
    %            'InjectedSrcs' - The 'injectedSrcs' argument of
    %                   AstroDiff.flagNonTransients. Default is [].
    %            'PSFHardLimNoTemplate' - A logical indicating if to set
    %                   the PSFShape bit in the pairs without a PSF-residual
    %                   template (empty S_PSFresid) for the candidates whose
    %                   New second moments reach 'SecondMomHardLim', as
    %                   flagNonTransients does in the pairs with a template.
    %                   Only in the pairs where the PSFShape test ran (the
    %                   catalog has the FLUX_CONTAM column). Default is true.
    %            'SecondMomHardLim' - The 'SecondMomHardLim' of
    %                   flagNonTransients [pix^2]; a candidate is over the
    %                   limit if max(N_X2,N_Y2) >= the 1st element or
    %                   N_X2+N_Y2 >= the 3rd. It must equal the value used by
    %                   flagNonTransients (its default, unless changed in
    %                   'FilterConfigFile'). Default is [3.0 4.5 5.0].
    %            'BitDictName' - The bit dictionary of FLAGS_TRANSIENT.
    %                   Default is 'BitMask.TransientsFilter.Default'.
    %            'AddMeta' - A logical indicating if to add the meta data
    %                   columns. Default is true.
    %            'ApplyCalibration' - A logical indicating if to run
    %                   AstroDiff.calibrateTransients. Default is true.
    % Output : - The AstroDiff object array (the input objects are
    %            modified).
    %          - Info: a structure of arrays, one element per pair:
    %            .NCand - Number of candidates.
    %            .NPassing - Number of candidates with FLAGS_TRANSIENT 0.
    %            .NHardLim - Number of candidates flagged PSFShape by
    %                   'PSFHardLimNoTemplate' (0 in pairs with a template).
    % Author: Dana Kovaleva (Dec 2026)
    % Example: [AD, Info] = pipeline.last.transients.flagCandidates(AD);

    arguments
        AD
        Args.measureTransientsArgs cell  = {};
        Args.FilterConfigFile            = '';
        Args.InjectedSrcs                = [];
        Args.PSFHardLimNoTemplate logical = true;
        Args.SecondMomHardLim double     = [3.0 4.5 5.0];
        Args.BitDictName                 = 'BitMask.TransientsFilter.Default';
        Args.AddMeta logical             = true;
        Args.ApplyCalibration logical    = true;
    end

    Nad = numel(AD);
    Info.NCand    = zeros(Nad,1);
    Info.NPassing = zeros(Nad,1);
    Info.NHardLim = zeros(Nad,1);

    if Nad>0
        AD.measureTransients(Args.measureTransientsArgs{:});
        AD.flagNonTransients('ConfigFile',Args.FilterConfigFile, 'injectedSrcs',Args.InjectedSrcs);
        % the New PSF hard limit in the pairs where flagNonTransients skipped it (no template)
        if Args.PSFHardLimNoTemplate
            for Iad=1:1:Nad
                Info.NHardLim(Iad) = psfHardLimNoTemplate(AD(Iad), Args.SecondMomHardLim, Args.BitDictName);
            end
        end
        if Args.AddMeta
            for Iad=1:1:Nad
                addMeta(AD(Iad));
            end
        end
        if Args.ApplyCalibration
            AD.calibrateTransients;
        end
    end

    for Iad=1:1:Nad
        Info.NCand(Iad) = AD(Iad).CatData.sizeCatalog;
        if Info.NCand(Iad)>0 && AD(Iad).CatData.isColumn('FLAGS_TRANSIENT')
            Info.NPassing(Iad) = sum(AD(Iad).CatData.getCol('FLAGS_TRANSIENT') == 0);
        end
    end
end


function addMeta(AD)
    % Insert the meta data columns of one pair into its candidate catalog, before SCORE

    Header   = AD.HeaderData;
    NumTran  = size(AD.CatData.Catalog,1);
    OnesArray = ones(NumTran,1);

    Mount  = Header.getVal('MOUNTNUM')*OnesArray;
    Cam    = Header.getVal('CAMNUM')*OnesArray;
    CropID = Header.getVal('CROPID')*OnesArray;

    % The object is usually a LAST field ID, possibly with a dot extension
    % (e.g., 1234.ToOTarget); only the field ID is kept, as a double
    Object = Header.getVal('OBJECT');
    if ~isnumeric(Object)
        Object = split(Header.getVal('OBJECT'),'.');
        Object = str2double(Object{1});
    end
    Object = Object*OnesArray;

    FWHM_new     = AD.New.PSFData.fwhm*OnesArray;
    FWHM_ref     = AD.Ref.PSFData.fwhm*OnesArray;
    LIMMAG_new   = AD.New.HeaderData.getVal('LIMMAG')*OnesArray;
    LIMMAG_ref   = AD.Ref.HeaderData.getVal('LIMMAG')*OnesArray;
    LIMMAG_D     = AD.HeaderData.getVal('LIMMAG')*OnesArray;
    PH_COL1_new  = AD.New.HeaderData.getVal('PH_COL1')*OnesArray;
    PH_COL1_ref  = AD.Ref.HeaderData.getVal('PH_COL1')*OnesArray;
    Exposure_new = AD.New.HeaderData.getVal('EXPTIME')*OnesArray;
    Exposure_ref = AD.Ref.HeaderData.getVal('EXPTIME')*OnesArray;
    ZP_new = AD.ZpN*OnesArray;
    ZP_ref = AD.ZpR*OnesArray;
    ZP_D   = AD.ZpD*OnesArray;

    AD.CatData.insertCol(...
        cell2mat({cast(Mount,'double'), cast(Cam,'double'), cast(CropID,'double'), ...
        cast(Object,'double'),...
        cast(FWHM_new,'double'), cast(FWHM_ref,'double'), cast(LIMMAG_new,'double'),...
        cast(LIMMAG_ref,'double'),cast(LIMMAG_D,'double'),cast(ZP_D,'double'),cast(ZP_new,'double'),...
        cast(ZP_ref,'double'),cast(PH_COL1_new,'double'),cast(PH_COL1_ref,'double'), ...
        cast(Exposure_new,'double'),cast(Exposure_ref,'double')}), ...
        'SCORE',...
        {'MOUNT','CAM','CROPID','OBJECT','N_FWHM','R_FWHM','N_LIMMAG',...
        'R_LIMMAG','LIMMAG','ZP','N_ZP','R_ZP', 'N_PH_COL1', 'R_PH_COL1', ...
        'N_EXPTIME','R_EXPTIME'}, ...
        {'','','','','','','mag','mag','mag','','','','','','s','s'});
end


function NFlagged = psfHardLimNoTemplate(AD, SecondMomHardLim, BitDictName)
    % Set the PSFShape bit by the New PSF hard limit in one pair without a PSF-residual template
    % Input  : - A single AstroDiff (e.g., AstroZOGY) object, after
    %            AstroDiff.flagNonTransients.
    %          - The 'SecondMomHardLim' of flagNonTransients [pix^2].
    %          - The bit dictionary name of FLAGS_TRANSIENT.
    % Output : - The number of candidates whose PSFShape bit was set here.
    %            0 when the pair has a template (flagNonTransients applied
    %            the limit), when the PSFShape test did not run (no
    %            FLUX_CONTAM column) or when there are no candidates.

    NFlagged = 0;
    Cat = AD.CatData;

    % flagNonTransients applies the limit itself when the template exists;
    % FLUX_CONTAM is written only where the PSFShape test ran
    HasTemplate = isprop(AD,'S_PSFresid') && ~isempty(AD.S_PSFresid);
    Ran = Cat.sizeCatalog > 0 && all(cellfun(@(C) Cat.isColumn(C), {'FLUX_CONTAM','N_X2','N_Y2','FLAGS_TRANSIENT'}));

    if ~HasTemplate && Ran
        % the same rule as in flagNonTransients: either moment alone, or their sum
        N_X2 = Cat.getCol('N_X2');
        N_Y2 = Cat.getCol('N_Y2');
        OverLim = ((N_X2 + N_Y2) >= SecondMomHardLim(3)) | (max(N_X2, N_Y2) >= SecondMomHardLim(1));

        % set the PSFShape bit of FLAGS_TRANSIENT, keeping the column class
        BD = BitDictionary(BitDictName);
        Bit = uint64(2).^uint64(BD.name2bit('PSFShape'));
        Flags = Cat.getCol('FLAGS_TRANSIENT');
        NewFlags = uint64(Flags);
        NewFlags(OverLim) = bitor(NewFlags(OverLim), Bit);
        NFlagged = sum(NewFlags ~= uint64(Flags));
        Cat.replaceCol(cast(NewFlags, 'like',Flags), {'FLAGS_TRANSIENT'});
    end
end
