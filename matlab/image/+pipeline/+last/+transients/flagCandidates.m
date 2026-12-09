function [AD, Info] = flagCandidates(AD, Args)
    % Measure, flag and calibrate the transient candidates of each (New, Ref) pair.
    %   As in pipelineII (section 8, after the matching to known objects):
    %   1. AstroDiff.measureTransients - the candidate measurements (it uses
    %      the Gaia colors written by the star matching, so it runs after
    %      pipeline.last.transients.matchKnown).
    %   2. AstroDiff.flagNonTransients - the FLAGS_TRANSIENT bits.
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
    %            'AddMeta' - A logical indicating if to add the meta data
    %                   columns. Default is true.
    %            'ApplyCalibration' - A logical indicating if to run
    %                   AstroDiff.calibrateTransients. Default is true.
    % Output : - The AstroDiff object array (the input objects are
    %            modified).
    %          - Info: a structure of arrays, one element per pair:
    %            .NCand - Number of candidates.
    %            .NPassing - Number of candidates with FLAGS_TRANSIENT 0.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [AD, Info] = pipeline.last.transients.flagCandidates(AD);

    arguments
        AD
        Args.measureTransientsArgs cell  = {};
        Args.FilterConfigFile            = '';
        Args.InjectedSrcs                = [];
        Args.AddMeta logical             = true;
        Args.ApplyCalibration logical    = true;
    end

    Nad = numel(AD);
    Info.NCand    = zeros(Nad,1);
    Info.NPassing = zeros(Nad,1);

    if Nad>0
        AD.measureTransients(Args.measureTransientsArgs{:});
        AD.flagNonTransients('ConfigFile',Args.FilterConfigFile, 'injectedSrcs',Args.InjectedSrcs);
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
