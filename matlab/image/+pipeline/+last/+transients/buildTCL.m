function [TCL1, ADc, TCL2, Info] = buildTCL(AD, Args)
    % Build the transients catalogs of a visit (TCL1, TCL2) and the cutouts of the transient candidates.
    %   As in pipelineII (section 9):
    %   1. TCL1 - the candidate catalogs of all pairs merged, sorted by Dec.
    %   2. ADc - cutouts (AstroDiff.cutoutTransients) around the
    %      candidates that pass all the filters (FLAGS_TRANSIENT 0), made
    %      from AstroDiff.removeNonTransients.
    %   3. Optionally, the duplicates between sub images are removed from
    %      TCL1 (pipeline.last.transients.removeDuplicates), and the cutouts
    %      of the removed candidates are dropped from ADc.
    %   4. TCL2 - TCL1 without the candidates that have any of the
    %      'SubselectionFalse' bits in FLAGS_TRANSIENT.
    %   The candidates must be measured and flagged
    %   (AstroDiff.measureTransients, AstroDiff.flagNonTransients).
    %   Moved from pipeline.last.pipes.pipelineII (section 9).
    % Input  : - An AstroDiff (e.g., AstroZOGY) object array, with the
    %            candidate catalogs in CatData.
    %          * ...,key,val,...
    %            'KillDuplicates' - A logical indicating if to remove the
    %                   duplicates between sub images. Default is true.
    %            'removeDuplicatesArgs' - A cell array of arguments to pass
    %                   to pipeline.last.transients.removeDuplicates, after
    %                   'ImageSize'. Default is {}.
    %            'MakeCutouts' - A logical indicating if to make the
    %                   cutouts. If false, ADc is an empty AstroZOGY.
    %                   Default is true.
    %            'cutoutTransientsArgs' - A cell array of arguments to pass
    %                   to AstroDiff.cutoutTransients. Default is {}.
    %            'SubselectionFalse' - A cell array of FLAGS_TRANSIENT bit
    %                   names. Candidates with any of them are not in TCL2.
    %                   If empty, TCL2 is TCL1.
    %                   Default is {'BadPixelHard', 'LIMMAG', 'Negative',
    %                   'Overdensity', 'PVDist', 'Streak', 'PSFShape'}.
    %            'BitDictName' - The bit dictionary of FLAGS_TRANSIENT.
    %                   Default is 'BitMask.TransientsFilter.Default'.
    % Output : - TCL1: an AstroCatalog of all the candidates of the visit.
    %          - ADc: an AstroDiff object array, one element per cutout.
    %            One empty AstroZOGY if there are no cutouts.
    %          - TCL2: an AstroCatalog of the candidates of TCL1 that pass
    %            'SubselectionFalse'.
    %          - Info: a structure:
    %            .NCand - Number of candidates, before the duplicate removal.
    %            .NPassing - Number of candidates with FLAGS_TRANSIENT 0,
    %                   before the duplicate removal.
    %            .NDuplicates - Number of candidates removed as duplicates.
    %            .NPassingNoDup - NPassing after the duplicate removal.
    %            .NCutouts - Number of cutouts in ADc.
    %            .NCutoutsKilled - Number of cutouts dropped as duplicates.
    %            .NTCL1 - Number of candidates in TCL1.
    %            .NTCL2 - Number of candidates in TCL2.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: AD.measureTransients; AD.flagNonTransients;
    %          [TCL1, ADc, TCL2, Info] = pipeline.last.transients.buildTCL(AD);

    arguments
        AD
        Args.KillDuplicates logical        = true;
        Args.removeDuplicatesArgs cell     = {};
        Args.MakeCutouts logical           = true;
        Args.cutoutTransientsArgs cell     = {};
        Args.SubselectionFalse cell        = {'BadPixelHard', 'LIMMAG', 'Negative', ...
                                              'Overdensity', 'PVDist', 'Streak', 'PSFShape'};
        Args.BitDictName                   = 'BitMask.TransientsFilter.Default';
    end

    Nobj = numel(AD);

    % 1. TCL1: all the candidates of the visit
    for Iobj=Nobj:-1:1
        TranCat(Iobj) = AD(Iobj).CatData;
    end
    TCL1 = merge(TranCat);
    TCL1.sortrows('Dec');

    Info.NCand    = TCL1.sizeCatalog;
    Info.NPassing = sum(TCL1.getCol('FLAGS_TRANSIENT') == 0);

    % 2. cutouts of the candidates that pass all the filters
    if Args.MakeCutouts
        ADn = removeNonTransients(AD);
        ADc = ADn.cutoutTransients(Args.cutoutTransientsArgs{:});
        clear ADn;
        NADc = numel(ADc);
        if NADc == 1 && isempty(ADc(1).Table)
            NADc = 0;
        end
    else
        ADc  = AstroZOGY();
        NADc = 0;
    end
    Info.NCutoutsKilled = 0;

    % 3. duplicates between sub images
    Info.NDuplicates = 0;
    if Args.KillDuplicates
        [TCL1, Duplicate] = pipeline.last.transients.removeDuplicates(TCL1, ...
                                'ImageSize',size(AD(1).Image), Args.removeDuplicatesArgs{:});
        TCL1.sortrows('Dec');
        Info.NDuplicates = sum(Duplicate);

        % drop the cutouts of the removed candidates: a cutout survives if
        % its candidate is still in TCL1 (same X, Y, RA and Dec)
        NPassingNoDup = sum(TCL1.getCol('FLAGS_TRANSIENT') == 0);
        if NADc > 0 && Info.NPassing > NPassingNoDup
            PassingTranCat = TCL1.selectRows(TCL1.getCol('FLAGS_TRANSIENT') == 0);
            [MergedX, MergedY]    = PassingTranCat.getXY('ColX','XPEAK','ColY','YPEAK');
            [MergedRA, MergedDec] = PassingTranCat.getLonLat('rad');
            NotKilled = true(NADc,1);
            for IADc=1:1:NADc
                TC = ADc(IADc).CatData;
                [ADcX, ADcY]     = TC.getXY('ColX','XPEAK','ColY','YPEAK');
                [ADcRA, ADcDec]  = TC.getLonLat('rad');
                NotKilled(IADc) = any(ismember(MergedX, ADcX) & ismember(MergedY, ADcY) & ...
                                      ismember(MergedRA, ADcRA) & ismember(MergedDec, ADcDec));
            end
            ADc(~NotKilled) = [];
            Info.NCutoutsKilled = sum(~NotKilled);
            NADc = numel(ADc);
            if NADc == 0
                % as when there are no candidates at all (issue #1374)
                ADc = AstroZOGY();
            end
        end
    end
    Info.NPassingNoDup = sum(TCL1.getCol('FLAGS_TRANSIENT') == 0);
    Info.NCutouts      = NADc;

    % 4. TCL2: without the candidates that fail the selected filters
    TCL2 = TCL1;
    if ~isempty(Args.SubselectionFalse)
        BD_TF = BitDictionary(Args.BitDictName);
        Flags = TCL2.getCol('FLAGS_TRANSIENT');
        Subselect = true(numel(Flags),1);
        for IFlags=1:1:numel(Args.SubselectionFalse)
            Subselect = Subselect & ~BD_TF.findBit(Flags, Args.SubselectionFalse{IFlags});
        end
        TCL2 = TCL2.selectRows(Subselect);
    end

    Info.NTCL1 = TCL1.sizeCatalog;
    Info.NTCL2 = TCL2.sizeCatalog;
end
