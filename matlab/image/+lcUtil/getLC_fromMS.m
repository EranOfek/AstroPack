function [LC, MS, Ind] = getLC_fromMS(T, Args)
    % Retrieve the MAG_BEST light curves of sources listed in a Merged table.
    %   Each row of T is one source in one visit. Using the file-identification
    %   columns stamped by pipeline.last.pipes.searchMatchedSources (ProjName,
    %   TimeTag, CropID, Year, Month, Day, SubDir), the function reconstructs the
    %   visit directory, finds the matching MergedMat file, reads it, and
    %   extracts the light curve of the source whose MatchedSources column index
    %   is SrcIndex. Rows that point to the same file read it only once.
    % Input  : - A table with rows taken from the Merged output of
    %            searchMatchedSources. It must contain the columns SrcIndex,
    %            ProjName, TimeTag, CropID, Year, Month, Day, and SubDir (RA and
    %            Dec are used for the optional position check).
    %          * ...,key,val,...
    %            'BasePath' - Archive root prepended to the stored
    %                   Year/Month/Day/proc/SubDir path. Default is '' (the path
    %                   is then relative to the current directory).
    %            'FieldPSF' - PSF magnitude column. Default is 'MAG_PSF'.
    %            'FieldAper' - Aperture magnitude column. Default is 'MAG_APER_3'.
    %            'ErrPSF' - PSF magnitude-error column. Default is 'MAGERR_PSF'.
    %            'ErrAper' - Aperture magnitude-error column. Default is
    %                   'MAGERR_APER_3'.
    %            'FlagsList' - Passed to lcUtil.selectMagBest so MAG_BEST matches
    %                   the search. Default is
    %                   {'NearEdge','Saturated','NaN','Negative'}.
    %            'FileTemplate' - glob for the MergedMat files in the visit
    %                   directory. Default is '*MergedMat*.hdf5'.
    %            'CheckPos' - Warn when the source position in the file differs
    %                   from the table position by more than PosTolArcsec (guards
    %                   against a SrcIndex / file mismatch). Default is true.
    %            'PosTolArcsec' - Tolerance for that check [arcsec]. Default is 2.
    %            'Verbose' - Warn on rows that could not be resolved. Default true.
    % Output : - LC - A cell array, one element per row of T. Each element is an
    %            [Nepoch x 3] matrix [JD, Mag_Best, MagErr]. Mag_Best is the
    %            per-source choice of lcUtil.selectMagBest, and MagErr is the
    %            matching PSF or aperture error. A row that could not be resolved
    %            is [].
    %          - MS - A MatchedSources object array, one element per row (the
    %            object its light curve came from; rows sharing a file share the
    %            same object). Unresolved rows hold an empty MatchedSources.
    %          - Ind - Column vector, the SrcIndex (MatchedSources column index)
    %            of the source in each row's MS. NaN for an unresolved row.
    % Author : Eran Ofek (Dec 2026)
    % Example: % flare candidates from the searchMS help, then their light curves
    %          F = sortrows(R.Merged(Q&A&P,:), 'Pval_DparaQ');
    %          [LC, MS, Ind] = lcUtil.getLC_fromMS(F, 'BasePath','/last/archive');
    %          plot(LC{1}(:,1), LC{1}(:,2), '.');   % JD vs Mag_Best of the first

    arguments
        T table
        Args.BasePath char              = '';
        Args.FieldPSF char              = 'MAG_PSF';
        Args.FieldAper char             = 'MAG_APER_3';
        Args.ErrPSF char                = 'MAGERR_PSF';
        Args.ErrAper char               = 'MAGERR_APER_3';
        Args.FlagsList cell             = {'NearEdge','Saturated','NaN','Negative'};
        Args.FileTemplate char          = '*MergedMat*.hdf5';
        Args.CheckPos(1,1) logical      = true;
        Args.PosTolArcsec(1,1) double   = 2;
        Args.Verbose(1,1) logical       = true;
    end

    ReqCols = {'SrcIndex','ProjName','TimeTag','CropID','Year','Month','Day','SubDir'};
    Missing = ReqCols(~ismember(ReqCols, T.Properties.VariableNames));
    if ~isempty(Missing)
        error('getLC_fromMS:MissingCols', ...
            'T must carry the file-id columns from searchMatchedSources; missing: %s', ...
            strjoin(Missing, ', '));
    end

    Nrow = height(T);
    LC   = cell(Nrow, 1);
    Ind  = nan(Nrow, 1);
    if Nrow==0
        MS = MatchedSources.empty(0,1);
        return
    end
    MS(Nrow,1) = MatchedSources;                 % distinct default objects

    Cache = containers.Map('KeyType','char', 'ValueType','any');
    HasPos = all(ismember({'RA','Dec'}, T.Properties.VariableNames));

    for Ir=1:1:Nrow
        try
            File = resolveMSFile(T(Ir,:), Args);
            if isempty(File)
                if Args.Verbose
                    warning('getLC_fromMS:NoFile', 'row %d: MergedMat file not found', Ir);
                end
                continue
            end

            if isKey(Cache, File)
                C = Cache(File);
            else
                C.MS = MatchedSources.read(File);
                [C.Mag, C.UseAll] = lcUtil.selectMagBest(C.MS, ...
                    'FieldPSF',Args.FieldPSF, 'FieldAper',Args.FieldAper, ...
                    'FlagsList',Args.FlagsList);
                C.JD = C.MS.JD(:);
                Cache(File) = C;
            end

            Is   = double(T.SrcIndex(Ir));
            Nsrc = size(C.Mag, 2);
            if ~(isfinite(Is) && Is==round(Is) && Is>=1 && Is<=Nsrc)
                if Args.Verbose
                    warning('getLC_fromMS:BadIndex', 'row %d: SrcIndex %g out of range 1..%d', Ir, Is, Nsrc);
                end
                continue
            end

            if Args.CheckPos && HasPos
                [Ok, DistSec] = positionOK(C.MS, Is, T.RA(Ir), T.Dec(Ir), Args.PosTolArcsec);
                if ~Ok && Args.Verbose
                    warning('getLC_fromMS:PosMismatch', ...
                        'row %d: file source is %.1f arcsec from the table position (SrcIndex/file mismatch?)', ...
                        Ir, DistSec);
                end
            end

            if C.UseAll(Is)
                ErrField = Args.ErrPSF;
            else
                ErrField = Args.ErrAper;
            end
            if isfield(C.MS.Data, ErrField)
                MagErr = C.MS.Data.(ErrField)(:, Is);
            else
                MagErr = nan(numel(C.JD), 1);
            end

            % Keep the matrix double. The MergedMat magnitudes are single, so
            % concatenating them with the double JD would downcast JD to single,
            % whose ~0.25-day resolution near JD=2.46e6 collapses the
            % within-visit time spread to zero.
            LC{Ir}   = [double(C.JD), double(C.Mag(:, Is)), double(MagErr(:))];
            MS(Ir,1) = C.MS;
            Ind(Ir)  = Is;
        catch ME
            if Args.Verbose
                warning('getLC_fromMS:RowFailed', 'row %d failed: %s', Ir, ME.message);
            end
        end
    end
end

% =====================================================================
function File = resolveMSFile(Trow, Args)
    % The MergedMat file for one table row: reconstruct the visit directory
    % (BasePath/Year/Month/Day/proc/SubDir) and match ProjName, Time and CropID.
    File = '';
    Dir  = fullfile(Args.BasePath, char(Trow.Year), char(Trow.Month), ...
                    char(Trow.Day), 'proc', char(Trow.SubDir));
    if ~isfolder(Dir)
        return
    end
    D = dir(fullfile(Dir, Args.FileTemplate));
    D = D(~[D.isdir]);
    % Match on Time and CropID: within one visit directory these uniquely
    % identify the file (24 crops, one visit timestamp). ProjName is already
    % fixed by the directory, so it is not part of the match.
    Time = char(Trow.TimeTag);
    Crop = char(Trow.CropID);
    for k=1:1:numel(D)
        if strcmp(char(FileNames.getValFromFileName(D(k).name, 'CropID')), Crop) && ...
           strcmp(char(FileNames.getValFromFileName(D(k).name, 'Time')),   Time)
            File = fullfile(D(k).folder, D(k).name);
            return
        end
    end
end

% =====================================================================
function [Ok, DistSec] = positionOK(MS, Is, RA0, Dec0, TolSec)
    % Compare the median file position of source Is with the table position
    % [deg]. Returns the separation in arcsec and whether it is within TolSec.
    Ok = true;  DistSec = 0;
    if ~isfield(MS.Data, 'RA') || ~isfield(MS.Data, 'Dec')
        return
    end
    RAm  = median(MS.Data.RA(:, Is),  'omitnan');
    Decm = median(MS.Data.Dec(:, Is), 'omitnan');
    if ~isfinite(RAm) || ~isfinite(Decm) || ~isfinite(RA0) || ~isfinite(Dec0)
        return
    end
    dRA     = (RAm - RA0).*cosd(Decm);
    dDec    = Decm - Dec0;
    DistSec = 3600.*hypot(dRA, dDec);
    Ok      = DistSec <= TolSec;
end
