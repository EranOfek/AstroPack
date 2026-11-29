function readULTRASATlabDB(Args)
    % Make .mat DB files of the ULTRASAT lab PSFs from ELOP's ASCII DB and the de-folded PSF stamps
    % Package: imUtil.psf
    % Description: Make the .mat PSF DB files ULTRASATlabPSF<ImRes>.mat from ELOP's ASCII DB
    %              (91 wavelengths x 25 field radii, 1024 x 1024 samples of 0.2 um, 47.5 samples
    %              per pixel). Where a de-folded stamp exists (issue #1486: ELOP's FFT folded the
    %              PSFs wider than its 1024 box back into it), the de-folded stamp is used instead
    %              of the delivered file. Every stamp is put in the middle of a common canvas
    %              (zero-padded or cut), binned to 1/ImRes pixel with a box kernel, its negative
    %              values set to 0, and normalized to unity.
    %              The canvas is rounded up for each ImRes to the smallest even multiple of
    %              47.5/ImRes samples, so that the binning is exact and keeps the stamp center:
    %              2052 samples give 216 x 216 at ImRes = 5 and 432 x 432 at ImRes = 10;
    %              ImRes = 1 and 2 use 2090 samples (44 x 44 and 88 x 88).
    %              Each file holds the variables Dummy, PSFdata<ImRes> [N N 91 25] (PSFdata for
    %              ImRes = 47.5), Status, StatusLegend and SourceInfo; a v7.3 file loads its
    %              variables in alphabetical order, so PSFdata<ImRes> is the 2nd field, as the
    %              readers that take the 2nd field (struct2cell) need.
    %              Status [91 x 25] int8: 0 - delivered, not folded; 1 - de-folded, reliable;
    %              2 - de-folded, uncertain (the light outside ELOP's box is not fixed by the
    %              delivered file); 3 - folded, kept as delivered.
    % Input  : * ...,key,val,...
    %            'RawDir' - directory of ELOP's ASCII DB (psf_wl_<L>nm/f_<J>.txt).
    %                   Default is '' = <Installer data dir 'ULTRASAT_PSF'>/Raw/.
    %            'UnfoldedDir' - directory of the de-folded stamps (psf_wl_<L>nm/f_<J>.mat, each
    %                   with the variables PSF and Info). '' = use the delivered files only.
    %                   Default is ''.
    %            'NotRecalculatedFile' - CSV file in UnfoldedDir listing (columns L_nm, J) the
    %                   folded files kept as delivered (Status = 3). Default is 'lib_not_recalculated.csv'.
    %            'Uncertain' - [R_deg L_nm] rows: at field radius R_deg, the de-folded stamps from
    %                   L_nm to 1100 nm are uncertain (Status = 2). Default is the table of
    %                   issue #1486 (D. Kovaleva, 2026-11-25): [7.92 730; 8.33 480; 8.75 400;
    %                   9.17 310; 9.58 270; 10 240].
    %            'ImRes' - the output resolution(s) in 1/pix units, any of 1, 2, 5, 10, 47.5.
    %                   Default is 5.
    %            'Canvas' - the minimal canvas size [samples], even, >= 1024. Default is 2052.
    %            'OutDir' - output directory. Default is '.' (the current directory).
    %            'Verbosity' - 0 silent, 1 progress per wavelength. Default is 1.
    % Output : - .mat DB files ULTRASATlabPSF<ImRes>.mat in OutDir
    % Author : A.M. Krassilchtchikov (Feb 2023, Nov 2026)
    % Example: imUtil.psf.readULTRASATlabDB('RawDir','/Data1/ULTRASAT_RawPSF', ...
    %                 'UnfoldedDir','/Data1/ULTRASAT_RawPSF/Unfolded','ImRes',5,'OutDir','/tmp/psf');
    arguments
        Args.RawDir char                = '';
        Args.UnfoldedDir char           = '';
        Args.NotRecalculatedFile char   = 'lib_not_recalculated.csv';
        Args.Uncertain (:,2) double     = [7.92 730; 8.33 480; 8.75 400; 9.17 310; 9.58 270; 10 240];
        Args.ImRes double               = 5;
        Args.Canvas (1,1) double        = 2052;
        Args.OutDir char                = '.';
        Args.Verbosity (1,1) double     = 1;
    end

    % lab DB grid
    NBox    = 1024;                     % ELOP's grid size [samples]
    Nwave   = 91;  Wave = linspace(200,1100,Nwave);  % [nm]
    Nrad    = 25;  Rad  = linspace(0,10,Nrad);       % [deg]
    PixRat  = 47.5;                     % samples per ULTRASAT pixel

    if ~all(ismember(Args.ImRes, [1 2 5 10 47.5]))
        error('imUtil:psf:readULTRASATlabDB:ImRes', 'ImRes must be any of 1, 2, 5, 10, 47.5');
    end
    if Args.Canvas < NBox || mod(Args.Canvas,2) ~= 0
        error('imUtil:psf:readULTRASATlabDB:Canvas', 'Canvas must be even and >= %d', NBox);
    end
    if isempty(Args.RawDir)
        I = Installer;
        Args.RawDir = fullfile(I.getDataDir('ULTRASAT_PSF'), 'Raw');
    end
    UseUnfolded = ~isempty(Args.UnfoldedDir);

    % the canvas and stamp size per resolution: the canvas is an even multiple of PixRat/ImRes
    NRes    = numel(Args.ImRes);
    CanvasR = zeros(1,NRes);
    NOut    = zeros(1,NRes);
    for IRes = 1:NRes
        Step          = evenStep(PixRat / Args.ImRes(IRes));
        CanvasR(IRes) = ceil(Args.Canvas / Step) * Step;
        NOut(IRes)    = round(CanvasR(IRes) * Args.ImRes(IRes) / PixRat);
    end
    CanvasMax = max(CanvasR);

    % the status map
    Status = zeros(Nwave, Nrad, 'int8');
    NotRecalc = zeros(0,2);
    if UseUnfolded
        NRFile = fullfile(Args.UnfoldedDir, Args.NotRecalculatedFile);
        if isfile(NRFile)
            T = readtable(NRFile);
            NotRecalc = [T.L_nm T.J];
        elseif Args.Verbosity > 0
            fprintf('No %s: no file is marked as folded and kept as delivered\n', NRFile);
        end
    end
    UncertainFrom = inf(1,Nrad);     % uncertain from this wavelength on [nm], per radius
    for IU = 1:size(Args.Uncertain,1)
        [Dist, IR] = min(abs(Rad - Args.Uncertain(IU,1)));
        if Dist > 0.01
            error('imUtil:psf:readULTRASATlabDB:Uncertain', 'Radius %g deg is not on the DB grid', Args.Uncertain(IU,1));
        end
        UncertainFrom(IR) = Args.Uncertain(IU,2);
    end

    % read, embed, bin
    PSFout = cell(1,NRes);
    for IRes = 1:NRes
        PSFout{IRes} = zeros(NOut(IRes), NOut(IRes), Nwave, Nrad);
    end
    T0 = tic;
    for Iw = 1:Nwave
        for Ir = 1:Nrad
            UnfFile = '';
            if UseUnfolded
                UnfFile = fullfile(Args.UnfoldedDir, sprintf('psf_wl_%dnm',Wave(Iw)), sprintf('f_%d.mat',Ir));
            end
            try
                if ~isempty(UnfFile) && isfile(UnfFile)
                    Stamp = readUnfolded(UnfFile, NBox);
                    if Wave(Iw) >= UncertainFrom(Ir)
                        Status(Iw,Ir) = 2;
                    else
                        Status(Iw,Ir) = 1;
                    end
                else
                    DataFile = fullfile(Args.RawDir, sprintf('psf_wl_%dnm',Wave(Iw)), sprintf('f_%d.txt',Ir));
                    Stamp = readDelivered(DataFile, NBox);
                    if any(NotRecalc(:,1) == Wave(Iw) & NotRecalc(:,2) == Ir)
                        Status(Iw,Ir) = 3;
                    end
                end
                Stamp = embedCenter(Stamp, CanvasMax);
                for IRes = 1:NRes
                    S = embedCenter(Stamp, CanvasR(IRes));
                    if Args.ImRes(IRes) ~= PixRat
                        % box: the target pixel integrates the flux over its area (issue #1296)
                        S = imresize(S, [NOut(IRes) NOut(IRes)], 'box');
                    end
                    S(S < 0) = 0;
                    PSFout{IRes}(:,:,Iw,Ir) = S ./ sum(S,'all');
                end
            catch ME
                error('imUtil:psf:readULTRASATlabDB:Read', '%d nm, f_%d: %s', Wave(Iw), Ir, ME.message);
            end
        end
        if Args.Verbosity > 0
            fprintf('%d nm done (%.0f s)\n', Wave(Iw), toc(T0));
        end
    end

    % save
    Dummy = 0;
    StatusLegend = {0, 'delivered, not folded'; 1, 'de-folded, reliable'; ...
                    2, 'de-folded, uncertain'; 3, 'folded, kept as delivered'};
    for IRes = 1:NRes
        SourceInfo = struct('RawDir', Args.RawDir, 'UnfoldedDir', Args.UnfoldedDir, ...
                            'ImRes', Args.ImRes(IRes), 'CanvasSamples', CanvasR(IRes), ...
                            'SampleUm', 0.2, 'Wave_nm', Wave, 'Rad_deg', Rad, ...
                            'Uncertain', Args.Uncertain, 'Created', char(datetime('now','Format','yyyy-MM-dd HH:mm')), ...
                            'Issue', 'AstroPack #1486');
        if Args.ImRes(IRes) == PixRat
            VarName = 'PSFdata';
        else
            VarName = sprintf('PSFdata%g', Args.ImRes(IRes));
        end
        Out = struct('Dummy', Dummy);
        Out.(VarName)       = PSFout{IRes};
        Out.Status          = Status;
        Out.StatusLegend    = StatusLegend;
        Out.SourceInfo      = SourceInfo;
        FName = fullfile(Args.OutDir, sprintf('ULTRASATlabPSF%g.mat', Args.ImRes(IRes)));
        save(FName, '-struct', 'Out', '-v7.3');
        if Args.Verbosity > 0
            fprintf('%s written: [%d %d %d %d]\n', FName, size(PSFout{IRes}));
        end
    end
end

%%% internal functions

function Step = evenStep(SampPerOutPix)
    % the smallest even integer multiple of the output pixel size [samples]
    Step = 2;
    while abs(Step/SampPerOutPix - round(Step/SampPerOutPix)) > 1e-9
        Step = Step + 2;
    end
end

function Stamp = readDelivered(DataFile, NBox)
    % ELOP's ASCII file: 10 header lines, then NBox lines of NBox values;
    % transposed so that rows = lines of the file, as in the de-folded stamps
    FileID = fopen(DataFile, 'r');
    if FileID < 0
        error('cannot open %s', DataFile);
    end
    Cleanup = onCleanup(@() fclose(FileID));
    for Skip = 1:10
        fgets(FileID);
    end
    [Stamp, Count] = fscanf(FileID, '%f', [NBox NBox]);
    if Count ~= NBox*NBox
        error('incomplete data file %s', DataFile);
    end
    Stamp = Stamp.';
end

function Stamp = readUnfolded(UnfFile, NBox)
    % a de-folded stamp: canvas x canvas, ELOP's box in the middle
    S = load(UnfFile, 'PSF', 'Info');
    Stamp = double(S.PSF);
    N = size(Stamp,1);
    if size(Stamp,2) ~= N || mod(N,2) ~= 0 || S.Info.BoxRows(1) ~= N/2 - NBox/2 + 1
        error('unexpected canvas or box position in %s', UnfFile);
    end
end

function Out = embedCenter(A, M)
    % cut or zero-pad a square even-sized array to M x M, keeping its center
    N = size(A,1);
    if N >= M
        Ind = N/2 - M/2 + (1:M);
        Out = A(Ind, Ind);
    else
        Out = zeros(M);
        Ind = M/2 - N/2 + (1:N);
        Out(Ind, Ind) = A;
    end
end
