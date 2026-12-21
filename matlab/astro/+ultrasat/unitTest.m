function Result = unitTest()
    % Package Unit-Test   
    
    % testing the ADU formats (counts2ADU, ADU2e, writeADU):

    testADUFormat();
    testADUElectrons();

    % testing the source catalog file of usim:

    testSimCatalog();

    % testing usim simulation utility:
    
    SimA = ultrasat.usim('Cat',1000, 'Tile', 'A');
    SimB = ultrasat.usim('Cat',1000, 'Tile', 'B');
    SimC = ultrasat.usim('Cat',1000, 'Tile', 'C');
    SimD = ultrasat.usim('Cat',1000, 'Tile', 'D', 'SaveTextCat',true);

    % the text catalog has a line of 8 columns per source:
    
    TextCat = readmatrix('SimImage_tileD_InCat.txt', 'FileType','text', 'NumHeaderLines',1);
    assert(isequal(size(TextCat), [size(SimD.CatData.Catalog,1) 8]) && ...
           max(abs(TextCat - SimD.CatData.Catalog(:,1:8)), [], 'all') < 0.051, 'usim: wrong _InCat.txt');

    MergedImage = ultrasat.umergeTileImages ();

    % testing multiple extended-object simulation in a single call:

    SimExt = ultrasat.usim('ExtProfileType','sersic', ...
        'ExtProfilePar',[40 4 1; 12 2 1; 60 4 1], ...
        'ExtSizeRA',[200 60 400],'ExtSizeDec',[200 60 250],'ExtOversampling',1, ...
        'ExtRA0',[221.60 221.75 221.99],'ExtDec0',[56.30 56.40 56.45], ...
        'ExtMag',[12 15 13],'ExtSpecType','BB','ExtSpec',[8000;6000;12000], ...
        'Tile','B','Exposure',[1 300],'OutName','SimImageExt');

    % testing the CrudeSNR estimate (usim's Args.SNRMethod):

    testCrudeSNR();

    % testing ULTRASAT PSF image content:

    I = Installer;
    PSF_db = sprintf('%s%s',I.getDataDir('ULTRASAT_PSF'),'/ULTRASATlabPSF5.mat');
    ReadDB = struct2cell ( io.files.load1(PSF_db) ); % PSF data at the chosen spatial resolution
    PSFdata = ReadDB{2};
    
    ContRad = zeros(91,25);
    Lam = 200:10:1100;
    Rad = linspace(0,10,25);
    for iR = 1:25
        for iL = 1:91
            ContRad(iL,iR) = imUtil.psf.quantileRadius(PSFdata(:,:,iL,iR),'Level',0.9)./5;
        end
    end
    imagesc('XData',Rad,'YData',Lam,'CData',ContRad)
        
	Result = true;
    
    !rm SimImage* 
end

function testADUFormat()
    % Tests of the ADU formats of counts2ADU and ADU2e, and of the files of writeADU (issue #1576)
    Bias    = [398.75 412.80];
    Counts  = single([0 100 5000 11400 11600 50000 1.6e5]);
    IsLow   = logical([0 0 0 0 1 1 1]);
    NoNoise = {'ReadNoiseADU', [0 0]};
    % 'camera': even values up to 16382, the gain chosen by the threshold and kept in the lowest bit
    [Word, Info] = ultrasat.counts2ADU(Counts, [], NoNoise{:});
    Value        = ultrasat.counts2ADU(Counts, [], NoNoise{:}, 'IncludeGainBit', false);
    assert(isequal(Info.LowGain, IsLow) && isequal(mod(Word,2) == 1, IsLow), 'counts2ADU: wrong gain');
    assert(isequal(Value + int16(IsLow), Word) && all(mod(Value,2) == 0), 'counts2ADU: the value must be even');
    assert(ultrasat.counts2ADU(1e6, false, NoNoise{:}) == 16382, 'counts2ADU: no cut at the converter range');
    % back to electrons: within the step of 2 ADU, from the gain bit and from the mask, with gain maps
    Step = 2 ./ (1.185 .* ~IsLow + 0.074 .* IsLow);
    [~, Back1] = ultrasat.ADU2e(Word,  'Format','camera', 'Bias',Bias);
    [~, Back2] = ultrasat.ADU2e(Value, 'Format','camera', 'Bias',Bias, 'GainMask',IsLow, ...
                                'HighGain',1.185.*ones(size(Word)), 'LowGain',0.074.*ones(size(Word)));
    assert(all(abs(Back1 - Counts) <= 0.51.*Step) && max(abs(Back2 - Back1)) < 0.1, 'ADU2e: wrong counts, camera format');
    % the dropped bit makes no bias on average
    Ramp = single(linspace(0, 1e4, 1e5));
    [~, Back] = ultrasat.ADU2e(ultrasat.counts2ADU(Ramp, true, NoNoise{:}), 'Format','camera', 'Bias',Bias);
    assert(abs(mean(Back - Ramp)) < 0.2, 'ADU2e: the dropped bit is not corrected');
    % 'decimal': 3 digits
    Word = ultrasat.counts2ADU(Counts, IsLow, NoNoise{:}, 'Format','decimal');
    [~, Back] = ultrasat.ADU2e(Word, 'Format','decimal', 'Bias',Bias);
    Value = Counts ./ Step .* 2 + Bias(1 + IsLow);
    assert(all(abs(Back - Counts) ./ Step .* 2 <= 0.0051 .* Value), 'ADU2e: wrong counts, decimal format');
    % the file: values and the extension CHANNEL
    File   = [tempname '.fits'];
    Remove = onCleanup(@() delete(File));
    [Value, Info] = ultrasat.counts2ADU(repmat(Counts, 5, 1), [], NoNoise{:}, 'IncludeGainBit', false);
    ultrasat.writeADU(File, Value, Info.LowGain, 'Header', Info.Header);
    assert(isequal(single(FITS.read1(File)), single(Value)) && isequal(FITS.read1(File, 2) > 0, Info.LowGain), ...
           'writeADU: the file differs from the input');
end

function testADUElectrons()
    % usim's ADUElectrons: the ADU image converted back to electrons with its bias, against the
    % original image plus the bias (issue #1576)
    [Col, Row] = meshgrid(1:4738);
    Bias = {398.75 + Col./100, 412.80 + Row./100};   % maps that differ from their transposes
    [Sim, ~, ADU, Electrons] = ultrasat.usim('Cat',[1000 2000; 3000 1500], 'Mag',13, 'Exposure',[1 300], ...
                                             'OutType','none', 'Seed',1, 'ADUElectrons',true, 'Bias',Bias);
    IsLow = ADU(:,:,2) > 0;
    Diff  = Electrons - Sim.Image - (Bias{1}./1.185.*~IsLow + Bias{2}./0.074.*IsLow);
    assert(any(IsLow, 'all') && max(abs(Diff(~IsLow))) < 0.86, 'usim: wrong electrons from ADU, high gain');
    Nlow  = sum(IsLow, 'all');
    assert(abs(mean(Diff(IsLow))) < 5.*28./sqrt(Nlow) && max(abs(Diff(IsLow))) < 200, 'usim: wrong electrons from ADU, low gain');
    Failed = false;
    try
        ultrasat.usim('Cat',1, 'Exposure',[3 300], 'OutType','none', 'ADUElectrons',true);
    catch ME
        Failed = contains(ME.message, 'ADUElectrons');
    end
    assert(Failed, 'usim: ADUElectrons must be refused for several exposures');
end

function testSimCatalog()
    % usim's _Catalog.fits against the noiseless image: the electrons of isolated sources (one of
    % them cut by the tile edge, one off the tile) and the background table (issue #1576)
    Dir    = tempname;
    mkdir(Dir);
    Remove = onCleanup(@() rmdir(Dir, 's'));
    [Col, Row] = meshgrid(1:4738);
    Flat   = 1 + 0.1.*sin(Col./7) + 0.05.*cos(Row./300);      % differs from its transpose
    Sim    = ultrasat.usim('Cat',[1000.3 3000.6; 5000 100; 3500 700; 2000.2 4738.1], 'Mag',[15 15 16 14], 'Ebv',[0 0 0.1 0], ...
                           'FiltFam','GAIA', 'Filt','G', 'SpecType','Pickles', 'Spec',[5800 4.4; 5800 4.4; 9600 4.1; 5800 4.4], ...
                           'Exposure',[2 300], 'FlatMatrix',Flat, 'NoisePoisson',false, 'OutDir',Dir);
    File   = fullfile(Dir, 'SimImage_tileB_Catalog.fits');
    [Src, Head] = FITS.readTable1(File);
    Back   = FITS.readTable1(File, 'HDUnum',3);
    Excess = Sim.Image - Sim.Back;
    Sum    = zeros(3,1);
    for Isrc = 1:3
        Sum(Isrc) = sum(Excess(abs(Row - Src.Y(Isrc)) < 100 & abs(Col - Src.X(Isrc)) < 100), 'double');
    end
    assert(isequal(Src.InRow, [1; 3; 4]) && all(abs(Src.Electrons./Sum - 1) < 2e-3), 'usim: wrong electrons in the catalog');
    assert(all(abs(Src.TileFrac(1:2) - 1) < 1e-6) && Src.TileFrac(3) > 0.3 && Src.TileFrac(3) < 0.7, 'usim: wrong TileFrac');
    assert(isequal(Src.SpecPar1, [5800; 9600; 5800]) && max(abs(Src.Ebv - [0; 0.1; 0])) < 1e-6 && ...
           strcmp(Head{strcmp(Head(:,1),'FILT1'),2}, 'GAIA/G'), 'usim: wrong input columns in the catalog');
    assert(abs(Src.Back(1) - Sim.Back(3001,1000)) < 1e-3, 'usim: wrong background of a source');
    assert(abs(Back.Mean(7)./mean(Sim.Back,'all','double') - 1) < 1e-5 && abs(sum(Back.Mean(1:4))./Back.Mean(7) - 1) < 1e-5 && ...
           abs(Back.Variance(7) - Back.Mean(7) - 16) < 1e-2, 'usim: wrong background table');
    assert(~isfile(fullfile(Dir, 'SimImage_tileB_InCat.txt')), 'usim: the text catalog must be off by default');
end

function testCrudeSNR()
    % Regression tests for usim's CrudeSNR column (Args.SNRMethod).
    % The simulated image has a per-pixel variance of (source counts + background counts
    % + read-out/cross-talk variance), which usim returns as the Var layer, so the S/N of
    % an aperture A is  sum_A S / sqrt( sum_A Var ). Until Sep 2026 the column dropped the
    % source term (now SNRMethod = 'legacy') and read ~8x too high for bright sources.
    % The checks below do not reuse usim's own S/N code: the reference is computed from
    % the noiseless image and the Var layer usim writes, and verified by a Monte Carlo
    % over Poisson (+ Gaussian read-out/cross-talk) realisations of that same image.

    RngState = rng;
    rng(20260923);
    Cleanup  = onCleanup(@() rng(RngState));

    % three well-separated sources: bright (shot limited), medium, faint (background limited)
    Cat    = [1000 1000; 2400 2400; 3600 1400];
    Common = {'Cat',Cat,'SkyCat',false,'SpecType','BB','Spec',5800, ...
              'Exposure',[1 300],'Tile','B','OutType','none'};
    Mag    = [14; 17; 21];

    getSNR = @(Sim) Sim.CatData.Catalog(:, strcmp(Sim.CatData.ColNames,'SNR'));
    getCPS = @(Sim) Sim.CatData.Catalog(:, strcmp(Sim.CatData.ColNames,'Counts/s'));

    % 1. 'legacy' must stay exactly linear in flux: ultrasat.ELOPsim used to invert it in
    %    closed form, and it is kept only for callers that rely on that
    Leg1 = ultrasat.usim(Common{:}, 'Mag', Mag,       'SNROnly', true, 'SNRMethod', 'legacy');
    Leg2 = ultrasat.usim(Common{:}, 'Mag', Mag + 2.5, 'SNROnly', true, 'SNRMethod', 'legacy');
    assert( all( abs( getSNR(Leg1)./getSNR(Leg2) - 10 ) < 1e-8 ), ...
            'usim: SNRMethod=''legacy'' is no longer linear in flux');

    % 2. ordering and physical bounds of the other methods, per source
    Ap  = ultrasat.usim(Common{:}, 'Mag', Mag, 'SNROnly', true);   % default = 'aperture'
    Opt = ultrasat.usim(Common{:}, 'Mag', Mag, 'SNROnly', true, 'SNRMethod', 'optimal');
    Sh  = ultrasat.usim(Common{:}, 'Mag', Mag, 'SNROnly', true, 'SNRMethod', 'shot');
    SNRap = getSNR(Ap);  SNRopt = getSNR(Opt);  SNRleg = getSNR(Leg1);  SNRsh = getSNR(Sh);
    Scnt  = getCPS(Ap) .* 300;                               % total source counts
    assert( all(SNRap > 0) && all(isfinite(SNRap)), 'usim: aperture CrudeSNR not positive/finite');
    assert( all(SNRopt >= SNRap .* (1 - 1e-12)), 'usim: optimal S/N below aperture S/N');
    assert( all(SNRap  < SNRleg), 'usim: aperture S/N not below the background-only legacy value');
    assert( all(SNRsh  < SNRleg), 'usim: shot S/N not below the background-only legacy value');
    assert( all(SNRopt < sqrt(Scnt)), 'usim: S/N exceeds the pure shot-noise ceiling sqrt(counts)');
    % the bright source is shot limited, so its legacy value must be far too high
    assert( SNRleg(1) ./ SNRap(1) > 3, 'usim: legacy/aperture ratio for a bright source is implausibly small');

    % 3. unknown method names must be rejected
    Threw = false;
    try
        ultrasat.usim(Common{:}, 'Mag', Mag, 'SNROnly', true, 'SNRMethod', 'nonsense');
    catch ME
        Threw = strcmp(ME.identifier, 'ultrasat:usim:UnknownSNRMethod');
    end
    assert(Threw, 'usim: an unknown SNRMethod was not rejected with ultrasat:usim:UnknownSNRMethod');

    % 4. end to end: the 'aperture' S/N against the noiseless image usim actually writes
    Sim   = ultrasat.usim(Common{:}, 'Mag', Mag, 'NoisePoisson', false);
    Image = Sim.Image;                           % [row = Y, col = X], expected counts
    Var   = Sim.Var;                             % the expected variance per pixel
    VarRead = median(Var - max(Image,0), 'all'); % the read-out + cross-talk variance
    SNR   = getSNR(Sim);
    X     = Sim.CatData.Catalog(:, strcmp(Sim.CatData.ColNames,'X'));
    Y     = Sim.CatData.Catalog(:, strcmp(Sim.CatData.ColNames,'Y'));
    Back  = median(Image, 'all');                % = Back.Tot: the image is almost all sky
    Half  = 20;
    Nmc   = 2000;
    for Isrc = 1:1:numel(SNR)
        Rows = round(Y(Isrc)) + (-Half:Half);
        Cols = round(X(Isrc)) + (-Half:Half);
        Cut  = Image(Rows, Cols);
        VarCut = Var(Rows, Cols);
        Src  = Cut - Back;                       % expected source counts per pixel
        [Cc, Rr] = meshgrid(Cols, Rows);
        W    = max(Src, 0);
        Rad  = sqrt( (Rr - sum(W.*Rr,'all')./sum(W,'all')).^2 + ...
                     (Cc - sum(W.*Cc,'all')./sum(W,'all')).^2 );
        % best circular aperture, computed independently of usim's S/N code: grow it one
        % pixel at a time in order of distance from the centroid. NB: a coarse radius
        % grid is NOT good enough here -- a faint, background-limited source's optimal
        % aperture holds only ~7 pixels, and missing the right pixel set costs several
        % percent (a 0.5 px grid put the mag-21 source 3.3% low). For the same reason
        % the source positions are integer pixels: moving the aperture centre by up to
        % half a pixel changes that source's best S/N by up to ~14%, and usim's estimate
        % (made on the stamp's own grid) is only comparable at matching pixel phase.
        [~, Order] = sort(Rad(:));
        CumS  = cumsum(Src(Order));
        Snr   = CumS ./ sqrt( cumsum(VarCut(Order)) );
        [Best, Npix] = max(Snr);
        Mask  = false(size(Src));
        Mask(Order(1:Npix)) = true;
        assert( abs(SNR(Isrc)./Best - 1) < 0.03, ...
                'usim: source %d: CrudeSNR %.3g differs from the image-based value %.3g by >3%%', ...
                Isrc, SNR(Isrc), Best);

        % Monte Carlo: the formula must describe the noise scatter in that aperture
        Flux = zeros(Nmc,1);
        for Imc = 1:1:Nmc
            Real      = poissrnd(Cut) + sqrt(VarRead).*randn(size(Cut));
            Flux(Imc) = sum(Real(Mask)) - Npix.*Back;
        end
        SNRmc = mean(Flux) ./ std(Flux);
        % MC relative error ~ 1/sqrt(2*Nmc) = 1.6%, plus the faint source's mean(Flux) noise
        assert( abs(SNRmc./Best - 1) < 0.06, ...
                'usim: source %d: Monte Carlo S/N %.3g differs from the predicted %.3g by >6%%', ...
                Isrc, SNRmc, Best);
    end
end
