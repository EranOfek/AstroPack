function [Cat, Info] = buildPowerLawCatalog(Args)
    % The source catalog of a DUT set from a power law of GALEX NUV counts: random uniform positions in a cone, U for one SED
    %   The arguments are the fields of Cfg.Catalog of ultrasat.dut.config
    %   with 'CatType' 'PowerLaw':
    %   C = ultrasat.simconfig.toArgs(Cfg.Catalog); ultrasat.dut.buildPowerLawCatalog(C{:}).
    %   1. The number of sources is a Poisson draw with the mean
    %      Area * integral of dN/dm = 10^(Slope*NUV + Intercept) [deg^-2 mag^-1]
    %      over NUVRange, Area the cone of Radius around (RA0, Dec0).
    %   2. Each source: a position random uniform on the sphere inside the
    %      cone (the same probability per unit area, no clustering) and an
    %      NUV from the power law (continuous, by the inverse cumulative
    %      distribution).
    %   3. U (AB, the r = 0 filter) = NUV + (U - NUV) of the SED, by
    %      ultrasat.dut.sedColors; the sources with U <= MaxU are kept.
    %      SED 'MultiSED' (Mix = ultrasat.dut.classMix(ClassMix)), after
    %      the draws of step 2: each power-law source is kept, as a
    %      non-stellar source (galaxy or QSO, SEDClass 1, U from NUV with
    %      NonStellarSED), with the probability Mix.NonStellarFrac of its NUV
    %      bin; the stars are drawn apart (USource 6): per class k and U bin
    %      i a Poisson number of mean Area*Mix.StarDensity(i,k-1), positions
    %      random uniform in the cone, U uniform in the bin, NUV NaN.
    %   The draws do not depend on the SED, so catalogs of different SEDs
    %   with the same Seed have the same sources (positions and NUV); the
    %   one with the more negative U - NUV keeps more of them.
    %   Columns: as ultrasat.dut.buildSourceCatalog, so the same downstream
    %   code reads both: RA, Dec [deg], U [AB mag], USource (5: power law,
    %   U from NUV with the set's SED; 6: 'MultiSED' star), G, BP, RP, Plx, ErrPlx (NaN), NUV
    %   [AB mag], e_NUV, FUV, e_FUV, MatchDist, Nblend (NaN), SynthParent (0),
    %   InGap (0); 'MultiSED' only: SEDClass (the class index in
    %   ultrasat.dut.classMix(ClassMix).Classes).
    %   Writes OutFile (a FITS binary table).
    % Input  : * ...,key,val,...
    %            'CatType' - must be 'PowerLaw' (the field that selects this
    %                   builder in ultrasat.dut.simulateSet).
    %            'RA0', 'Dec0' - [deg] the cone center. Default is 254, 64.
    %            'Radius' - [deg] the cone radius. Default is 15.
    %            'MaxU' - Default is 22.5.
    %            'SED' - one SED for all sources: 'BB<Teff>' or a Pickles
    %                   template name; or 'MultiSED': an SED per source from
    %                   ClassMix. Default is 'G2V'.
    %            'ClassMix' - 'MultiSED' only: the name of the mix, as
    %                   ultrasat.dut.classMix. Default is 'N3'.
    %            'NonStellarSED' - 'MultiSED' only: the SED of the class
    %                   'nonstellar' (galaxies and QSOs). Default is 'BB20000'.
    %            'Slope' - of log10 dN/dm. Default is 0.312.
    %            'Intercept' - of log10 dN/dm, with dN/dm per deg^2 per mag.
    %                   Default is -3.950 (with Slope 0.312: the GALEX AIS
    %                   counts of the N3 field, NUV 15-20.5, Nov 2026).
    %            'NUVRange' - [mag] the NUV range of the law. Default is [13 26].
    %            'GABminusVega' - G(AB) - G(Vega), for sedColors. Default is 0.1136.
    %            'Seed' - Default is 1.
    %            'OutFile' - '' (default): nothing is written.
    %            'Header' - N x 3 cell {key, value, comment} added to the table
    %                   header (e.g. ultrasat.simconfig.headerRows). Default is {}.
    %            'Verbose' - Default is true.
    % Output : - Cat: a table of the sources (the columns above).
    %          - Info: the expected and drawn counts, U - NUV, the kept
    %            sources per class ('MultiSED') and the files.
    % Author : D. Kovaleva (Nov 2026)
    % Example: Cfg = ultrasat.dut.config('CatType', 'PowerLaw', 'ConfigN', 4);
    %          C = ultrasat.simconfig.toArgs(Cfg.Catalog);
    %          [Cat, Info] = ultrasat.dut.buildPowerLawCatalog(C{:});
    %          [Cat, Info] = ultrasat.dut.buildPowerLawCatalog('CatType','PowerLaw','Radius',1,'Verbose',false);
    %          [Cat, Info] = ultrasat.dut.buildPowerLawCatalog('SED','MultiSED','Radius',1,'Verbose',false);

    arguments
        Args.CatType (1,:) char {mustBeMember(Args.CatType, {'PowerLaw'})} = 'PowerLaw'
        Args.RA0 (1,1) double = 254
        Args.Dec0 (1,1) double = 64
        Args.Radius (1,1) double {mustBePositive} = 15
        Args.MaxU (1,1) double = 22.5
        Args.SED (1,:) char = 'G2V'
        Args.ClassMix (1,:) char = 'N3'
        Args.NonStellarSED (1,:) char = 'BB20000'
        Args.Slope (1,1) double {mustBePositive} = 0.312
        Args.Intercept (1,1) double = -3.950
        Args.NUVRange (1,2) double = [13 26]
        Args.GABminusVega (1,1) double = 0.1136
        Args.Seed (1,1) double = 1
        Args.OutFile char = ''
        Args.Header cell = {}
        Args.Verbose (1,1) logical = true
    end
    Say = @(varargin) Args.Verbose && fprintf([varargin{1} '\n'], varargin{2:end});
    if Args.NUVRange(2) <= Args.NUVRange(1)
        error('dut:buildPowerLawCatalog:NUVRange', 'NUVRange must be increasing, got %s', mat2str(Args.NUVRange));
    end
    RngSaved   = rng;
    rng(Args.Seed);
    RngRestore = onCleanup(@() rng(RngSaved)); %#ok<NASGU>
    T0 = tic;

    % 1. the number of sources
    Area  = 2*pi*(1 - cosd(Args.Radius)) * (180/pi)^2;                 % [deg^2]
    A     = Args.Slope * log(10);
    E1    = 10.^(Args.Slope .* Args.NUVRange);
    Nexp  = Area * 10^Args.Intercept * (E1(2) - E1(1)) / A;
    N     = poissrnd(Nexp);

    % 2. positions in the cone and NUV, by the inverse cumulative distributions
    CosT  = 1 - rand(N, 1) .* (1 - cosd(Args.Radius));
    SinT  = sqrt(1 - CosT.^2);
    Phi   = 2*pi*rand(N, 1);
    SinD  = sind(Args.Dec0) .* CosT + cosd(Args.Dec0) .* SinT .* cos(Phi);
    Dec   = asind(SinD);
    RA    = mod(Args.RA0 + atan2d(sin(Phi) .* SinT .* cosd(Args.Dec0), CosT - sind(Args.Dec0) .* SinD), 360);
    NUV   = log10(E1(1) + rand(N, 1) .* (E1(2) - E1(1))) ./ Args.Slope;

    % 3. U of the SED and the cut; 'MultiSED': the power-law sources kept as
    %    non-stellar, then the stars from the star densities of the class mix
    IsMulti = strcmp(Args.SED, 'MultiSED');
    if IsMulti
        Mix = ultrasat.dut.classMix(Args.ClassMix);
        if Args.NUVRange(1) < Mix.Edges(1) || Args.NUVRange(2) > Mix.Edges(end)
            error('dut:buildPowerLawCatalog:ClassMixRange', 'NUVRange %s is outside the NUV bins of the class mix %s (%g-%g)', ...
                  mat2str(Args.NUVRange), Args.ClassMix, Mix.Edges(1), Mix.Edges(end));
        end
        Ncls  = numel(Mix.Classes);
        SEDs  = Mix.SED;
        SEDs{1} = Args.NonStellarSED;
        [~, UmNUV] = ultrasat.dut.sedColors(Args.NonStellarSED, Args.GABminusVega);
        NonSt = rand(N, 1) < Mix.NonStellarFrac(discretize(NUV, Mix.Edges));
        % the stars: a Poisson number per class and U bin, uniform positions in the cone and U in the bin
        Ns    = poissrnd(Area .* Mix.StarDensity);                     % [NU x Ncls-1]
        Nst   = sum(Ns(:));
        [Iu, Ik] = ndgrid(1:size(Ns,1), 2:Ncls);
        Iu    = repelem(Iu(:), Ns(:));
        StCls = repelem(Ik(:), Ns(:));
        CosS  = 1 - rand(Nst, 1) .* (1 - cosd(Args.Radius));
        SinS  = sqrt(1 - CosS.^2);
        PhiS  = 2*pi*rand(Nst, 1);
        SinDS = sind(Args.Dec0) .* CosS + cosd(Args.Dec0) .* SinS .* cos(PhiS);
        DecS  = asind(SinDS);
        RAS   = mod(Args.RA0 + atan2d(sin(PhiS) .* SinS .* cosd(Args.Dec0), CosS - sind(Args.Dec0) .* SinDS), 360);
        Lo    = Mix.UEdges(Iu);
        US    = Lo(:) + rand(Nst, 1) .* (reshape(Mix.UEdges(Iu + 1), [], 1) - Lo(:));
        RA    = [RA(NonSt); RAS];
        Dec   = [Dec(NonSt); DecS];
        U     = [NUV(NonSt) + UmNUV; US];
        Class = [ones(sum(NonSt), 1); StCls];
        Src   = [5*ones(sum(NonSt), 1); 6*ones(Nst, 1)];
        NUV   = [NUV(NonSt); NaN(Nst, 1)];
    else
        [~, UmNUV] = ultrasat.dut.sedColors(Args.SED, Args.GABminusVega);
        U   = NUV + UmNUV;
        Src = 5*ones(N, 1);
    end
    Keep = U <= Args.MaxU;
    Nk   = sum(Keep);

    Cat0 = nan(Nk, 17);
    Cat0(:,1)  = RA(Keep);
    Cat0(:,2)  = Dec(Keep);
    Cat0(:,3)  = U(Keep);
    Cat0(:,4)  = Src(Keep);
    Cat0(:,10) = NUV(Keep);
    Cat0(:,16) = 0;
    Cat0(:,17) = 0;
    Names = {'RA','Dec','U','USource','G','BP','RP','Plx','ErrPlx','NUV','e_NUV','FUV','e_FUV', ...
             'MatchDist','Nblend','SynthParent','InGap'};
    Units = {'deg','deg','mag','','mag','mag','mag','mas','mas','mag','mag','mag','mag','arcsec','','',''};
    if IsMulti
        Cat0(:,18) = Class(Keep);
        Names{18}  = 'SEDClass';
        Units{18}  = '';
    end
    Cat = array2table(Cat0, 'VariableNames', Names);
    Cat.Properties.VariableUnits = Units;

    Info = struct('N', Nk, 'Ndrawn', N, 'Nexpected', Nexp, 'Area', Area, 'UmNUV', UmNUV, 'NClass', [], ...
                  'Time', toc(T0), 'Files', {{}});
    if IsMulti
        Info.NClass = accumarray(Class(Keep), 1, [Ncls 1])';
        Say('power law 10^(%.3f NUV %+.3f), NUV %g-%g, %.0f deg^2: %d drawn (%.0f expected), %d kept as non-stellar (%s, U - NUV = %.3f); stars of mix %s: %d; U <= %.2f: %d sources (%.0f s)', ...
            Args.Slope, Args.Intercept, Args.NUVRange, Area, N, Nexp, sum(NonSt), Args.NonStellarSED, UmNUV, Args.ClassMix, ...
            Nst, Args.MaxU, Nk, Info.Time);
        for K = 1:Ncls
            Say('  %-10s %-8s %d sources', Mix.Classes{K}, SEDs{K}, Info.NClass(K));
        end
    else
        Say('power law 10^(%.3f NUV %+.3f), NUV %g-%g, %.0f deg^2: %d drawn (%.0f expected); SED %s, U - NUV = %.3f; U <= %.2f: %d sources (%.0f s)', ...
            Args.Slope, Args.Intercept, Args.NUVRange, Area, N, Nexp, Args.SED, UmNUV, Args.MaxU, Nk, Info.Time);
    end

    if ~isempty(Args.OutFile)
        if IsMulti
            HS = {'SED', 'MultiSED', 'an SED per source, by class (column SEDClass)'; ...
                  'CLASSMIX', Args.ClassMix, 'the class mix, ultrasat.dut.classMix'; ...
                  'UMNUV', UmNUV, 'U - NUV of the non-stellar sources (SEDClass 1)'; ...
                  'NNONST', int32(sum(NonSt)), 'power-law sources kept as non-stellar'; ...
                  'NSTARS', int32(Nst), 'stars drawn from the star densities'; ...
                  'USRC6', 'star_density', 'USource 6: star, U from the class star density'};
            for K = 1:numel(SEDs)
                HS(end+1,:) = {sprintf('SEDCL%02d', K), [Mix.Classes{K} ':' SEDs{K}], sprintf('SEDClass %d', K)}; %#ok<AGROW>
            end
        else
            HS = {'SED',   Args.SED, 'the SED of all sources'; ...
                  'UMNUV', UmNUV,    'U - NUV of the SED'};
        end
        H = [{'CATTYPE',  'PowerLaw',     'random uniform positions, NUV from a power law'}; HS; { ...
            'UFILTER',  'ULTRASAT r=0', 'U: AB, the ULTRASAT filter at the field center'; ...
            'MAXU',     Args.MaxU,      'U cut'; ...
            'CONE_RA',  Args.RA0,       '[deg] cone center'; ...
            'CONE_DEC', Args.Dec0,      '[deg] cone center'; ...
            'CONE_R',   Args.Radius,    '[deg] cone radius'; ...
            'LAWSLOPE', Args.Slope,     'log10 dN/dm = LAWSLOPE*NUV + LAWINTC'; ...
            'LAWINTC',  Args.Intercept, 'dN/dm per deg^2 per mag'; ...
            'LAWNUV1',  Args.NUVRange(1), '[mag] NUV range of the law, bright end'; ...
            'LAWNUV2',  Args.NUVRange(2), '[mag] NUV range of the law, faint end'; ...
            'NEXPECT',  Nexp,           'expected number of sources over the NUV range'; ...
            'NDRAWN',   int32(N),       'drawn number of sources over the NUV range'; ...
            'USRC5',    'power_law',    'USource 5: power-law source, U from NUV with SED'; ...
            'NSRC',     int32(Nk),      'number of sources'}];
        H = [H; Args.Header];
        ultrasat.dut.writeTable(Cat, Args.OutFile, H, 'SOURCES');
        Info.Files = {Args.OutFile};
        Say('written: %s', Args.OutFile);
    end
end
