function Cfg = config(Args)
    % The configuration of a DUT simulation set (transient detection after the All-Sky Survey): the only source of its parameters
    %   Every parameter of the set is an argument here, with the design
    %   value as its default; the drivers take their arguments from the
    %   output and set nothing themselves. The defaults are the current
    %   design; a saved set is described by its own configuration record
    %   (ultrasat.simconfig.read), not by these defaults.
    %   The output has one sub-structure per stage. The field names of a
    %   stage are the argument names of the function it is for, so it goes
    %   there as is, e.g. C = ultrasat.simconfig.toArgs(Cfg.Usim) and
    %   ultrasat.usim(..., C{:}):
    %     .Meta    - the set: Task, SED, ConfigN, Version, Field, RA0, Dec0, T0, Seed
    %     .Paths   - Root, Set, Catalog, Ref, New, Config directories
    %     .Naming  - the AstroFileName fields of the products
    %     .Catalog - the source catalog (Gaia DR3 x GALEX, gap fill)
    %     .Scene   - for ultrasat.simulateCatalogField
    %     .Ref     - for ultrasat.simulateRefSet (the reference images)
    %     .New     - the new visits with the transients
    %     .Usim    - for ultrasat.usim (all images)
    %     .Truth   - the per-image truth catalogs
    %     .Header  - the simulation keywords of the image headers
    %   Only the parameters the design fixes are set; every other argument
    %   of usim, simulateCatalogField and simulateRefSet keeps its own
    %   default, and ultrasat.simconfig.write records those defaults next
    %   to the configuration. Run-time options (Parallel, Nworkers,
    %   Verbose, ...) are not configuration: they go to the drivers.
    %   Seeds: from Seed, Catalog.Seed = 1e6*Seed + 1; Ref.Seed = 1e6*Seed
    %   + 1000 (image k of the set gets Ref.Seed + k); New.Seed = 1e6*Seed
    %   + 1e5: visit v draws its transients and star images with New.Seed + v,
    %   exposure e of it has the noise seed New.Seed + 2e5 + Nexp*(v - 1) + e,
    %   the pool offsets are drawn with New.Seed + 8e5 and star image k is
    %   rendered with New.Seed + 8e5 + k. The streams do not overlap.
    % Input  : * ...,key,val,...
    %            --- the set
    %            'SED' - the spectrum of all catalog sources: 'G2V' (default)
    %                   or 'BB20000' (a 20000 K blackbody); or 'MultiSED'
    %                   ('PowerLaw' only): the power-law sources kept as
    %                   non-stellar (GalexOnlySED) by the NUV fractions of
    %                   ClassMix, and stars drawn per class from its star
    %                   densities (see ultrasat.dut.buildPowerLawCatalog).
    %            'ConfigN' - the configuration number within the SED; a
    %                   changed configuration needs a new number. Default is 1.
    %            'VersionSuffix' - appended to the set name: DUT-<SED>-<ConfigN><VersionSuffix>,
    %                   e.g. '-ap2' for a variant of a set (with the same seeds).
    %                   Default is ''.
    %            'Field' - the field name. Default is 'N3'.
    %            'RA0', 'Dec0' - [deg] the field center. Default is 254, 64.
    %            'T0' - the time origin of the set (UTC). Default is
    %                   '2028-01-01T00:00:00'.
    %            'Seed' - the seed of the set (see above). Default is 1.
    %            'Root' - the root of all simulations; the set is in
    %                   <Root>/DUT/<Version>. Default is '/Data/dana/ULTRASAT_sim'
    %                   (the simulation root on archimedes).
    %            --- the source catalog
    %            'CatType' - 'GaiaGALEX' (default): Gaia DR3 joined with GALEX AIS
    %                   (ultrasat.dut.buildSourceCatalog); 'PowerLaw': random
    %                   uniform positions and NUV from a power law of the
    %                   counts (ultrasat.dut.buildPowerLawCatalog), the catalog
    %                   file DUT_<Field>_SourceCatPL_<SED>_v<CatVersion>.fits.
    %                   Only 'PowerLaw' adds fields to Cfg.Meta and changes
    %                   Cfg.Catalog, so the configurations of the existing
    %                   sets are unchanged.
    %            'LawSlope', 'LawIntercept' - 'PowerLaw' only: log10 dN/dm =
    %                   LawSlope*NUV + LawIntercept, dN/dm per deg^2 per mag.
    %                   Default is 0.312, -3.950 (the GALEX AIS counts of
    %                   the N3 field, NUV 15-20.5).
    %            'LawNUVRange' - 'PowerLaw' only: [mag] the NUV range of the
    %                   law. Default is [13 26].
    %            'ClassMix' - 'MultiSED' only: the non-stellar fractions and
    %                   the star densities per class, as ultrasat.dut.classMix.
    %                   Default is 'N3'.
    %            'CatRadius' - [deg] the radius of the catalog cone around the
    %                   field center. Default is 15.
    %            'MaxU' - the faintest U (AB, r = 0 filter) kept. Default is 22.5.
    %            'MatchRadius' - [arcsec] the Gaia x GALEX match radius. Default is 3.
    %            'NUVMaxErr' - the largest e_NUV for a U from NUV. Default is 0.2.
    %            'NUVMin' - the brightest NUV used (saturation). Default is 15.
    %            'GapCell' - [deg] the cell of the GALEX footprint. Default is 0.1.
    %            'GapFrac' - a cell with a GALEX density below this fraction
    %                   of the local median is a gap. Default is 0.3.
    %            'GapRefRadius' - [deg] the radius of the reference sources of
    %                   a gap. Default is 3.
    %            'GapRefMinN' - the radius grows until this many reference
    %                   sources. Default is 500.
    %            'Extinction' - false (default): no extinction.
    %            'CatVersion' - the version of the catalog file. Default is 1.
    %            'GaiaCatalog', 'GalexCatalog' - the catsHTM catalogs. Default is
    %                   'GAIADR3', 'GALEXAIS'.
    %            'GABminusVega' - G(AB) - G(Vega) of Gaia DR3, for U from G.
    %                   Default is 0.1136 (as ultrasat.simulateCatalogField).
    %            'GalexOnlySED' - the SED of the U - NUV color of the GALEX-only
    %                   sources (mostly galaxies and QSOs at high latitude), in
    %                   every set. Default is 'BB20000' (U - NUV = -0.03).
    %            'VersionImage', 'VersionTruth' - the last part of the
    %                   AstroFileName Version: <Version>-<VersionImage> for the
    %                   images (and the pipeline products made from them),
    %                   <Version>-<VersionTruth> for the truth catalogs, which
    %                   keep the Product 'Cat'. Default is 1 and 0.
    %            --- the reference images
    %            'DitherLeg' - [deg] the aimpoints, as ultrasat.tools.ditherGrid
    %                   'Leg'. Default is 2.
    %            'DitherPattern' - as ultrasat.tools.ditherGrid. Default is '2x2'.
    %            'Rolls' - [deg] the roll of each epoch; [] (default): Nepoch
    %                   log-uniform values from 1 to RollMax, the first set
    %                   to 0 (0, 3.56, 12.65, 45 for 4 epochs).
    %            'Nepoch' - Default is 4.
    %            'RollMax' - [deg] Default is 45.
    %            'RollRate' - [deg/day] the epochs are Rolls/RollRate days
    %                   after T0. Default is 1.
    %            'Nimage' - consecutive images per epoch and aimpoint. Default is 3.
    %            'ExpTime' - [s] one image (one exposure). Default is 300.
    %            'Tiles' - the reference tiles. Default is 'ABCD'.
    %            'PointingJitter' - [arcsec] rms per axis, of the reference
    %                   images and of the star images of the new visits.
    %                   Default is 1.
    %            --- the new visits
    %            'NewTile' - Default is 'B'.
    %            'NewRoll' - [deg] Default is 5.
    %            'Nvisit' - the number of new visits. Default is 4000.
    %            'Nexp' - exposures per visit: the same transients, each
    %                   exposure with its own noise and pointing. Default is 3.
    %            'Ntransient' - transients per visit. Default is 10.
    %            'MagGrid' - the transient magnitudes (U, AB), one transient
    %                   each, repeated in this order if Ntransient is larger.
    %                   Default is [18 19 20 20.5 21 21.5 21.75 22 22.5 23].
    %            'RadiusRange' - [deg] the transient radii, from the tile's
    %                   inner corner, drawn uniformly. Default is [0.3 10].
    %            'ExcludeRadius' - [arcsec] no transient within this of a source
    %                   of the ExcludeSED catalogs or of another transient of
    %                   the visit. Default is 10.
    %            'ExcludeSED' - the SEDs whose source catalogs (in the
    %                   catalog directory of the set, built if missing) give the
    %                   sources to avoid: the union of both keeps the transients
    %                   of the G2V and BB20000 sets the same. Default is
    %                   {'G2V', 'BB20000'}.
    %            'EdgeMargin' - [pix] the transients are at least this far
    %                   inside the tile at the nominal pointing. Default is 3.
    %            'Npool' - jittered star images of the new tile, each with its
    %                   own pointing offset (PointingJitter); the exposures of a
    %                   visit use Nexp different ones. Default is 10.
    %            'StarTruth' - 'pool' (default): the truth catalog of a new
    %                   exposure has its transients only, and its header
    %                   (STARCAT) names the star truth catalog of its star
    %                   image (ultrasat.dut.readTruth joins them); 'image': all
    %                   sources in every truth catalog.
    %            'KeepRaw' - keep the ADU images of the new exposures. Default
    %                   is false (they are deleted after each exposure).
    %            'TransientTeff' - [K] the blackbody of the transients.
    %                   Default is 20000.
    %            'NewStartDay' - [day] the first new visit after T0. Default is 90.
    %            'BoresightTol' - [arcsec] the new-visit boresight (New.RA0,
    %                   New.Dec0) is solved once, so that the center of
    %                   NewTile at NewRoll falls on the field center within
    %                   this. Default is 0.01.
    %            --- usim, truth, header
    %            'Jitter' - usim Jitter. Default is true.
    %            'JitterPar' - usim JitterPar. Default is [2 2 10].
    %            'PSFCenter' - usim PSFCenter: 'none', 'centroid' or 'core'.
    %                   Default is 'none', the DUT sets made so far (issue #1477).
    %            'Vignetting' - usim Vignetting. Default is 'ELOP'.
    %            'Zodi' - [e-/pix/s] usim Zodi, uniform. Default is 0.09.
    %            'AddCRStreaks' - usim AddCRStreaks. Default is false.
    %            'UsimArgs' - cell of further key,val for usim, added to
    %                   Cfg.Usim (and so to the record). Default is {}.
    %            'SceneArgs' - the same for ultrasat.simulateCatalogField,
    %                   added to Cfg.Scene. Default is {}.
    %            'SNLimit' - the above-the-limit flag of the truth catalogs:
    %                   predicted S/N >= SNLimit. Default is 5.
    %            'SimKeys' - write the simulation keywords in the image
    %                   headers. Default is true.
    % Output : - Cfg: the configuration (see above).
    % Author : D. Kovaleva (Oct 2026)
    % Example: Cfg = ultrasat.dut.config('ConfigN', 3);                    % DUT-G2V-3
    %          Cfg = ultrasat.dut.config('SED', 'BB20000', 'ConfigN', 2);  % DUT-BB20000-2
    %          Cfg = ultrasat.dut.config('CatType', 'PowerLaw', 'ConfigN', 4, 'DitherLeg', 4, 'VersionSuffix', '-ap2');  % DUT-G2V-4-ap2
    %          Cfg = ultrasat.dut.config('SED', 'MultiSED', 'CatType', 'PowerLaw', 'ConfigN', 1);  % DUT-MultiSED-1
    %          Cfg = ultrasat.simconfig.read(File);                        % a saved set
    %          C   = ultrasat.simconfig.toArgs(Cfg.Usim);

    arguments
        % the set
        Args.SED (1,:) char {mustBeMember(Args.SED, {'G2V', 'BB20000', 'MultiSED'})} = 'G2V'
        Args.ConfigN (1,1) double {mustBePositive, mustBeInteger} = 1
        Args.VersionSuffix (1,:) char = ''
        Args.Field (1,:) char = 'N3'
        Args.RA0 (1,1) double = 254
        Args.Dec0 (1,1) double = 64
        Args.T0 (1,:) char = '2028-01-01T00:00:00'
        Args.Seed (1,1) double {mustBeNonnegative, mustBeInteger} = 1
        Args.Root (1,:) char = '/Data/dana/ULTRASAT_sim'
        % the source catalog
        Args.CatType (1,:) char {mustBeMember(Args.CatType, {'GaiaGALEX', 'PowerLaw'})} = 'GaiaGALEX'
        Args.LawSlope (1,1) double {mustBePositive} = 0.312
        Args.LawIntercept (1,1) double = -3.950
        Args.LawNUVRange (1,2) double = [13 26]
        Args.ClassMix (1,:) char = 'N3'
        Args.CatRadius (1,1) double = 15
        Args.MaxU (1,1) double = 22.5
        Args.MatchRadius (1,1) double = 3
        Args.NUVMaxErr (1,1) double = 0.2
        Args.NUVMin (1,1) double = 15
        Args.GapCell (1,1) double = 0.1
        Args.GapFrac (1,1) double = 0.3
        Args.GapRefRadius (1,1) double = 3
        Args.GapRefMinN (1,1) double = 500
        Args.Extinction (1,1) logical = false
        Args.CatVersion (1,1) double {mustBePositive, mustBeInteger} = 1
        Args.GaiaCatalog (1,:) char = 'GAIADR3'
        Args.GalexCatalog (1,:) char = 'GALEXAIS'
        Args.GABminusVega (1,1) double = 0.1136
        Args.GalexOnlySED (1,:) char = 'BB20000'
        Args.VersionImage (1,1) double {mustBeNonnegative, mustBeInteger} = 1
        Args.VersionTruth (1,1) double {mustBeNonnegative, mustBeInteger} = 0
        % the reference images
        Args.DitherLeg (1,1) double = 2
        Args.DitherPattern (1,:) char = '2x2'
        Args.Rolls double = []
        Args.Nepoch (1,1) double {mustBePositive, mustBeInteger} = 4
        Args.RollMax (1,1) double = 45
        Args.RollRate (1,1) double {mustBePositive} = 1
        Args.Nimage (1,1) double {mustBePositive, mustBeInteger} = 3
        Args.ExpTime (1,1) double {mustBePositive} = 300
        Args.Tiles (1,:) char = 'ABCD'
        Args.PointingJitter double = 1
        % the new visits
        Args.NewTile (1,1) char = 'B'
        Args.NewRoll (1,1) double = 5
        Args.Nvisit (1,1) double {mustBePositive, mustBeInteger} = 4000
        Args.Nexp (1,1) double {mustBePositive, mustBeInteger} = 3
        Args.Ntransient (1,1) double {mustBePositive, mustBeInteger} = 10
        Args.MagGrid (1,:) double = [18 19 20 20.5 21 21.5 21.75 22 22.5 23]
        Args.RadiusRange (1,2) double = [0.3 10]
        Args.ExcludeRadius (1,1) double {mustBeNonnegative} = 10
        Args.ExcludeSED cell = {'G2V', 'BB20000'}
        Args.EdgeMargin (1,1) double {mustBeNonnegative} = 3
        Args.Npool (1,1) double {mustBePositive, mustBeInteger} = 10
        Args.StarTruth (1,:) char {mustBeMember(Args.StarTruth, {'pool', 'image'})} = 'pool'
        Args.KeepRaw (1,1) logical = false
        Args.TransientTeff (1,1) double = 20000
        Args.NewStartDay (1,1) double = 90
        Args.BoresightTol (1,1) double {mustBePositive} = 0.01
        % usim, truth, header
        Args.Jitter (1,1) logical = true
        Args.JitterPar (1,3) double = [2 2 10]
        Args.PSFCenter {mustBeMember(Args.PSFCenter, {'none', 'centroid', 'core'})} = 'none'
        Args.Vignetting (1,:) char = 'ELOP'
        Args.Zodi (1,1) double = 0.09
        Args.AddCRStreaks (1,1) logical = false
        Args.UsimArgs cell = {}
        Args.SceneArgs cell = {}
        Args.SNLimit (1,1) double = 5
        Args.SimKeys (1,1) logical = true
    end

    Fmt     = 'yyyy-MM-dd''T''HH:mm:ss';
    T0      = datetime(Args.T0, 'InputFormat', Fmt);
    Version = sprintf('DUT-%s-%d%s', Args.SED, Args.ConfigN, Args.VersionSuffix);
    Base    = 1e6 * Args.Seed;

    % the set
    Cfg.Meta = struct('Task', 'DUT', 'SED', Args.SED, 'ConfigN', Args.ConfigN, 'Version', Version, ...
                      'Field', Args.Field, 'RA0', Args.RA0, 'Dec0', Args.Dec0, 'T0', Args.T0, 'Seed', Args.Seed);
    IsPL = strcmp(Args.CatType, 'PowerLaw');
    if strcmp(Args.SED, 'MultiSED') && ~IsPL
        error('dut:config:MultiSED', 'SED ''MultiSED'' needs CatType ''PowerLaw''');
    end
    if IsPL
        Cfg.Meta.CatType = Args.CatType;
    end
    CatFileFun = @(S) sprintf('DUT_%s_SourceCat%s_%s_v%d.fits', Args.Field, repmat('PL', 1, IsPL), S, Args.CatVersion);

    % directories
    Root = Args.Root;
    Set  = fullfile(Root, 'DUT', Version);
    Cfg.Paths = struct('Root', Root, 'Set', Set, 'Catalog', fullfile(Set, 'catalog'), ...
                       'Ref', fullfile(Set, 'ref'), 'New', fullfile(Set, 'new'), 'Config', fullfile(Set, 'config'));

    % the reference aimpoints, with the pattern simulateRefSet uses
    Grid0 = table(Args.RA0, Args.Dec0, 1, 'VariableNames', {'RA', 'Dec', 'id'});
    Grid  = ultrasat.tools.ditherGrid(Grid0, 'Leg', Args.DitherLeg, 'Pattern', Args.DitherPattern);
    Pnt   = [Grid.RA(:) Grid.Dec(:)];
    Np    = size(Pnt, 1);

    % names: AstroFileName fields (FieldID N3.1.. per aimpoint, N3.0 the new visits)
    Cfg.Naming = struct('ProjName', "USAT", 'Filter', "UMAG", ...
                        'FieldIDRef', string(Args.Field) + "." + string(1:Np), ...
                        'FieldIDNew', string(Args.Field) + ".0", ...
                        'CropID', 0, 'Type', "sci", 'LevelRef', "ref", 'LevelNew', "proc", ...
                        'ProductImage', "Image", 'ProductTruth', "Cat", ...
                        'Version', string(Version) + "-" + Args.VersionImage, ...
                        'VersionTruth', string(Version) + "-" + Args.VersionTruth, 'FileType', "fits", ...
                        'SourceCatFile', CatFileFun(Args.SED));

    % the source catalog
    Cfg.Catalog = struct('RA0', Args.RA0, 'Dec0', Args.Dec0, 'Radius', Args.CatRadius, 'MaxU', Args.MaxU, ...
                         'SED', Args.SED, 'MatchRadius', Args.MatchRadius, 'NUVMaxErr', Args.NUVMaxErr, ...
                         'NUVMin', Args.NUVMin, 'GapCell', Args.GapCell, 'GapFrac', Args.GapFrac, ...
                         'GapRefRadius', Args.GapRefRadius, 'GapRefMinN', Args.GapRefMinN, ...
                         'Extinction', Args.Extinction, 'GaiaCatalog', Args.GaiaCatalog, ...
                         'GalexCatalog', Args.GalexCatalog, 'GABminusVega', Args.GABminusVega, ...
                         'GalexOnlySED', Args.GalexOnlySED, 'Seed', Base + 1, ...
                         'OutFile', fullfile(Cfg.Paths.Catalog, Cfg.Naming.SourceCatFile));

    if IsPL
        Cfg.Catalog = struct('CatType', Args.CatType, 'RA0', Args.RA0, 'Dec0', Args.Dec0, 'Radius', Args.CatRadius, ...
                             'MaxU', Args.MaxU, 'SED', Args.SED, 'Slope', Args.LawSlope, 'Intercept', Args.LawIntercept, ...
                             'NUVRange', Args.LawNUVRange, 'GABminusVega', Args.GABminusVega, 'Seed', Base + 1, ...
                             'OutFile', Cfg.Catalog.OutFile);
        if strcmp(Args.SED, 'MultiSED')
            Cfg.Catalog.ClassMix      = Args.ClassMix;
            Cfg.Catalog.NonStellarSED = Args.GalexOnlySED;
        end
    end

    % the scene: no extinction, the catalog's own U cut
    Cfg.Scene = struct('Ebv', 0, 'MaxU', Args.MaxU);
    if Args.Extinction
        Cfg.Scene = rmfield(Cfg.Scene, 'Ebv');   % the simulateCatalogField map
    end
    Cfg.Scene = addArgs(Cfg.Scene, Args.SceneArgs, 'ultrasat.simulateCatalogField');

    % the references: epochs = rolls, each aimpoint after the previous one
    Rolls = Args.Rolls;
    if isempty(Rolls)
        Rolls = logspace(0, log10(Args.RollMax), Args.Nepoch);
        Rolls(1) = 0;
    end
    Rolls = Rolls(:)';
    Nr    = numel(Rolls);
    [Ie, Ip] = ndgrid(1:Nr, 1:Np);     % visit v = (Ip - 1)*Nr + Ie, as in simulateRefSet
    Start = T0 + days(Rolls(Ie(:)) ./ Args.RollRate)' + seconds((Ip(:) - 1) .* Args.Nimage .* Args.ExpTime);
    Cfg.Ref = struct('RA0', Args.RA0, 'Dec0', Args.Dec0, 'Pointings', Pnt, 'Rolls', Rolls, 'RollJitter', 0, ...
                     'PointingJitter', Args.PointingJitter, 'Tiles', Args.Tiles, 'Nimage', Args.Nimage, ...
                     'Exposure', [1 Args.ExpTime], 'DateObs', string(dateshift(Start, 'start', 'second', 'nearest'), Fmt)', ...
                     'ImageInterval', Args.ExpTime, 'OutDir', Cfg.Paths.Ref, 'Seed', Base + 1000);

    % the new visits: Nexp exposures per visit, each on a star image of the pool
    if Args.Npool < Args.Nexp
        error('dut:config:Npool', 'Npool (%d) must be at least Nexp (%d)', Args.Npool, Args.Nexp);
    end
    VisitT = T0 + days(Args.NewStartDay) + seconds(Args.Nexp .* Args.ExpTime .* (0:Args.Nvisit-1));
    [BRA, BDec, Off] = boresight(Args.RA0, Args.Dec0, Args.NewTile, Args.NewRoll, Args.BoresightTol);
    NewSeed = Base + 1e5;
    Pool = jitterPool(BRA, BDec, Args.Npool, Args.PointingJitter, NewSeed + 8e5);
    ExclFiles = cellfun(@(S) fullfile(Cfg.Paths.Catalog, CatFileFun(S)), ...
                        Args.ExcludeSED, 'UniformOutput', false);
    Cfg.New = struct('RA0', BRA, 'Dec0', BDec, 'Tile', Args.NewTile, 'Roll', Args.NewRoll, ...
                     'TileCenter', [Args.RA0 Args.Dec0], 'TileCenterOffset', Off, ...
                     'Nvisit', Args.Nvisit, 'Nexp', Args.Nexp, 'Ntransient', Args.Ntransient, 'MagGrid', Args.MagGrid, ...
                     'RadiusRange', Args.RadiusRange, 'ExcludeRadius', Args.ExcludeRadius, ...
                     'ExcludeSED', {Args.ExcludeSED}, 'ExcludeCatalogs', {ExclFiles}, 'EdgeMargin', Args.EdgeMargin, ...
                     'TransientTeff', Args.TransientTeff, 'Exposure', [1 Args.ExpTime], 'DateObs', string(VisitT, Fmt), ...
                     'PointingJitter', Args.PointingJitter, 'Pool', Pool, 'StarTruth', Args.StarTruth, ...
                     'KeepRaw', Args.KeepRaw, 'OutDir', Cfg.Paths.New, 'Seed', NewSeed);

    % usim: the values the design fixes; the rest are usim's defaults
    Cfg.Usim = struct('Jitter', Args.Jitter, 'JitterPar', Args.JitterPar, 'Vignetting', Args.Vignetting, ...
                      'Zodi', Args.Zodi, 'AddCRStreaks', Args.AddCRStreaks, 'NoisePoisson', true, ...
                      'PSFCenter', Args.PSFCenter);
    Cfg.Usim = addArgs(Cfg.Usim, Args.UsimArgs, 'ultrasat.usim');

    Cfg.Truth  = struct('SNLimit', Args.SNLimit);
    Cfg.Header = struct('SimKeys', Args.SimKeys);
end

function S = addArgs(S, C, FunName)
    % add key,val to a stage, checking the keys against the arguments of its function
    if mod(numel(C), 2) ~= 0
        error('dut:config:Args', 'The further arguments of %s must be key,val pairs', FunName);
    end
    Keys = C(1:2:end);
    if ~isempty(Keys) && (exist('metafunction', 'builtin') ~= 0 || exist('metafunction', 'file') ~= 0)
        Known = fieldnames(ultrasat.simconfig.funDefaults(FunName));
        Bad   = setdiff(Keys, Known);
        if ~isempty(Bad)
            error('dut:config:UnknownArg', '%s has no argument %s', FunName, strjoin(Bad, ', '));
        end
    end
    for I = 1:numel(Keys)
        S.(Keys{I}) = C{2*I};
    end
end

function P = jitterPool(RA0, Dec0, Npool, Jitter, Seed)
    % the pointings of the star images of the new visits: the boresight with an offset each, as simulateRefSet
    RngSaved   = rng;
    rng(Seed);
    RngRestore = onCleanup(@() rng(RngSaved)); %#ok<NASGU>
    Sig  = Jitter([1 end]);
    D    = randn(Npool, 2) .* Sig;           % [arcsec] dRA (on the sky), dDec
    P    = struct('dRA', D(:,1), 'dDec', D(:,2), 'RA0', mod(RA0 + D(:,1) ./ 3600 ./ cosd(Dec0), 360), ...
                  'Dec0', Dec0 + D(:,2) ./ 3600, 'Seed', Seed + (1:Npool)');
end

function [RA, Dec, Off] = boresight(RAc, Decc, Tile, Roll, Tol)
    % the boresight that puts the center of Tile at (RAc, Decc) at the roll Roll
    %   Fixed-point iteration: the boresight is moved by the offset of the
    %   tile center from the target, with the tile geometry of usim
    %   (ultrasat.simulateCatalogField 'GeometryOnly').
    RA   = RAc;
    Dec  = Decc;
    It   = 0;
    Move = true;
    while Move
        [~, ~, G] = ultrasat.simulateCatalogField('RA0', RA, 'Dec0', Dec, 'Tile', Tile, 'PlaneRotation', Roll, ...
                                                  'GeometryOnly', true, 'Verbose', false);
        [CRA, CDec] = G.WCS.xy2sky((G.NX + 1)/2, (G.NY + 1)/2);
        [D, PA]     = celestial.coo.sphere_dist(CRA, CDec, RAc, Decc, 'deg');
        Off         = rad2deg(D) * 3600;     % [arcsec] of the current boresight
        It          = It + 1;
        Move        = Off > Tol && It < 20;
        if Move
            [Dec, RA] = reckon(Dec, RA, rad2deg(D), rad2deg(PA));
            RA        = mod(RA, 360);
        end
    end
    if Off > Tol
        error('dut:config:Boresight', 'The new-visit boresight did not converge: the tile center is %.3g arcsec off', Off);
    end
end
