function Lib = picklesLibraryFnu(Lambda, Args)
    % Pickles stellar templates as F_nu on a wavelength grid, optionally reddened
    %   Reads the Pickles (1998) library (Installer data 'PicklesStellarSpec'),
    %   converts F_lambda to F_nu (proportional to F_lambda*lambda^2; the
    %   absolute scale is arbitrary) and resamples onto Lambda. Outside the
    %   library range (1150-25000 A) the flux is NaN. Loaded files are cached.
    % Input  : - Lambda - wavelength grid [Angstrom]. Default is (1150:5:25000)'.
    %          * ...,key,val,...
    %            'Names'   - Template names (string/cellstr), e.g. ["g2v","k0iii"],
    %                        with or without the 'uk' prefix. Default is [] =
    %                        every file matching 'Select'.
    %            'Select'  - Regular expression on the file name used when
    %                        Names is empty. Default '^uk[obafgkm]\d' = the
    %                        solar-abundance templates (no metal-rich 'r' or
    %                        metal-weak 'w' ones).
    %            'LumClass'- Keep only these luminosity classes when Names is
    %                        empty, e.g. {'v','iii'}. Default {} = all.
    %            'Ebv'     - E(B-V) values. Each template is returned once per
    %                        value (template-major order). A vector the same
    %                        length as Names applies one value per name
    %                        instead when 'EbvPerName' is true. Default is 0.
    %            'EbvPerName' - see 'Ebv'. Default is false.
    %            'Rv'      - R_V. Default is 3.08.
    %            'ExtModel'- 'CCM89' (default) or 'F99' (astro.extinction.extinction).
    %            'Dir'     - Library directory. Default is [] (Installer).
    % Output : - Lib structure:
    %            .Name  - [1 x N] string, template name without 'uk'.
    %            .Ebv   - [1 x N] E(B-V) applied.
    %            .Fnu   - [N_lambda x N] F_nu (arbitrary scale), NaN outside
    %                     the library range.
    %            .Lambda- [N_lambda x 1].
    % Author : D. Kovaleva (Dec 2026)
    % Example: Lib = imUtil.calib.picklesLibraryFnu();
    %          Lib = imUtil.calib.picklesLibraryFnu((3000:5:11000)', 'LumClass', {'v'}, 'Ebv', [0 0.2]);
    %          Lib = imUtil.calib.picklesLibraryFnu([], 'Names', ["g2v","k0iii"]);

    arguments
        Lambda                    = (1150:5:25000)'
        Args.Names                = []
        Args.Select (1,:) char    = '^uk[obafgkm]\d'
        Args.LumClass             = {}
        Args.Ebv                  = 0
        Args.EbvPerName logical   = false
        Args.Rv                   = 3.08
        Args.ExtModel (1,:) char  = 'CCM89'
        Args.Dir                  = []
    end
    persistent Cache

    if isempty(Lambda)
        Lambda = (1150:5:25000)';
    end
    Lambda = Lambda(:);

    if isempty(Args.Dir)
        I = Installer;
        Args.Dir = I.getDataDir('PicklesStellarSpec');
    end
    Dir = char(Args.Dir);

    % ---- which templates ---------------------------------------------
    if isempty(Args.Names)
        Files = dir(fullfile(Dir, 'uk*.mat'));
        Files = {Files.name};
        Files = Files(~cellfun(@isempty, regexp(Files, Args.Select, 'once')));
        Names = string(regexprep(Files, '^uk|\.mat$', ''));
        if ~isempty(Args.LumClass)
            Lum  = string(regexp(cellstr(Names), '(iv|v|iii|ii|i)$', 'match', 'once'));
            Names = Names(ismember(Lum, lower(string(Args.LumClass))));
        end
    else
        Names = regexprep(string(Args.Names(:)).', '^uk', '');
    end
    if isempty(Names)
        error('imUtil:calib:picklesLibraryFnu:NoTemplates', ...
              'No Pickles template selected in %s.', Dir);
    end

    % ---- load (cached) and resample ----------------------------------
    if isempty(Cache) || ~strcmp(Cache.Dir, Dir)
        Cache = struct('Dir', Dir, 'Map', containers.Map());
    end
    [Un, ~, J] = unique(Names);
    FnuUn = NaN(numel(Lambda), numel(Un));
    for Iu = 1:numel(Un)
        Key = char(Un(Iu));
        if ~isKey(Cache.Map, Key)
            File = fullfile(Dir, "uk" + Un(Iu) + ".mat");
            if ~isfile(File)
                error('imUtil:calib:picklesLibraryFnu:Missing', 'Pickles template %s not found.', File);
            end
            Cache.Map(Key) = io.files.load2(char(File));
        end
        M  = Cache.Map(Key);
        Fn = M(:,2) .* M(:,1).^2;                       % F_nu up to a constant
        FnuUn(:, Iu) = interp1(M(:,1), Fn, Lambda, 'linear', NaN);
    end

    % ---- reddening ---------------------------------------------------
    Ebv = Args.Ebv(:).';
    if Args.EbvPerName
        if numel(Ebv) ~= numel(Names)
            error('imUtil:calib:picklesLibraryFnu:EbvSize', 'EbvPerName needs one Ebv per name.');
        end
        NameOut = Names;
        EbvOut  = Ebv;
        Fnu     = FnuUn(:, J);
    else
        Nebv    = numel(Ebv);
        NameOut = repelem(Names, Nebv);
        EbvOut  = repmat(Ebv, 1, numel(Names));
        Fnu     = repelem(FnuUn(:, J), 1, Nebv);
    end
    if any(EbvOut ~= 0)
        LumUm = Lambda ./ 1e4;
        Valid = LumUm >= 1/10 & LumUm <= 1/0.3;      % CCM89 domain (0.3-10 um^-1)
        A1    = NaN(size(Lambda));
        A1(Valid) = astro.extinction.extinction(1, LumUm(Valid), [], Args.Rv, 'Model', Args.ExtModel);
        Fac = 10.^(-0.4 .* A1 .* EbvOut);        % NaN outside the law's domain
        Fac(:, EbvOut == 0) = 1;
        Fnu = Fnu .* Fac;
    end

    Lib = struct('Name', NameOut, 'Ebv', EbvOut, 'Fnu', Fnu, 'Lambda', Lambda);
end
