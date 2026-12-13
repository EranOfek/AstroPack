function [AD, Info] = injectSources(AD, InjCat, Args)
    % Inject artificial point sources into the New image of each (New, Ref) pair.
    %   The sources of InjCat (from imProc.sub.makeInjectionList) are
    %   added to the New image of their pair: the New PSF, normalized to
    %   unit sum, shifted to the sub-pixel position and scaled by the flux
    %   (imUtil.art.createSourceCube, imUtil.art.addSources). With
    %   'AddNoise', the photon noise of each source is added to the image
    %   and its variance to the New Var image; by default the sources are
    %   noiseless.
    %   To be called after the registration (imProc.sub.registerPairs)
    %   and before the subtraction (imProc.sub.subtractPairs). The New
    %   of each pair is changed in place; with 'CreateNewObj', the pairs
    %   and their New and Ref images are copied first, so the input pairs
    %   are not changed (to search the same pairs with and without the
    %   injected sources). The FFT of the New kept by an AstroZOGY pair is
    %   cleared, so the sources may also be injected into pairs that were
    %   already subtracted.
    % Input  : - An AstroDiff (e.g., AstroZOGY) object array.
    %          - InjCat: a table with the columns iAD, X, Y and Flux (see
    %            imProc.sub.makeInjectionList).
    %          * ...,key,val,...
    %            'CreateNewObj' - Copy the pairs and their images before
    %                   injecting. Default is false.
    %            'AddNoise' - Add the photon noise of the sources.
    %                   Default is false.
    %            'Gain' - With 'AddNoise', the gain [e/unit] of the New
    %                   image: a number, or a header keyword.
    %                   Default is 'GAIN'.
    %            'Seed' - With 'AddNoise', the random number seed (a local
    %                   stream is used). If empty, shuffled. Default is [].
    %            'RecenterMethod' - The sub-pixel shift method of
    %                   imUtil.art.createSourceCube. Default is 'lanczos'.
    % Output : - The AstroDiff object array (copied if 'CreateNewObj').
    %          - Info: a structure of arrays, one element per pair:
    %            .NInjected - Number of sources injected.
    %            .FluxInjected - Total flux injected [New image units].
    % Author : Dana Kovaleva (Dec 2026)
    % Example: InjCat = imProc.sub.makeInjectionList(AD, PairInfo);
    %          AD = imProc.sub.injectSources(AD, InjCat);
    %          % keep the input pairs, inject into copies
    %          ADinj = imProc.sub.injectSources(AD, InjCat, 'CreateNewObj',true);

    arguments
        AD
        InjCat table
        Args.CreateNewObj logical      = false;
        Args.AddNoise logical          = false;
        Args.Gain                      = 'GAIN';
        Args.Seed                      = [];
        Args.RecenterMethod            = 'lanczos';
    end

    Nad = numel(AD);
    if Args.CreateNewObj
        AD = AD.copy;
        for Iad=1:1:Nad
            % the copy of an AstroDiff shares its New and Ref objects
            AD(Iad).New = AD(Iad).New.copy;
            AD(Iad).Ref = AD(Iad).Ref.copy;
        end
    end
    if Args.AddNoise
        if isempty(Args.Seed)
            Stream = RandStream('mt19937ar', 'Seed','shuffle');
        else
            Stream = RandStream('mt19937ar', 'Seed',Args.Seed);
        end
    end

    Info.NInjected    = zeros(Nad,1);
    Info.FluxInjected = zeros(Nad,1);
    for Iad=1:1:Nad
        Is = find(InjCat.iAD==Iad);
        if ~isempty(Is)
            New = AD(Iad).New;
            P = New.PSFData.getPSF;
            P = P ./ sum(P, 'all');
            % imUtil.art.addSources takes the first column as the row (Y)
            [Cube, XY] = imUtil.art.createSourceCube(P, [InjCat.Y(Is) InjCat.X(Is)], InjCat.Flux(Is), ...
                                                     'Recenter',true, 'RecenterMethod',Args.RecenterMethod);
            if Args.AddNoise
                if isnumeric(Args.Gain)
                    Gain = Args.Gain;
                else
                    Gain = New.HeaderData.getVal(Args.Gain);
                end
                % the source variance [image units^2] = counts / gain
                CubeVar = max(Cube, 0) ./ Gain;
                Cube = Cube + sqrt(CubeVar) .* randn(Stream, size(Cube), 'like', Cube);
                if ~isempty(New.Var)
                    New.Var = imUtil.art.addSources(New.Var, CubeVar, XY);
                end
            end
            Image = imUtil.art.addSources(New.Image, Cube, XY);
            New.Image = cast(Image, 'like', New.Image);
            % AstroZOGY keeps the FFT of the New once computed: clear it, so a
            % pair that was already subtracted is subtracted with the sources
            if isprop(AD(Iad), 'N_hat')
                AD(Iad).N_hat = [];
            end
            Info.NInjected(Iad)    = numel(Is);
            Info.FluxInjected(Iad) = sum(InjCat.Flux(Is));
        end
    end
end
