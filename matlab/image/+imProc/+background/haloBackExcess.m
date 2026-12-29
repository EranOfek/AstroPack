function Excess = haloBackExcess(Image, Halo, Args)
    % Find how much of the light of bright-star halos is already included in a background map
    %   A background map measured from an image follows the smooth light of the
    %   halos of bright stars. If a model of the halos is then added to the
    %   map, this light is counted twice, and the map is too high over the whole
    %   image (issue #1578). This function measures the background of the image
    %   with and without the model and returns the difference, so that
    %       Back + Halo - Excess
    %   contains the halos once: near a star from the model, and far from it
    %   from the map.
    %   See imProc.background.haloBack for the background that is subtracted
    %   from the input images of a coadd (issue #1513).
    % Input  : - An image (a 2-D matrix). NaN pixels are allowed.
    %          - The model of the halos, a matrix of the same size.
    %          * ...,key,val,...
    %            'backVarArgs' - Arguments of imProc.background.backVar. Use the
    %                   ones with which the background map was measured.
    %                   Default is {'Method','backBertinLowerRMS', 'MethodArgs',{}}.
    % Output : - A matrix of class single with the size of the image: the
    %            background of the image minus the background of the image
    %            without the halos.
    % Author : Dana Kovaleva (Dec 2026)
    % Example: Excess = imProc.background.haloBackExcess(AI.Image, Halo);
    %          AI.Back = AI.Back + Halo - Excess;

    arguments
        Image
        Halo
        Args.backVarArgs cell  = {'Method','backBertinLowerRMS', 'MethodArgs',{}};
    end

    if ~isequal(size(Image), size(Halo))
        error('imProc:background:haloBackExcess:size', 'The image and the halo model must have the same size');
    end

    % the background with and without the halos, measured in the same way
    AI = AstroImage({Image, Image - Halo});
    AI = imProc.background.backVar(AI, Args.backVarArgs{:}, 'ReCalc',true, 'AddHeaderInfo',false);

    Excess = single(AI(1).BackData.Data - AI(2).BackData.Data);
end
