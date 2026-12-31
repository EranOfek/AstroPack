function Par = readOnDemandCoaddOptions(Par, Opt, Args)
    % Read and check the options of an on-demand coadd: radius, size, stacking method, number of visits, products
    %   A bad value is an error.
    % Input  : - The request as read by pipeline.last.queryDB.readOnDemandRequest.
    %          - Its params of the coadd (the second output of
    %            readOnDemandRequest), with the optional fields:
    %            radius - Radius [arcsec] of the circle that a visit must
    %                   cover, >= 0. Default is 0.
    %            size_pix - Size of the square output image [pix], an
    %                   integer from 16 to 'MaxSize'. The image is at
    %                   least 2*radius wide. Default is 1716.
    %            stack_method - 'wrobust' | 'rproper'. Default is 'wrobust'.
    %            max_nepoch - Maximum number of visits, a positive
    %                   integer. Default is 1000.
    %            products - List of products: any of 'image', 'catalog',
    %                   'diff'. Default is 'image' and 'catalog' (the
    %                   difference image is not made yet).
    %          * ...,key,val,...
    %            'PixScale' - Pixel scale [arcsec]. Default is 1.25.
    %            'MaxSize' - Largest image [pix]. Default is 3432 (2 x 1716).
    %            'ErrorId' - Error identifier of a bad option.
    %                   Default is 'pipeline:last:coadd:readOnDemandCoaddOptions:request'.
    % Output : - The request with the fields added: Radius [arcsec],
    %            OutSize [pix], Method, MaxNepoch, Products (string array).
    % Author : Dana Kovaleva (Dec 2026)
    % Example: [Par, Opt] = pipeline.last.queryDB.readOnDemandRequest(Req, 'ExtraParams',["radius","size_pix"]);
    %          Par = pipeline.last.coadd.readOnDemandCoaddOptions(Par, Opt);

    arguments
        Par struct
        Opt struct
        Args.PixScale(1,1) double = 1.25;
        Args.MaxSize(1,1) double  = 3432;
        Args.ErrorId              = 'pipeline:last:coadd:readOnDemandCoaddOptions:request';
    end
    ErrId = Args.ErrorId;

    % radius of the circle [arcsec]
    Par.Radius = 0;
    if isfield(Opt, 'radius')
        Val = Opt.radius;
        if ~isnumeric(Val) || ~isscalar(Val) || ~isfinite(Val) || Val<0
            error(ErrId, 'params.radius must be a number >= 0 [arcsec]');
        end
        Par.Radius = double(Val);
    end

    % size of the output image: at least the diameter of the circle
    Size = 1716;
    if isfield(Opt, 'size_pix')
        Val = Opt.size_pix;
        if ~isnumeric(Val) || ~isscalar(Val) || Val~=round(Val) || Val<16 || Val>Args.MaxSize
            error(ErrId, 'params.size_pix must be an integer from 16 to %d', Args.MaxSize);
        end
        Size = double(Val);
    end
    Par.OutSize = max(Size, ceil(2.*Par.Radius./Args.PixScale));
    if Par.OutSize>Args.MaxSize
        error(ErrId, 'params.radius %g arcsec needs an image larger than %d pix', Par.Radius, Args.MaxSize);
    end

    % stacking method
    Par.Method = "wrobust";
    if isfield(Opt, 'stack_method')
        Val = Opt.stack_method;
        if ~(ischar(Val) || (isstring(Val) && isscalar(Val))) || ~ismember(string(Val), ["wrobust","rproper"])
            error(ErrId, 'params.stack_method must be ''wrobust'' or ''rproper''');
        end
        Par.Method = string(Val);
    end

    % maximum number of visits
    Par.MaxNepoch = 1000;
    if isfield(Opt, 'max_nepoch')
        Val = Opt.max_nepoch;
        if ~isnumeric(Val) || ~isscalar(Val) || Val~=round(Val) || Val<1
            error(ErrId, 'params.max_nepoch must be a positive integer');
        end
        Par.MaxNepoch = double(Val);
    end

    % products: image and catalog unless asked (the difference image is not made yet)
    Par.Products = ["image","catalog"];
    if isfield(Opt, 'products')
        Val = Opt.products;
        if ~(iscellstr(Val) || isstring(Val) || ischar(Val)) || ~all(ismember(string(Val), ["image","catalog","diff"]))
            error(ErrId, 'params.products must be a list of ''image'', ''catalog'', ''diff''');
        end
        Par.Products = unique(string(Val(:)).', 'stable');
        if ischar(Val)
            Par.Products = string(Val);
        end
    end
end
