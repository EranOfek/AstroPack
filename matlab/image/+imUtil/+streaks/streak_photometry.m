function [phot,extsegs,curve,stripeindices]=...
            streak_photometry(im,segs,offlength,offside,Args)
% given an image and a set of candidate streak segments, select for each one
% all image pixels lying on a stripe offside broad and extended offlength beyond seg
% extremes. With the values of those pixels, compute:
%  - the presumed extended extremes of the line. The streak is extended
%     longitudinally as long as enough (define enough) pixels above a
%     brightness threshold (define threshold) are found. Not yet
%     implemented.
%  - the estimate of the photometric intensity of the streak per length
%     unit
%  - the least squares best fitting parabola
%
% Inputs:
%    im: a [background subtracted, std divided, PSF filtered] image
%    segs: [x1; y1; x2; y2] segments (pixel coordinates)
%    offlength: number of pixels to extend the search, along the direction
%               of seg. Default 3, up to Inf (the extended segment is
%               clipped at the image box)
%    offside: number of the lateral pixels of the search region. Default 3.
% Key-Value pairs
%    'sigmaclip': control parameter to discard outlier intensities, whose meaning
%               depends on the method used:
%               -for 'clipping'='sigma'
%                   upper threshold of pixel intensity to consider for
%                   aperture photometry and curve fit, in units of std of the
%                   intensity over the search strip. Used to ignore bright 
%                   sources within the strip. Default 5.
%               -for 'clipping'='quantile'
%                   pixels whose intensity is above the given quantile are
%                   discarded. Default 0.98, must be between 0 and 1.
%               -for 'clipping'='gaussianfit'
%                   the intensity values of individual slices of the search
%                   strip are fitted to a gaussian function. The whole
%                   slice is discarded if R^2 of the fit is < sigmaclip
%                   (default 0.7, must be <1)
%    'clipping': the source clipping method used: 'sigma','quantile' or
%              'gaussianfit' (default, slower)
%    'slice_width': width of the anlalysis slice in pixels. default 10.
%    'linephot': whether to return also the photometry of each streak
%                slice. Setting it to true slows down also
%                clipping={sigma,quantile}. Default false.
%    'UseMex': use the mex version of sliceGaussianProfile, which is
%              considerably faster. Note: the fitting algorithm in the
%              mex version is different and can return slightly different
%              results
%    'ClipTransversePSF': use only the clipped pixels to build the
%                         transverse PSF. Returns a cleaner PSF,
%                         but may return nothing if all streak pixels
%                         are tagged as bad, and excluded. The default
%                         is false, to return an useful answer in anomalous
%                         cases.
%     'medianclip': for 'clipping'='gaussianfit', results from slices
%              which give an amplitude 'MedianClip' times the median of
%              the slice data or above, are considered unacceptable.
%              (default is 2, must be >0)
%
%  Outputs:
%    - phot: esimated intensity/unit length of each streak
%    - extseg: [x1e; y1e; x2e; y2e]
%    - curve: structure containing:
%            * coefficients {a,b,c} of the parabolic fits
%              to the offset w.r.t. the base segment, h(t) = a*t^2 + b*t + c
%              where {x,y} = {x1, y1} for t=0 and {x,y} = {x2, y2} for t=1
%             For 'clipping'='gaussianfit', this fit is computed using
%              the sagittal locations on each slice; for other choices
%              of 'clipping', using all values of the 'acceptable' pixels.
%             For reference, the offsets at extremes are:
%                   [curve(i).parfit(3), sum(curve(i).parfit)]
%               and the max offset is:
%                  -curve(i).parfit(2)^2/(4*curve(i).parfit(1)) + curve(i).parfit(3)
%            * coordinates of the fitted parabolic arc (one point per
%              slice), or of the acceptable local slice maxima, for 'gaussianfit'
%            * photometric value in the slice (for clipping='gaussianfit',
%              or for other methods if linephot=true)
%            * standard deviation of the gaussian fitted to the transverse
%              intensity of the slice (for 'gaussianfit')
%            * mean sagittal displacement of the slice (for 'gaussianfit')
%            * a logical array flagging if the fit is considered acceptable
%            * and empirical transverse PSF of the streak (built using the
%              median intensity value in pixel-wide bins)
%    - stripeindices: if requested, a cell with the list of pixels used to
%                     analize each stripe (discarding intensity outliers)
%
% Author: Enrico Segre, Jan 2026
% Taking from what I have previously done in imUtil.art.createSegments,
%  i.e. inspired from 
%  https://math.stackexchange.com/questions/330269/the-distance-from-a-point-to-a-line-segment

    arguments
        im
        segs
        offlength=3;
        offside=3;
        Args.sigmaclip=[]; % defaults set below according to method
        Args.clipping {mustBeMember(Args.clipping, {'sigma','quantile','gaussianfit'})} ...
             = 'gaussianfit';
        Args.medianclip=2; % only for 'gaussianfit'
        Args.slice_width=10; % longitudinal streak slice width, pixel units
        Args.linephot=true;
        Args.UseMex=true;
        Args.ClipTransversePSF = false; 
    end
    
    if isempty(Args.sigmaclip)
        switch Args.clipping
            case 'gaussianfit'
                Args.sigmaclip=0.7;
            case 'sigma'
                Args.sigmaclip=5;
            case 'quantile'
                Args.sigmaclip=0.98;
        end
    end
    nsegs=size(segs,2);
    phot=nan(1,nsegs);
    extsegs=nan(size(segs));
    curve=struct('parfit',nan(3,0),'coord',zeros(2,0),'psf',[],'linephot',[],...
                 'transverseSigma',[],'hMean',[],'acceptable',false(0,0));
    if nargout==4
        stripeindices=cell(1,nsegs);
    end
    
    for i=1:nsegs
        x1=segs(1,i);
        x2=segs(3,i);
        y1=segs(2,i);
        y2=segs(4,i);
        L2= (x2-x1)^2 + (y2-y1)^2;
        L=sqrt(L2);
        
        [py,px]=meshgrid(1:size(im,2),1:size(im,1));
        
        t=((px-x1)*(x2-x1)+(py-y1)*(y2-y1))/L2;
        dt=offlength/L;

        %extremal t, corresponding to projecting the bounding box on the
        % segment
        tmin=min([(1-x1)*(x2-x1)+(1-y1)*(y2-y1),...
                 (size(im,1)-x1)*(x2-x1)+(1-y1)*(y2-y1),...
                 (1-x1)*(x2-x1)+(size(im,2)-y1)*(y2-y1),...
                 (size(im,1)-x1)*(x2-x1)+(size(im,2)-y1)*(y2-y1)])/L2;
        tmax=max([(1-x1)*(x2-x1)+(1-y1)*(y2-y1),...
                 (size(im,1)-x1)*(x2-x1)+(1-y1)*(y2-y1),...
                 (1-x1)*(x2-x1)+(size(im,2)-y1)*(y2-y1),...
                 (size(im,1)-x1)*(x2-x1)+(size(im,2)-y1)*(y2-y1)])/L2;
 
        % clip to offlength if < Inf
        tmin=max(tmin,-dt);
        tmax=min(tmax,1+dt);

        t=min(max(t,tmin),tmax); % clip t at [tmin,tmax]

        % grow the photometric segment
        x1ext = x1 + tmin*(x2-x1);
        y1ext = y1 + tmin*(y2-y1);
        x2ext = x1 + tmax*(x2-x1);
        y2ext = y1 + tmax*(y2-y1);

        % clip it to image box
        [clippedX]=imUtil.streaks.liang_barsky_clipper([1 1 size(im)],[x1ext,y1ext,x2ext,y2ext]);
        x1ext=clippedX(1);
        y1ext=clippedX(2);
        x2ext=clippedX(3);
        y2ext=clippedX(4);

        Lext=sqrt((x2ext-x1ext)^2 + (y2ext-y1ext)^2);
        extsegs(1,i)=x1ext;
        extsegs(2,i)=y1ext;
        extsegs(3,i)=x2ext;
        extsegs(4,i)=y2ext;

        
        sx=x1+t*(x2-x1);
        sy=y1+t*(y2-y1);
        
        d2=(sx-px).^2+(sy-py).^2;
        
        mask = (d2<offside^2) & ~isnan(im);
        
        if strcmpi(Args.clipping,'gaussianfit') || ~Args.ClipTransversePSF
            % do't compute them if not required later
            xm=px(mask);
            ym=py(mask);
        end
        pp=im(mask);
        mpp=mean(pp);
        spp=std(pp);
        hm=[];
        
        % clipping methods to remove contaminators
        switch Args.clipping
            case 'gaussianfit'
                % exploring slice fits
                if Args.UseMex
                    % use mex wrapper function in /mex
                    [C,goodindices,tm] = ...
                        imUtil.streaks.mex.sliceGaussianProfile([x1ext,y1ext],...
                        [x2ext,y2ext],[x1,y1],[x2,y2],xm,ym,pp,...
                        'slice_width',Args.slice_width,...
                        'rthreshold',Args.sigmaclip,'medianclip',Args.medianclip);
                else
                    % use private matlab function, at the bottom of this file
                    [C,goodindices,tm] = sliceGaussianProfile([x1ext,y1ext],...
                        [x2ext,y2ext],[x1,y1],[x2,y2],xm,ym,pp,...
                        'slice_width',Args.slice_width,...
                        'rthreshold',Args.sigmaclip,'medianclip',Args.medianclip);
                end
                curve(i).linephot=C(1,:).*C(3,:)*sqrt(2*pi);
                curve(i).hMean= C(2,:);
                curve(i).transverseSigma= C(3,:);
                curve(i).acceptable= C(5,:)==1;
                hm=C(2,:);
                hm(C(5,:)==0)=NaN;
                scpp=pp(goodindices);
                smask= false(size(mask));
                mindexes=find(mask);
                smask(mindexes(goodindices)) = true;
            case 'sigma'
                % sigma clipped sum (clip only brighter, not darker)
                smask=mask & im<mpp+Args.sigmaclip*spp;
                scpp=im(smask);
            case 'quantile'
                % quantile clip
                smask=mask & im<quantile(pp,Args.sigmaclip);
                scpp=im(smask);
        end

        xcm=px(smask);
        ycm=py(smask);
 
        if Args.ClipTransversePSF
            curve(i).psf=transversePSF([x1,y1],[x2,y2],xcm,ycm,scpp,offside);
        else
            curve(i).psf=transversePSF([x1,y1],[x2,y2],xm,ym,pp,offside);
        end

        if nargout==4
            stripeindices{i}=find(smask);
        end
        
        phot(i)= numel(pp)* mean(scpp)/Lext;
        % why not this (which as of now gives results farther from
        %  implanted)?
        %phot(i)=median(scpp)*numel(pp)/Lext;
        
        
        % compute a global parabolic fit to the streak
        switch Args.clipping
            case 'gaussianfit'
                % fit a parabola through the acceptable maxima of the Gaussians
                %  fitted to each slice, with equal weights (note that
                %  smask depends on goodindices calculated including the extended segment
                X1=[x1ext,y1ext];
                X2=[x2ext,y2ext];
                L=sqrt((X2-X1)*(X2-X1)');
                q=~isnan(hm);
                X=nan(size(tm)); Y=X;
                X(q) = X1(1) + (X2(1)-X1(1))*tm(q) - (X2(2)-X1(2))*hm(q)/L;
                Y(q) = X1(2) + (X2(2)-X1(2))*tm(q) + (X2(1)-X1(1))*hm(q)/L;
                % Fit relative to the base segment, which is the segment
                % stored on AstroStreak and consumed by parfit2mask.
                curve(i).parfit = weightedParabolicOffset([x1,y1],[x2,y2],X(q)',Y(q)');
                % Unacceptable slices: place them on that same parabola.
                % tm is the extended-segment coordinate; convert it to the
                % base-segment coordinate before evaluating parfit.
                if any(~q)
                    t0 = ((x2-x1)*(x1ext-x1) + (y2-y1)*(y1ext-y1)) / L2;
                    t1 = ((x2-x1)*(x2ext-x1) + (y2-y1)*(y2ext-y1)) / L2;
                    tBase = t0 + tm(~q).*(t1 - t0);
                    [X(~q),Y(~q)] = segmentParabolicOffset([x1,y1],[x2,y2], ...
                        curve(i).parfit, reshape(tBase, 1, []));
                end
            otherwise
                % fit a parabola to all unclipped pixels, with weight
                %  proportional to the pixel intensity itself (statistically
                %  questionable)
                curve(i).parfit = weightedParabolicOffset([x1,y1],[x2,y2],xcm,ycm,scpp);
                % sliced photometry for simpler masking methods
                tmask=t(mask);
                tsmask=t(smask);
                num_slices=ceil(Lext/Args.slice_width);
                tm=(1/2:1:num_slices)/num_slices; % note that t may be extended
                if Args.linephot
                    for k=1:num_slices
                        q = tmask>(k-1)/num_slices & tmask<=k/num_slices;
                        qs = tsmask>(k-1)/num_slices & tsmask<=k/num_slices;
                        ppk=pp(q);
                        scppk=scpp(qs);
                        if ~isempty(scppk)
                            curve(i).linephot(k)=...
                                numel(ppk)* mean(scppk)/Args.slice_width;
                        else
                            curve(i).linephot(k)=NaN;
                        end
                    end
                end
                % use all points, to return curve(i).coord
                [X,Y]=segmentParabolicOffset([x1ext,y1ext],[x2ext,y2ext],...
                    curve(i).parfit,tm, hm);
        end
        
        curve(i).coord=[X',Y'];
        
        % second pass photometry: only consider the pixels traversed by
        %  the fitting parabola. Rationale, we are working with images
        %  which are already PSF-filtered, including sidewings will bias
        %  the estimate toward 0.
        % left for future development, not sure it would add
    end
end

%%
function C = weightedParabolicOffset(X1,X2,x,y,W,testplot)
% X1: [x1,y1]; X2: [x2,y2]
% x,y,W: Nx1 vectors
%
% Example
%{
    X1=[0,4]; X2=[3,-2]; N=20;
    T=sort(rand(N,1));
    H=2*T.*(1-T);
    X= X1(1)+(X2(1)-X1(1))*T - H*(X2(2)-X1(2)) +...
        + [5*randn(N/2,1); 0.1*randn(N/2,1)];
    Y= X1(2)+(X2(2)-X1(2))*T + 0.1*randn(size(T)) + H*(X2(1)-X1(1));
    W=[0.1*ones(N/2,1); 2*ones(N/2,1)];
    weightedParabolicOffset(X1,X2,X,Y,W,true)
%}

    arguments
        X1
        X2
        x
        y
        W=1;
        testplot=false;
    end
    x=x(:);
    y=y(:);
    if numel(W)==1
        W=W*ones(numel(x),1);
    end
    W=W(:);

    % exclude all points with NaN weight or coordinates
    Good=~isnan(W) & ~isnan(x) & ~isnan(y);
    W=W(Good);
    x=x(Good);
    y=y(Good);
    N=numel(x);

    % transform to intrinsic coordinates (t(X1)=0, t(X2)=1)
    L=sqrt((X2-X1)*(X2-X1)');
    T=((X2(1)-X1(1))*(x-X1(1)) + (X2(2)-X1(2))*(y-X1(2)))/L^2;
    D=((X2(1)-X1(1))*(y-X1(2)) - (X2(2)-X1(2))*(x-X1(1)))/L;

    % with fewer than 3 points fit a lower-order offset: a line (2 points),
    %  a constant (1 point), or none (0 points: the segment itself) (issue #1521)
    A = [T.^2 T ones(N,1)];
    Ncoef = min(N,3);
    C = zeros(3,1);
    if Ncoef>0
        Ac = A(:,4-Ncoef:3);
        AW = (W.*Ac)';
        C(4-Ncoef:3) = (AW*Ac)\(AW*D);
    end

    if testplot
        [X,Y]=segmentParabolicOffset(X1,X2,C,linspace(0,1,100));
        clf
        plot([X1(1),X2(1)],[X1(2),X2(2)],'--', x,y,'o', X,Y,'-')
        hold off
    end
end

%%
function [X,Y]=segmentParabolicOffset(X1,X2,C,t,h1)
    % generates X,Y points of a parabola offset from a segments, with extremes
    %  X1 and X2
    % The equation of the parabola is
    %   h(t) = C(1)*t^2 + C(2)*t + C(3)
    % where h(t) is the orthogonal distance from the segment. t is the
    %  intrinsic coordinate, so that h(0) is the distance from X1 and h(1)
    %  that from X2. If omitted, t=linspace(0,1,100)
    % If h1 is provided, X and Y are computed from h1 instead of from h(t)
    %  for every point at which h1 is not NaN.
    arguments
        X1 (1,2) double
        X2 (1,2) double
        C (3,1) double
        t (1,:) double = linspace(0,1,100);
        h1 (1,:) double = [];
    end

    L=sqrt((X2-X1)*(X2-X1)');
    h= C(1)*t.^2 + C(2)*t + C(3);
    q=~isnan(h1);
    h(q) = h1(q);
    X = X1(1) + (X2(1)-X1(1))*t - (X2(2)-X1(2))*h/L;
    Y = X1(2) + (X2(2)-X1(2))*t + (X2(1)-X1(1))*h/L;
end

%%
function [C,goodindices,tm] = sliceGaussianProfile(X1,X2,Xb1,Xb2,x,y,W,Args)
% divide the rasterized strip in slices, and fit gaussians to the intensity
%  values W in each slice
% Input:
%  X1: [x1ext,y1ext]; X2: [x2ext,y2ext] of the extended segment
%  Xb1: [x1,y1]; Xb2: [x2,y2] of the base segment
%  x,y,W: Nx1 vectors
%  x,y: coordinates in pixels of the pixels belonging to the streak strip
%  W:   intensity of the pixels
%
% Name-value pairs:
%  'slice_width': length in pixel of each sectionof the strip to be analysed
%               separately (default 10px)
%  'rthreshold': minimal value of R^2 for accepting a fit. Usually sections
%              of streaks contaminated by a neighboring source lead to
%              poorer transverse fits than the rest. Default 0.7
%  'medianclip': discard slices whose fit have A and sigma larger than
%                medianclip times the respective median. Default 2
%  'testplot':  plot something for debugging, default false
%
% Output:
%   C:           5xM for each slice, (A,sigma,mu_h,r,acceptable).
%                M is L/Args.slice_width. Acceptable is 1, not acceptable
%                is 0 or NaN.
% goodindices: logical vector 1xN, true for indices of elements of W which
%                lead to an acceptable fit (R-square>Args.rthreshold)
%   tm:  vector of values of the intrinsic coordinate of the extended
%        segment (X1,X2), at the mid of each slice.

    arguments
        X1 (1,2) double
        X2 (1,2) double
        Xb1 (1,2) double
        Xb2 (1,2) double
        x
        y
        W double
        Args.slice_width=10; % pixel units
        Args.rthreshold=0.7;
        Args.medianclip=2;
        Args.testplot=false;
    end

    % transform to intrinsic coordinates (t(X1)=0, t(X2)=1)
    L=sqrt((X2-X1)*(X2-X1)');
    T=((X2(1)-X1(1))*(x-X1(1)) + (X2(2)-X1(2))*(y-X1(2)))/L^2;
    D=((X2(1)-X1(1))*(y-X1(2)) - (X2(2)-X1(2))*(x-X1(1)))/L;

    num_slices=ceil(L/Args.slice_width);
    C=NaN(5,num_slices);
    goodindices=false(size(W));
    
    % slice indices of the base segment extremes, clamped to [1,num_slices];
    % a NaN end is taken as the edge, and a base segment entirely outside
    % the extended one uses all slices (#1389)
    Tb1=num_slices*((X2(1)-X1(1))*(Xb1(1)-X1(1)) + (X2(2)-X1(2))*(Xb1(2)-X1(2)))/L^2;
    Tb2=num_slices*((X2(1)-X1(1))*(Xb2(1)-X1(1)) + (X2(2)-X1(2))*(Xb2(2)-X1(2)))/L^2;
    if isnan(Tb1)
        Tb1=0;
    end
    if isnan(Tb2)
        Tb2=num_slices;
    end
    if Tb1>Tb2
        s=Tb2;
        Tb2=Tb1;
        Tb1=s;
    end
    if Tb2>0 && Tb1<num_slices
        Tb1=max(round(Tb1),1);
        Tb2=min(max(round(Tb2),1),num_slices);
    else
        Tb1=1;
        Tb2=num_slices;
    end

    % for fit
    %opt=fitoptions('gauss1','Lower',[0 -Args.slice_width, 0],...
    %    'Upper',[Inf Args.slice_width Args.slice_width]);
 
    % for lsqcurvefit
    % with constant background
    %gaussianModel = @(params, D) params(1) * exp(-((D - params(2)).^2) / (2 * params(3)^2)) + params(4);
    % with no background level
    gaussianModel = @(params, D) params(1) * exp(-((D - params(2)).^2) / (2 * params(3)^2));
    opt = optimoptions('lsqcurvefit', 'Display', 'off');

    for i=1:num_slices
        q = T>(i-1)/num_slices & T<=i/num_slices;
        Dq=D(q);
        Wq=W(q);
        try
            % fit() has a simpler call but is slower
            %         [result,gof]=fit(D(q),W(q),'gauss1',opt);
            %         C(1:3,i)=[result.a1; result.b1; result.c1];
            %         C(4,i)=gof.rsquare;
            % initialParams = [max(W(q)), mean(D(q)), std(D(q)), min(W(q))];
            initialParams = [max(Wq), mean(Dq), std(Dq)];
            fitParams = lsqcurvefit(gaussianModel, initialParams, Dq, Wq,...
                [0 -Args.slice_width, 0], [Inf Args.slice_width Inf], opt);
%               [0 -Args.slice_width, 0 -Inf], [Inf Args.slice_width Args.slice_width Inf], opt);
            C(1:3,i)=fitParams(1:3)';
            % Compute R-squared
            W_fit = gaussianModel(fitParams, D(q));
            SS_res = sum((Wq - W_fit).^2);       % Residual sum of squares
            SS_tot = sum((Wq - mean(Wq)).^2);  % Total sum of squares
            C(4,i) = 1 - (SS_res / SS_tot);        % R-squared value
            if C(4,i)>Args.rthreshold
                goodindices(q)=true;
                C(5,i)=1;
            end
        catch
            fprintf('no fit for slice %d\n',i)
        end
    end

    % median amplitude
    Amedian=median(C(1,Tb1:Tb2),'omitnan');
    Smedian=median(C(3,Tb1:Tb2),'omitnan');

    % repeat loop to enforce medianclip on pixel indices
    for i=1:num_slices
        q = T>(i-1)/num_slices & T<=i/num_slices;
        if C(1,i)>Args.medianclip*Amedian || C(3,i)>Args.medianclip*Smedian
            C(5,i)=0;
            goodindices(q)=false;
        end
    end

    tm=(1/2:1:num_slices)/num_slices;

    if Args.testplot
        clf
        scatter(T,D,[],W,'filled')
        hold on
        H=C(2,:)';
        H(C(4,:)<Args.rthreshold)=NaN;
        plot(tm, H, '-k','LineWidth',2)
        hold off
    end
end

%%
function psf=transversePSF(X1,X2,x,y,W,offside)
% compute a cumulative streak PSF as the median of the intensity 
%  values in bins between integer sagittal distances
% the returned PSF has an even number of elements, each one represents
%  the value between i and i+1, with i=-offside:offside-1
% Inputs: 
%  X1: [x1,y1]; X2: [x2,y2] of the base segment
%  x,y,W: Nx1 vectors
%  x,y: coordinates in pixels of the pixels belonging to the streak strip
%  W:   intensity of the pixels
%  offside: 
    offside=floor(abs(offside));
    L=sqrt((X2-X1)*(X2-X1)');
    T=((X2(1)-X1(1))*(x-X1(1)) + (X2(2)-X1(2))*(y-X1(2)))/L^2;
    q= T>=0 & T<=1;
    D=((X2(1)-X1(1))*(y(q)-X1(2)) - (X2(2)-X1(2))*(x(q)-X1(1)))/L;
    Wq=W(q);
    psf=nan(1,2*offside);
    for i=-offside:offside-1
        psf(i+offside+1)=median(Wq(D>=i & D<i+1),'omitnan');
    end
end
