function Rstd=rstd(Mat,Dim,Algo)
% Robust std calculated from the 50% inner percentile of the data.
% Package: Util.stat
% Description: Robust std calculated from the 50% inner percentile
%              of the data.
% Input  : - Matrix.
%          - Dimension along to calculate the std: 1, 2, or [1 2]
%            (whole array). Default is 1.
%          - Algorithm:
%            1 - use direct prctile after sorting and taking the mean
%               up/down.
%            2 - use direct prctile after sorting
%            3 - use prctile.
%            0 - use prctile for both values.
%            Default is 0. Best and fastest is 0 or 1.
%            Algo 1 and 2 switch to 0 if the data contain NaN or have
%            fewer than 4 values along Dim.
% Output : - Robust std.
% License: GNU general public license version 3
% Tested : Matlab R2015b
%     By : Eran O. Ofek                    Mar 2016
%    URL : http://weizmann.ac.il/home/eofek/matlab/
% Example: Rstd=tools.math.stat.rstd(randn(1000,3))
% Reliable: 2
%--------------------------------------------------------------------------

arguments
    Mat
    Dim   = 1;
    Algo  = 0;
end

Factor = 0.7413; % 1.4826./2  %= 0.5./norminv(0.75,0,1)

if isequal(Dim, [1 2])
    % Whole array (#314)
    Mat = Mat(:);
    Dim = 1;
end
if (Algo==1 || Algo==2) && (size(Mat,Dim)<4 || any(isnan(Mat),'all'))
    % The sort-based algorithms need >=4 values and no NaN (sort puts NaN
    % last); prctile ignores NaN (#314)
    Algo = 0;
end

if Algo==0
    Tmp     = prctile(Mat,[25,75],Dim);
    if Dim==1
        ValLow  = Tmp(1, :);
        ValHigh = Tmp(2, :);
    elseif Dim==2
        ValLow  = Tmp(:, 1);
        ValHigh = Tmp(:, 2);
    else
        error('Dim must be 1 or 2');
    end
    %ValLow  = Tmp(1);
    %ValHigh = Tmp(2);
elseif Algo==1 && isvector(Mat) && size(Mat,Dim)==numel(Mat) && numel(Mat)>=8 && ~any(isnan(Mat))
    % Same order statistics as the sort branch below, found by selection
    % instead of a full sort. Only for a NaN-free vector: nth_element is
    % undefined with NaN, while sort places NaN last.
    N       = numel(Mat);
    Ilow    = floor(N.*0.25);
    Ihigh   = floor(N.*0.75);
    Part    = nth_element(Mat(:), Ihigh+1);      % ranks 1..Ihigh precede Ihigh+1
    ValHigh = (max(Part(1:Ihigh)) + Part(Ihigh+1)).*0.5;
    Part    = nth_element(Part(1:Ihigh), Ilow+1);
    ValLow  = (max(Part(1:Ilow)) + Part(Ilow+1)).*0.5;
elseif Algo==1
    Mat     = sort(Mat);
    SizeMat = size(Mat);
    N       = SizeMat(Dim);
    Ilow    = floor(N.*0.25);
    Ihigh   = floor(N.*0.75);
    if Dim==1
        ValLow  = mean(Mat(Ilow:Ilow+1,:),1);
        ValHigh = mean(Mat(Ihigh:Ihigh+1,:),1);
    else
        ValLow  = mean(Mat(:,Ilow:Ilow+1),Dim);
        ValHigh = mean(Mat(:,Ihigh:Ihigh+1),Dim);
    end
elseif Algo==2
    Mat     = sort(Mat);
    SizeMat = size(Mat);
    N       = SizeMat(Dim);
    if Dim==1
        ValLow  = Mat(floor(N.*0.25),:);
        ValHigh = Mat(floor(N.*0.75),:);
    else
        ValLow  = Mat(:,floor(N.*0.25));
        ValHigh = Mat(:,floor(N.*0.75));
    end
    
elseif Algo==3
    ValLow  = prctile(Mat,25,Dim);
    ValHigh = prctile(Mat,75,Dim);
end

Rstd    = (ValHigh - ValLow).*Factor; %0.5.*Factor;