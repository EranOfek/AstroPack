function [Flag,Res]=resid_vs_mag(Mag, Resid, Args)
% Fit residuals vs. mag and flag good data (not outliers).
% Package: +imUtil.calib
% Description: Give vectors of residuals vs. magnitude, calculate the std
%              or residuls vs. magnitude and flag good data (i.e., not
%              outliers).
%              Done using either polynomial fit, to the residuals vs.
%              magnitude. In this case the std is global.
%              Or, binning the data and calculate the mean and std in each
%              bin. Outliers are defined to be ThresholdSigma times the std
%              above the mean value.
%              If the binning yields fewer than two bins (e.g., the
%              magnitudes span less than 1.5 BinSize), the mean and std
%              are calculated over all the sources in MagRange.
% Input  : - A vector of magnitudes.
%          - A vector of residuals (one per magnitude).
%          * Pairs of ...,key,val,... arguments. Options are:
%            'MagRange' - Magnitude range in which to calculate the
%                   residiuals. If [], then choose by min max.
%                   Default is [].
%            'BinMethod' - Method to use:
%                   'poly' - polynomial fit, with a global std.
%                   'bin' - binning the data.
%                   'fitpred' - binning the data, then fitting the noise
%                       model rms^2 = A + B/F + C/F^2, F=10^(-0.4*Mag),
%                       to the bin medians (weighted by the number of
%                       sources). The std curve is the model times the
%                       median BinStd/BinMean ratio. For non-negative
%                       residuals (e.g., rms or total residual) only.
%                       Falls back to 'bin' if fewer than 3 bins are
%                       usable.
%                   Default is 'bin'
%            'PolyDeg' - Polynomial degree for the polynomial fit.
%                   Default is 3.
%            'BinSize' - Bin size for binning. Default is 1 (mag).
%            'FunMean' - A function handle to use when calculating the mean
%                   of the data in each bin.
%                   Default is @tools.math.stat.nanmedian.
%            'FunStd' - A function handle to use when calculating the std
%                   of the data in each bin, or when calculating the global
%                   std after the polynomial fit.
%                   Default is @imUttil.background.rstd.
%            'InterpMethod' - Interpolation method. Default is 'linear'.
%            'ThresholdSigma' - Threshold in sigmas (std) for flagging good
%                   data. Default is 3.
%            'Plot' - A logical flag indicating if to plot the residuals
%                   vs. mag. Default is false.
%            'FitMinNperBin' - Minimum number of sources in a bin used
%                   by the 'fitpred' fit. Default is 5.
% Output : - A vector of logical flags (one per mag/resid) indicating if
%            the source residual is smaller than the threshold (true; good
%            source) or above the threshold (false; outlier).
%          - A structure with the following fields:
%            .Mag - Vector of input Mag after removing out of range values.
%            .Resid - Vector of input Resid after removing out of range
%                   values.
%            .InterpMeanResid - Vector of mean interpolated mean residual
%                   at the source magnitude.
%            .InterpStdResid - Vector of interpolated or global std of
%                   residuals at the source mag.
%            .BinMag, .BinMeanResid, .BinStdResid, .BinN - Mid
%                   magnitude, mean and std of residuals, and number of
%                   sources in each magnitude bin ('bin' and 'fitpred'
%                   methods only).
%            .FitPar - [A B C Mag0] of the noise model, where
%                   F=10^(-0.4*(Mag-Mag0)); NaN if the fit was not done
%                   ('fitpred' method only).
%      By: Eran O. Ofek                         Jun 2020
% Example: Flag=imUtil.calib.resid_vs_mag(Mag,Resid);

arguments
    Mag
    Resid
    Args.MagRange          = [];
    Args.BinMethod         = 'bin';    % 'bin' | 'poly'
    Args.PolyDeg           = 3;
    Args.BinSize           = 1;
    Args.FunMean           = @tools.math.stat.nanmedian;
    Args.FunStd            = @imUtil.background.rstd;
    Args.InterpMethod      = 'linear';
    Args.ThresholdSigma    = 3;
    Args.Plot(1,1) logical = false;
    Args.FitMinNperBin     = 5;
end

if isempty(Mag)
    % no sources
    Flag                 = false(size(Mag));
    Res.Mag              = Mag;
    Res.Resid            = Resid;
    Res.InterpMeanResid  = nan(size(Mag));
    Res.InterpStdResid   = nan(size(Mag));
    Res.BinMag           = zeros(0,1);
    Res.BinMeanResid     = zeros(0,1);
    Res.BinStdResid      = zeros(0,1);
    Res.BinN             = zeros(0,1);
    return
end

if isempty(Args.MagRange)
    Args.MagRange = [min(Mag), max(Mag)];
end

FlagMag = Mag>=Args.MagRange(1) & Mag<=Args.MagRange(2);
%Mag     = Mag(FlagMag);
%Resid   = Resid(FlagMag);

Res.Mag              = Mag;
Res.Resid            = Resid;

switch lower(Args.BinMethod)
    case 'poly'
        % fit polynomial to resid vs. mag; the std is global (#399)
        Use = FlagMag & isfinite(Mag) & isfinite(Resid);
        if sum(Use)>Args.PolyDeg
            [Par,~,Mu]          = polyfit(Mag(Use), Resid(Use), Args.PolyDeg);  % centred mag
            Res.InterpMeanResid = polyval(Par, Mag, [], Mu);
        else
            % too few points for the polynomial - use the global mean
            Res.InterpMeanResid = Args.FunMean(Resid(Use)).*ones(size(Mag));
        end
        Res.InterpStdResid = Args.FunStd(Resid(Use) - Res.InterpMeanResid(Use)).*ones(size(Mag));
        Flag = abs(Resid - Res.InterpMeanResid)./Res.InterpStdResid < Args.ThresholdSigma & FlagMag;

    case {'bin','fitpred'}
        % binning of resid vs. mag
        % number of bins returned by binningFast
        Nbin = numel(Args.MagRange(1)+0.5.*Args.BinSize:Args.BinSize:Args.MagRange(2));
        if Nbin<2
            % interpolation requires two bins - use the single-bin limit
            Res.InterpMeanResid = Args.FunMean(Resid(FlagMag)).*ones(size(Mag));
            Res.InterpStdResid  = Args.FunStd(Resid(FlagMag)).*ones(size(Mag));
            Res.BinMag          = median(Mag(FlagMag));
            Res.BinMeanResid    = Res.InterpMeanResid(1);
            Res.BinStdResid     = Res.InterpStdResid(1);
            Res.BinN            = sum(FlagMag);
        else
            B = timeSeries.bin.binningFast([Mag, Resid], Args.BinSize, Args.MagRange, {'MidBin',Args.FunMean,Args.FunStd,@numel});
            % interpolate B over missing points
            Res.InterpMeanResid = interp1(B(:,1), B(:,2), Mag, Args.InterpMethod,'extrap');
            Res.InterpStdResid  = interp1(B(:,1), B(:,3), Mag, Args.InterpMethod,'extrap');
            Res.BinMag          = B(:,1);
            Res.BinMeanResid    = B(:,2);
            Res.BinStdResid     = B(:,3);
            Res.BinN            = B(:,4);
        end

        if strcmpi(Args.BinMethod, 'fitpred') && Nbin>=2
            % replace the interpolated curves by the noise model fit (#399)
            [Res.InterpMeanResid, Res.InterpStdResid, Res.FitPar] = fitNoiseModel(Mag, Res, Args.FitMinNperBin);
        end

        Flag = abs(Resid - Res.InterpMeanResid)./Res.InterpStdResid < Args.ThresholdSigma & FlagMag;

    otherwise
        error('Unknown Method option');
end



if Args.Plot
    % plot
   
    semilogy(Mag,Resid,'.','MarkerSize',1);
    hold on;
    semilogy(Mag(Flag),Resid(Flag),'o');


end
end


function [MeanResid, StdResid, Par] = fitNoiseModel(Mag, Res, MinNperBin)
% Fit rms^2 = A + B/F + C/F^2, F=10^(-0.4*(Mag-Mag0)), to the bin medians
%   (systematic floor + source noise + background noise). The scatter
%   curve is the model times the median BinStd/BinMean ratio. If the fit
%   is not possible, the 'bin' curves are returned unchanged.
% Output : - Mean residual (rms) curve at Mag.
%          - Std of the residuals at Mag.
%          - [A B C Mag0], NaN if the fit was not done.

MeanResid = Res.InterpMeanResid;
StdResid  = Res.InterpStdResid;
Par       = nan(1,4);

Use = Res.BinMeanResid>0 & Res.BinStdResid>0 & Res.BinN>=MinNperBin & isfinite(Res.BinMag);
if sum(Use)<3
    return
end
BinMag = Res.BinMag(Use);
Y2     = Res.BinMeanResid(Use).^2;
Mag0   = median(BinMag);
InvF   = 10.^(0.4.*(BinMag - Mag0));
W      = sqrt(Res.BinN(Use))./Y2;              % relative error of Y2 ~ 1/sqrt(N)
HW     = [ones(size(InvF)), InvF, InvF.^2].*W;
Norm   = sqrt(sum(HW.^2, 1));                  % unit-norm columns for lsqnonneg
Coef   = lsqnonneg(HW./Norm, Y2.*W)./Norm(:);
if ~all(isfinite(Coef)) || all(Coef==0)
    return
end

InvF      = 10.^(0.4.*(Mag - Mag0));
MeanResid = sqrt([ones(size(InvF)), InvF, InvF.^2]*Coef);
StdResid  = median(Res.BinStdResid(Use)./Res.BinMeanResid(Use)).*MeanResid;
Par       = [Coef.', Mag0];
end