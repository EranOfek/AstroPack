function [PM_RA,PM_Dec,PM_Tot,PM_PA]=calc_pm(PosList,ErrMat,TimeUnit)
% Calculate the proper motion of a star (OBSOLETE)
% calc_pm function     
% Description: Calculate the proper motion of a star from a set of
%              measurments, using a Monte-Carlo simulation of the
%              position errors. The rates are calculated between
%              consecutive epochs and their median is returned.
%              OBSOLETE: use celestial.pm.fitLinearProperMotion
% Input  : - List of positions [Time, RA, Dec] per line
%            (coordinates in radians), sorted by time.
%          - Error matrix: [RA_Err, Dec_Err] per line (in radians).
%            RA_Err is the error in RA (not in RA*cos(Dec)).
%          - Time units:
%            'j'   - Julian years  (default).
%            'jd'  - Julian days
% Output : - PM_RA (RA*cos(Dec)) [Value, left_err, right_err] ["/year]
%          - PM_Dec              [Value, left_err, right_err] ["/year]
%          - PM_Tot              [Value, left_err, right_err] ["/year]
%          - PM_PA               [Value, left_err, right_err] [deg]
%            (position angle of the motion, in the range 0 to 360)
% Tested : Matlab 5.3
%     By : Eran O. Ofek                      January 2001
%    URL : http://wise-obs.tau.ac.il/~eran/matlab.html
% Example: T = (2000:2:2010)'; RA = 1 + 1e-6.*(T-2000); Dec = 0.5 + 2e-6.*(T-2000);
%          [PM_RA,PM_Dec] = celestial.coo.calc_pm([T RA Dec], 1e-8.*ones(6,2))
%--------------------------------------------------------------------------
RAD = 180./pi;
OneSigma = 0.6827;

TimeCol = 1;
RACol   = 2;
DecCol  = 3;

N = length(PosList(:,1));

if (nargin<3)
   TimeUnit = 'j';
end

% convert JD to Julian years:
switch TimeUnit
 case 'j'
    Time = PosList(:,TimeCol);
 case 'jd'
    Time = 2000.0 + (PosList(:,TimeCol)-2451545.5)./365.25;
 otherwise
    error('Unknown TimeUnit');
end

if (N==1)
   error('Impossible to calculate PM from one observation');
else
   RA      = PosList(:,RACol);
   Dec     = PosList(:,DecCol);
   RA_Err  = ErrMat(:,1);
   Dec_Err = ErrMat(:,2);

   % Proper Motion Monte-Carlo: one column per simulation
   Nsim = 10000;
   NewRA  = RA  + RA_Err.*randn(N,Nsim);
   NewDec = Dec + Dec_Err.*randn(N,Nsim);

   % rates between consecutive epochs, [N-1, Nsim]
   RA1 = NewRA(1:N-1,:);  Dec1 = NewDec(1:N-1,:);
   RA2 = NewRA(2:N,:);    Dec2 = NewDec(2:N,:);
   [Rate, PA] = celestial.coo.sphere_dist(RA1(:),Dec1(:),RA2(:),Dec2(:),'rad');
   % RA difference in (-pi, pi], times cos of the mean Dec of each pair
   DiffRA = mod(diff(NewRA,1,1) + pi, 2.*pi) - pi;
   DiffX  = DiffRA.*cos(0.5.*(NewDec(1:N-1,:) + NewDec(2:N,:)));
   DiffY  = diff(NewDec,1,1);

   DiffTime = diff(Time);
   DiffX = DiffX(:)./repmat(DiffTime,Nsim,1);
   DiffY = DiffY(:)./repmat(DiffTime,Nsim,1);
   Rate  = Rate(:)./repmat(DiffTime,Nsim,1);
   PA    = PA(:);

   % position angle is circular: measure it relative to its mean direction
   MeanPA = atan2(mean(sin(PA)), mean(cos(PA)));
   DeltaPA = mod(PA - MeanPA + pi, 2.*pi) - pi;

   % errors
   X_CI   = tools.math.stat.err_cl(DiffX,OneSigma);
   Y_CI   = tools.math.stat.err_cl(DiffY,OneSigma);
   R_CI   = tools.math.stat.err_cl(Rate,OneSigma);
   PA_CI  = tools.math.stat.err_cl(DeltaPA,OneSigma);
   PM_RA  = median(DiffX);
   PM_Dec = median(DiffY);
   PM_Tot = median(Rate);
   PM_PA  = median(DeltaPA);
   PM_RA  = [PM_RA, PM_RA-X_CI(1), X_CI(2)-PM_RA];
   PM_Dec = [PM_Dec, PM_Dec-Y_CI(1), Y_CI(2)-PM_Dec];
   PM_Tot = [PM_Tot, PM_Tot-R_CI(1), R_CI(2)-PM_Tot];
   PM_PA  = [PM_PA, PM_PA-PA_CI(1), PA_CI(2)-PM_PA];
   PM_PA(1) = mod(PM_PA(1) + MeanPA, 2.*pi);

   PM_RA  = PM_RA.*RAD.*3600;
   PM_Dec = PM_Dec.*RAD.*3600;
   PM_Tot = PM_Tot.*RAD.*3600;
   PM_PA  = PM_PA.*RAD;

end
