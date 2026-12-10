function [ct,ca,at1,at2] = crossTrackAngularDistance(RA,Dec,RAp,Decp)
% compute the angular distances of the point(s) [Rap,Decp] from the unit great
%  circle defined by the arc with extremes RA(1:2),Dec(1:2)
% returns: ct - cross track distance (angle on the great circle
%                   perpendicular to the base great circle)
%          at1,2 - along track distances (angle on the same base great
%                  circle, fom the first and second base point)
%          ca    - angle between the two great circles defined by the base
%                  and the first two given points
% angles are given in radians
% Author: Enrico Segre, november 2026
% formulae adapted from https://via-technology.aero/navigation/spherical-vector-geometry/
arguments
    RA (1,2) double
    Dec (1,2) double
    RAp double
    Decp double
end

% base pole vector
[pole,v] = imUtil.streaks.greatCirclePoleVector(RA,Dec);

% test points vectors and pole of the second arc
[polep,vp] = imUtil.streaks.greatCirclePoleVector(RAp,Decp);

% maybe this could be vectorized
ct=NaN(size(RAp));
dp=ct;
for i=1:numel(RAp)
    dp(i)=vp(:,i)'*pole;
    ct(i)=asin(dp(i));
end

% compute only if required
if nargout>1
    if numel(RAp)>=2
        pp=cross(pole,polep);
        ca=asin(sqrt(pp'*pp));
    else
        ca=NaN;
    end
    
    if nargout>3
        at1=NaN(size(RAp));
        at2=NaN(size(RAp));
        for i=1:numel(RAp)
            pplane=vp(:,i)-dp(i)*pole;
            xp=pplane/sqrt(pplane'*pplane);
            at1(i)=asin(cross(v(:,1),xp)'*pole);
            at2(i)=asin(cross(v(:,2),xp)'*pole);
        end
    end
end

