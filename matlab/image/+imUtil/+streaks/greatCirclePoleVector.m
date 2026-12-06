function pole = greatCirclePoleVector(RA,Dec)
% compute the angular distances of the point(s) [Rap,Decp] from the unit great
%  circle defined by the arc with extremes RA(1:2),Dec(1:2)
% returns: cartesian coordinates of the pole vector
% angles are given in radians
% Author: Enrico Segre, december 2026
% formulae adapted from https://via-technology.aero/navigation/spherical-vector-geometry/
arguments
    RA (1,2) double
    Dec (1,2) double
end

v=[cos(RA).*cos(Dec); sin(RA).*cos(Dec); sin(Dec)];

% pole vector
c=cross(v(:,1),v(:,2));
pole=c/sqrt(c'*c);

