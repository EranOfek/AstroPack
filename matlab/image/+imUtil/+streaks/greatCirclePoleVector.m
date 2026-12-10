function [pole,v] = greatCirclePoleVector(RA,Dec)
% compute the pole vector of the unit great circle defined by the arc with
%  extremes RA(1:2),Dec(1:2), and the cartesian components of the vectors
%  pointing to all points RA(1:N),Dec(1:N) on the sphere
% returns: pole (3,1) cartesian coordinates of the pole vector
%          v (3,N) cartesian coordinates of the points on the unit sphere
% angles are given in radians
% Author: Enrico Segre, december 2026
% formulae adapted from https://via-technology.aero/navigation/spherical-vector-geometry/
arguments
    RA  double
    Dec  double
end

cD=cos(Dec);
v=[cos(RA).*cD; sin(RA).*cD; sin(Dec)];

% pole vector
c=cross(v(:,1),v(:,2));
pole=c/sqrt(c'*c);
