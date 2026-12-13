function [RApoints, Decpoints] = greatCircleArc(RA, Dec, N)
%greatCircleArc  Generate equispaced points along the shorter great-circle arc.
%   [RApoints, Decpoints] = imUtil.streaks.greatCircleArc(RA, Dec, N)
%   returns N points, including the two endpoints, along the shorter great-
%   circle arc defined by the endpoint coordinates RA(1:2), Dec(1:2).
%   Angles are in degrees. N defaults to 50.
%
%   Antipodal endpoints do not define a unique great circle and are rejected.

    if nargin < 3
        N = 50;
    end
    validateattributes(RA, {'numeric'}, {'vector', 'numel', 2, 'real', 'finite'});
    validateattributes(Dec, {'numeric'}, {'vector', 'numel', 2, 'real', 'finite'});
    validateattributes(N, {'numeric'}, {'scalar', 'real', 'finite', 'integer', '>=', 2});

    RA = double(RA(:).');
    Dec = double(Dec(:).');
    N = double(N);

    % Convert the endpoints to unit vectors in equatorial Cartesian coordinates.
    raRad = deg2rad(RA);
    decRad = deg2rad(Dec);
    u1 = [cos(decRad(1))*cos(raRad(1)); ...
          cos(decRad(1))*sin(raRad(1)); ...
          sin(decRad(1))];
    u2 = [cos(decRad(2))*cos(raRad(2)); ...
          cos(decRad(2))*sin(raRad(2)); ...
          sin(decRad(2))];

    c = cross(u1, u2);
    sinOmega = norm(c);
    cosOmega = max(-1, min(1, dot(u1, u2)));
    omega = atan2(sinOmega, cosOmega);

    if sinOmega < 1e-12 && cosOmega < 0
        error('Antipodal endpoints do not define a unique great-circle arc.');
    end

    t = linspace(0, 1, N);
    if sinOmega < 1e-12
        % Coincident endpoints: all generated positions are the same.
        points = repmat(u1, 1, N);
    else
        % Rotate u1 about the great-circle pole by equally spaced angles.
        pole = c ./ sinOmega;
        theta = omega .* t;
        points = u1 .* cos(theta) + cross(pole, u1) .* sin(theta);
    end

    RApoints = mod(atan2d(points(2,:), points(1,:)), 360);
    Decpoints = asind(max(-1, min(1, points(3,:))));

    % Preserve the caller's endpoint values exactly (including RA convention).
    RApoints([1, end]) = RA;
    Decpoints([1, end]) = Dec;
end
