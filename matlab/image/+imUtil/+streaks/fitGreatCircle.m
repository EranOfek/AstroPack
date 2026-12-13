function [pole, crossTrackDeg, RAExtremes, DecExtremes, alongTrackDeg] = ...
    fitGreatCircle(raDeg, decDeg)
% Fit a great circle to RA/Dec points.
% Inputs are in degrees. Each row of endpoints is [RA, Dec] in degrees.
% pole is a unit Cartesian vector; its sign is arbitrary.

    raDeg = raDeg(:);
    decDeg = decDeg(:);

    if numel(raDeg) ~= numel(decDeg) || numel(raDeg) < 2
        error('RA and Dec must have the same length and at least two points.');
    end
    if any(~isfinite(raDeg) | ~isfinite(decDeg))
        error('RA and Dec must contain finite values.');
    end

    % Unit vectors in an equatorial Cartesian frame.
    ra  = deg2rad(raDeg);
    dec = deg2rad(decDeg);
    U = [cos(dec).*cos(ra), cos(dec).*sin(ra), sin(dec)];

    if numel(raDeg) == 2
        % Two points define their great-circle plane directly; avoid an
        % eigendecomposition, which can introduce endpoint truncation.
        poleVector = cross(U(1,:), U(2,:));
        sinSeparation = norm(poleVector);
        cosSeparation = max(-1, min(1, dot(U(1,:), U(2,:))));
        if sinSeparation < 1e-12
            error('Two coincident or antipodal points do not define a unique great circle.');
        end
        pole = (poleVector ./ sinSeparation).';

        crossTrackDeg = [0; 0];
        RAExtremes = raDeg.';
        DecExtremes = decDeg.';

        separationDeg = atan2d(sinSeparation, cosSeparation);
        alongTrackDeg = [0; separationDeg];
        return
    end

    % Plane through the origin minimizing sum of squared perpendicular
    % vector distances. The eigenvector for the smallest eigenvalue is
    % the great-circle pole.
    [V, D] = eig(U.' * U);
    [~, k] = min(diag(D));
    pole = V(:, k);
    pole = pole / norm(pole);

    % Signed angular distance: asin(dot(point, pole)).
    crossTrackDeg = asind(max(-1, min(1, U * pole)));

    % Project each point onto the fitted plane and normalize.
    P = U - (U * pole) * pole.';
    pNorm = sqrt(sum(P.^2, 2));
    if any(pNorm < 1e-12)
        error('A point projects nearly to zero on the fitted plane.');
    end
    P = P ./ pNorm;

    % Use the normalized mean projected direction as the along-track origin.
    x = sum(P, 1);
    if norm(x) < 1e-12
        error('Could not determine an along-track reference direction.');
    end
    x = x / norm(x);
    y = cross(pole.', x);
    y = y / norm(y);

    % Signed angle from x around the pole. The assumed sector span < pi
    % makes the extrema meaningful without an angle-unwrapping step.
    alongTrackDeg = atan2d(P * y.', P * x.');

    [thetaMin, iMin] = min(alongTrackDeg);
    [thetaMax, iMax] = max(alongTrackDeg);

    % The projected positions of the two along-track extreme points.
    Q = [x*cosd(thetaMin) + y*sind(thetaMin); ...
         x*cosd(thetaMax) + y*sind(thetaMax)];

    RAExtremes= mod(atan2d(Q(:,2), Q(:,1)), 360)';
    DecExtremes= asind(max(-1, min(1, Q(:,3))))';

    % iMin and iMax identify the original points defining the endpoints.
    % Usually the points are passed in increasing time order, at least of streaklet
    % Invert the two extremes if iMin>iMax; that could work in most cases

    if iMax<iMin
        RAExtremes=RAExtremes([2,1]);
        DecExtremes=DecExtremes([2,1]);
    end
end
