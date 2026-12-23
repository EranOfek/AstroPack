function [RAext, Decext] = extendCircleArc(RA, Dec, ExtensionAngle)
%extendCircleArc Extend a great-circle arc beyond both endpoints.
%   [RAext, Decext] = imUtil.streaks.extendCircleArc(RA, Dec, ExtensionAngle)
%   returns two points on the great circle through RA(1:2), Dec(1:2): the
%   first is ExtensionAngle degrees before the first input point, and the
%   second is ExtensionAngle degrees beyond the second input point, following
%   the direction along the shorter arc from point 1 to point 2.
%
%   RA and Dec are two-element vectors in degrees. RAext and Decext are
%   two-element row vectors in degrees. Antipodal or coincident input points
%   do not define a unique great-circle track and are rejected.

    validateattributes(RA, {'numeric'}, {'vector', 'numel', 2, 'real', 'finite'});
    validateattributes(Dec, {'numeric'}, {'vector', 'numel', 2, 'real', 'finite'});
    validateattributes(ExtensionAngle, {'numeric'}, {'scalar', 'real', 'finite'});

    RA = double(RA(:).');
    Dec = double(Dec(:).');

    if any(Dec < -90 | Dec > 90)
        error('Declination values must be in the range [-90, 90] degrees.');
    end
    
    if ExtensionAngle~=0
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
        
        if sinOmega < 1e-12
            if cosOmega < 0
                error('Antipodal endpoints do not define a unique great-circle arc.');
            else
                error('Coincident endpoints do not define a unique great-circle track.');
            end
        end
        
        omega = atan2(sinOmega, cosOmega);
        pole = c ./ sinOmega;
        
        % Rotate both endpoint positions along the oriented great circle. Negative
        % rotation from u1 extends before the first point; rotation beyond omega
        % extends beyond the second point.
        extensionRad = deg2rad(ExtensionAngle);
        theta = [-extensionRad, omega + extensionRad];
        points = u1 .* cos(theta) + cross(pole, u1) .* sin(theta);
        
        RAext = mod(atan2d(points(2,:), points(1,:)), 360);
        Decext = asind(max(-1, min(1, points(3,:))));
    else
        RAext = RA;
        DecExt = Dec;
    end
end
