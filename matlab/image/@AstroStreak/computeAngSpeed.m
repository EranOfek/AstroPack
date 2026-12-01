function [speed,JDExtremes]=computeAngSpeed(A,direction)
% Compute the signed angular speed (arcsec/sec) and the time of each
% endpoint, in the original endpoint order. Positive direction means that
% endpoint 1 precedes endpoint 2 in time; negative means the reverse.
%
% Values are returned but not assigned to A. Edge endpoints still yield a
% bounded estimate; callers must account for clipping.
    RAD = 180/pi;

    Y = A.Y(A.ExtentIndices);
    if direction == 0 || isnan(direction)
        JDExtremes = [NaN,NaN];
    elseif direction > 0
        JDExtremes = [...
            imUtil.image.rollingShutterTime(A.JD(1),Y(1)+A.Yoffset),...
            imUtil.image.rollingShutterTime(A.JD(2),Y(2)+A.Yoffset) ];
    else
        JDExtremes = [...
            imUtil.image.rollingShutterTime(A.JD(2),Y(1)+A.Yoffset),...
            imUtil.image.rollingShutterTime(A.JD(1),Y(2)+A.Yoffset) ];
    end

    % Preserve the sign of endpoint-order time difference: this makes the
    % speed positive for endpoint 1 -> endpoint 2 and negative otherwise.
    dt = diff(JDExtremes)*86400;
    speed = celestial.coo.sphere_dist_fast( ...
        A.RAExtremes(1)/RAD, A.DecExtremes(1)/RAD, ...
        A.RAExtremes(2)/RAD, A.DecExtremes(2)/RAD) * RAD*3600/dt;
end
