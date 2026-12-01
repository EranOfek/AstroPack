function [compatible,dir1,dir2] = streakletTimeCompatibility(A1,A2,Args)
% check if a couple of streaklets are time compatible, in the sense that
%  their time stamps and extents are such that they are sampled from
%  the same trajectory. For that, it has to be possible to define a signed
%  speed for at least one of the two streaklets; which is possible if they
%  don't have edge extremes.
% Near collinearity of A1 and A2 is assumed, and is not checked by this
%  function.
% If a speed cannot be defined for either streaklet, declare them
%  compatible in the following cases:
%  - their calpha track spans overlap and their time spans overlap
%  - ...
% Corrects in place the streaklets A1 and A2, if they were found
%  compatible, that is objects in which the speed is updated, the time extent
%  JD is corrected for rolling shutter effects, if 'Update' is true
%
% A1 is the reference streaklet. This test is intentionally not required to
% be symmetric. The returned directions are +1 if endpoint 1 precedes endpoint
% 2 in time, -1 for the reverse, and 0 if direction is ambiguous or incompatible.
    arguments
        A1 AstroStreak
        A2 AstroStreak
        Args.SpeedTolerance (1,1) double = 0.2; % fractional tolerance
        Args.Update (1,1) logical = false; % update speeds and JD extremes if possible
        Args.TimeJitter (1,1) double = 50/86400000; % days; timestamp tolerance
    end

    compatible = false;
    dir1 = 0;
    dir2 = 0;
    RAD = 180/pi;

    % Project the two A2 endpoints onto the great circle defined by A1.
    [~,calpha2] = imUtil.streaks.crossTrackAngularDistance( ...
        A1.RAExtremes/RAD, A1.DecExtremes/RAD, ...
        A2.RAExtremes/RAD, A2.DecExtremes/RAD);
    calpha2 = calpha2(:).';

    % The reference arc has coordinates 0 and l1 along its great circle.
    l1 = celestial.coo.sphere_dist_fast( ...
        A1.RAExtremes(1)/RAD, A1.DecExtremes(1)/RAD, ...
        A1.RAExtremes(2)/RAD, A1.DecExtremes(2)/RAD);
    if ~isfinite(l1) || l1 <= 0 || numel(calpha2) ~= 2 || any(~isfinite(calpha2))
        return
    end
    calpha1 = [0 l1];

    % Edge flags refer to spatial endpoints (not temporal start/end).
    f1 = false(1,2);
    f2 = false(1,2);
    if ~isempty(A1.IsEdge), f1 = logical(A1.IsEdge(:).'); end
    if ~isempty(A2.IsEdge), f2 = logical(A2.IsEdge(:).'); end
    if numel(f1) ~= 2 || numel(f2) ~= 2
        error('AstroStreak:IsEdgeSize','IsEdge must contain two endpoint flags.');
    end

    % Four possible temporal endpoint assignments, as in the draft
    % trackletclustering.lyx: (1->2 or 2->1) in A1 x (1->2 or 2->1) in A2.
    d1 = [1  1 -1 -1];
    d2 = [1 -1  1 -1];
    passed = false(1,4);
    score = inf(1,4);
    sameEndpointTimes = false(1,4);

    for k = 1:4
        % computeAngSpeed returns times for each endpoint in original spatial
        % order. Its direction selects which exposure boundary belongs to it.
        [speed1,t1] = A1.computeAngSpeed(d1(k));
        [~,t2] = A2.computeAngSpeed(d2(k));
        t1 = t1(:).';
        t2 = t2(:).';
        if ~isfinite(speed1) || numel(t1) ~= 2 || numel(t2) ~= 2 || ...
                any(~isfinite(t1)) || any(~isfinite(t2))
            continue
        end

        % Signed speed is converted to a positive speed in the candidate
        % direction. Travel coordinates likewise increase in that direction.
        omega = abs(speed1) * (3600*RAD); % rad/sec -> rad/day
        if ~isfinite(omega) || omega <= 0
            continue
        end
        if d1(k) > 0
            idx1 = [1 2];
            origin1 = calpha1(1);
        else
            idx1 = [2 1];
            origin1 = calpha1(2);
        end
        if d2(k) > 0
            idx2 = [1 2];
        else
            idx2 = [2 1];
        end
        % Coordinates along the A1 travel direction, zeroed at A1's temporal start.
        q1 = d1(k) .* (calpha1 - origin1);
        q2 = d1(k) .* (calpha2 - origin1);

        residual = zeros(1,2);
        ok = true;
        for endpoint = 1:2
            i1 = idx1(endpoint);
            i2 = idx2(endpoint);
            dt = t2(i2) - t1(i1);
            delta = q2(i2) - q1(i1) - omega*dt;

            % For negative time offsets the raw residual reverses sign. Orient
            % it along time so negative always means slower/shorter and positive
            % means faster/longer. The absolute interval prevents inverted bounds.
            timeSign = sign(dt);
            if timeSign == 0, timeSign = 1; end
            residual(endpoint) = timeSign * delta;
            allowance = Args.SpeedTolerance * omega * (abs(dt) + Args.TimeJitter);

            % Edge handling follows the draft algorithm: an edge on A1 makes
            % its estimated speed a lower bound (remove the fast-side bound).
            % An edge at A2's temporal start removes the slow-side bound there;
            % an edge at its temporal end removes the fast-side bound there.
            lowerOK = residual(endpoint) > -allowance;
            upperOK = residual(endpoint) <  allowance || any(f1);
            if endpoint == 1 && f2(i2)
                lowerOK = true;
            elseif endpoint == 2 && f2(i2)
                upperOK = true;
            end
            ok = ok && lowerOK && upperOK;
        end

        passed(k) = ok;
        score(k) = sum(abs(residual));
        sameEndpointTimes(k) = ...
            abs(t2(idx2(1))-t1(idx1(1))) < 2*Args.TimeJitter && ...
            abs(t2(idx2(2))-t1(idx1(2))) < 2*Args.TimeJitter;
    end

    compatible = any(passed);
    if ~compatible
        return
    end

    % If multiple permutations pass and corresponding endpoint times are
    % nearly identical, direction cannot be resolved from these streaklets.
    if nnz(passed) > 1 && any(passed & sameEndpointTimes)
        return
    end

    % If more than one assignment passes, choose the one with the smallest
    % endpoint residuals, as described in the tex.
    score(~passed) = inf;
    [~,k] = min(score);
    dir1 = d1(k);
    dir2 = d2(k);

    if Args.Update
        % update in place
        A1.setAngSpeed(dir1)
        A2.setAngSpeed(dir2)
    end
end
