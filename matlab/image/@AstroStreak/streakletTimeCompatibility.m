function [compatible,dir1,dir2] = streakletTimeCompatibility(A1,A2,Args)
% Check whether A2 is time-compatible with A1, assuming the streaklets are
% already known to be nearly collinear. A1 is the reference streaklet, so
% this test is intentionally not required to be symmetric.
%
% dir1/dir2 are +1 when endpoint 1 precedes endpoint 2 in time, -1 for the
% opposite traversal, and 0 when directions are ambiguous or incompatible.
%
% Args.SpeedTolerance is the fractional displacement tolerance. Args.TimeJitter
% is the maximum timestamp error, in days.
    arguments
        A1 AstroStreak
        A2 AstroStreak
        Args.SpeedTolerance (1,1) double = 0.2
        Args.Update (1,1) logical = false
        Args.TimeJitter (1,1) double = 50/86400000
    end

    compatible = false;
    dir1 = 0;
    dir2 = 0;

    RAD = 180/pi;
    [~,alongFromA1Start,~,~] = imUtil.streaks.crossTrackAngularDistance( ...
        A1.RAExtremes/RAD, A1.DecExtremes/RAD, ...
        A2.RAExtremes/RAD, A2.DecExtremes/RAD);
    alongFromA1Start = alongFromA1Start(:).';

    % Angular length along the reference great circle, in radians.
    [~,~,alongFromA1End,~] = imUtil.streaks.crossTrackAngularDistance( ...
        A1.RAExtremes/RAD, A1.DecExtremes/RAD, ...
        A1.RAExtremes/RAD, A1.DecExtremes/RAD);
    arcLength = abs(alongFromA1Start(1) - alongFromA1End(1));
    if ~isfinite(arcLength) || arcLength == 0
        return
    end

    edge1 = false(1,2);
    edge2 = false(1,2);
    if ~isempty(A1.IsEdge), edge1 = logical(A1.IsEdge(:).'); end
    if ~isempty(A2.IsEdge), edge2 = logical(A2.IsEdge(:).'); end

    % One row per endpoint-direction assignment: all four permutations.
    directions = [ 1  1;  1 -1; -1  1; -1 -1];
    passed = false(1,4);
    residualScore = inf(1,4);
    sameEndpointTimes = false(1,4);

    for i = 1:4
        d1 = directions(i,1);
        d2 = directions(i,2);
        [speed1,t1] = A1.computeAngSpeed(d1);
        [~,t2] = A2.computeAngSpeed(d2);
        omega = speed1 * 86400/(3600*RAD); % signed rad/day
        t1 = t1(:).';
        t2 = t2(:).';

        if ~isfinite(omega) || omega == 0 || numel(t1) ~= 2 || ...
                numel(t2) ~= 2 || any(~isfinite(t1)) || any(~isfinite(t2))
            continue
        end

        if d1 > 0, idx1 = [1 2]; else, idx1 = [2 1]; end
        if d2 > 0, idx2 = [1 2]; else, idx2 = [2 1]; end
        xStart1 = 0;
        if d1 < 0, xStart1 = arcLength; end

        candidateResidual = zeros(1,2);
        candidatePass = true;
        for endpoint = 1:2
            i1 = idx1(endpoint);
            i2 = idx2(endpoint);
            dt = t2(i2) - t1(i1);
            predicted = xStart1 + omega*dt;
            % Projected coordinate increases from endpoint 1 to endpoint 2
            % of A1. Convert residual to the direction of travel so that
            % positive means faster/farther and negative means slower/shorter.
            r = sign(omega) * (alongFromA1Start(i2) - predicted);
            candidateResidual(endpoint) = r;

            % Symmetric tolerance in travel coordinates. The absolute time
            % interval avoids inverted bounds for negative time differences.
            allowance = Args.SpeedTolerance * abs(omega) * ...
                (abs(dt) + Args.TimeJitter);

            % A clipped first endpoint of A2 removes the slow-side bound;
            % a clipped second endpoint removes the fast-side bound. If A1
            % is clipped, its measured speed is a lower bound, so relax the
            % fast-side bound for either endpoint.
            if endpoint == 1
                lowerOK = r > -allowance || edge2(i2);
                upperOK = r <  allowance || any(edge1);
            else
                lowerOK = r > -allowance;
                upperOK = r <  allowance || any(edge1) || edge2(i2);
            end
            candidatePass = candidatePass && lowerOK && upperOK;
        end

        passed(i) = candidatePass;
        residualScore(i) = sum(abs(candidateResidual));
        sameEndpointTimes(i) = abs(t2(idx2(1))-t1(idx1(1))) < 2*Args.TimeJitter && ...
            abs(t2(idx2(2))-t1(idx1(2))) < 2*Args.TimeJitter;
    end

    compatible = any(passed);
    if ~compatible
        return
    end

    % Multiple valid assignments with matching endpoint times are ambiguous.
    if sum(passed) > 1 && any(passed & sameEndpointTimes)
        if Args.Update
            % Do not overwrite speed/time properties when direction is unknown.
        end
        return
    end

    % Select the best only among assignments which passed the endpoint tests.
    passingScores = residualScore;
    passingScores(~passed) = inf;
    [~,k] = min(passingScores);
    dir1 = directions(k,1);
    dir2 = directions(k,2);

    if Args.Update
        A1.setAngSpeed(dir1);
        A2.setAngSpeed(dir2);
    end
end
