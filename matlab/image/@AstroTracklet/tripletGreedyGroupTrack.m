function [StreakCluster] = tripletGreedyGroupTrack(A,C,Args)
% cluster together a set of streaklets, reconstructing a set of streaks,
%  using a greedy algorithm (first found, not best match)
% Differently than greedyGroupTrack, the binary compatibility between
%  tracklets is supposed to have already been computed (like by clusterTrack),
%  and is given. This method bases clustering on maintaining a low cross
%  track deviation when new tracklets are attached to an existing cluster,
%  and seeds clusters initially with three tracklets. This is expected to
%  decrease significantly the occurrence of misaligned tracklets joining
%  unreated tracks and lumping them ina single cluster
%
%
% Input:
%     array of AstroTracklet
%
% Optional key-values:
%     CrossTolerance - max cross-track angular distance, degrees, [0.01]
%     AngleTolerance - max angle between great circles, degrees [0.5]
%     SpeedTolerance - fractional speed estimaton tolerance [0.2]
%     Update - update speeds and JD extremes if possible [false]
%     TimeJitter - in days; timestamp tolerance [50ms]
%
% Output:
%
%   StreakCluster - array of AstroTrack (clusters of AstroTracklets)
%
%  Note: input tracklets of no extent (empty or identical ExtentIndices),
%   or without astrometry (no RA) are skipped and not included in any
%   cluster

arguments
    A AstroTracklet
    C logical
    Args.InitialCluster AstroTrack = AstroTrack.empty(0,1);
    Args.CrossTolerance (1,1) double = 0.01; % max cross-track angular distance, degrees
    Args.AngleTolerance (1,1) double = 0.5; % max angle between great circles, degrees
    Args.SpeedTolerance (1,1) double = 0.2; % fractional tolerance
    Args.Update (1,1) logical = false; % update speeds and JD extremes if possible
    Args.TimeJitter (1,1) double = 50/86400000; % days; timestamp tolerance
end

StreakCluster=Args.InitialCluster;

NA=numel(A);
if any(size(C)~=[NA,NA])
    error('the adjacence matrix should have size %dx%d',NA,NA)
end

% outline of the method:
%
% find the first triplet, or abort if none is found
%  - take the first streaklet which is connected to a second one
%  - take the first streaklet connected to the second, or abort if it has
%      none and pass to the next connected
%  - alternatively, check if the first streaklet is connected to two other,
%    and take that triplet
% once the linked triplet is found, fit the mean circle and check if its
%  cross-track is below threshold
% If it is, scan all the remaining streaklets connected to any of the three,
%  members and check if they fall within the cross track threshold on it.
%  If so, attach them to the cluster, and remove them from the pool
% If it is not, go back one or two steps and look for another triplet
% Once all pool is checked, and each streaklet of it has either been
%  attached to the first cluster or left out, repeat from the beginning
%
% Note that tracklets which are not attachable to any of the former
%  triplet-seeded are left out; they may either be connected in couples,
%  or multiply connected among themselves but not acceptably. 
%
% Create clusters with wo members for all those which are just connected
%  one with the other and nothing more: the connectivity matrix says that
%  they are already colinear and time compatible, there is no need to
%  fit a great circle.
%  Create also single tracklet clusters for the complete orphans.
%
% What is left out (interonnected streaklets from which no triplet can be
%  extracted) is returned as a separate output array, and so their residual
%  adjacence matrix. It would not be sensible to lump them in additional clusters
%  according to a different method

Nclusters=numel(StreakCluster);
for k=1:numel(A)
    if ~isempty(A(k).RA) && ~isempty(A(k).ExtentIndices) && ...
         A(k).ExtentIndices(2)>A(k).ExtentIndices(1)
        % test if this streak is compatible with an existing cluster. Note
        %  that these are "first found" criteria, not "best match"
        found=false;
        for j=1:Nclusters
            if ~isempty(A(k).RAExtremes)

            end
            
            if found
                % add the streaklet A(k) to the existing cluster
                StreakCluster(j).Streaklets = [StreakCluster(j).Streaklets, A(k)];
                % new fit to great circle to find Ra, Dec extremes
                StreakCluster(j).fitGreatCircleArc
                break
            end
        end
    end
    if ~found
        % assign it to a new cluster
        if ~isempty(A(k).RAExtremes)
            Nclusters=Nclusters+1;
            StreakCluster(Nclusters)=AstroTrack(A(k));
        end
    end
end

