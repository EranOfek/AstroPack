function [StreakCluster] = greedyGroupTrack(A,Args)
% cluster together a set of streaklets, reconstructing a set of streaks,
%  using a greedy algorithm (first found, not best match)
%
% testing criteria:
% collinearity (rather than assuming RA,Dec linearity, which is
%  wrong for large spans on the sphere, use the distance of
%  the new streak point from the greater circle defined by the
%  extremes of the cluster)

% time compatibility: relative linear separation compatible:
%  distance of the streak extremes from the cluster extremes
%  compatible with mean cluster speed and direction (if known);
%  if not, test all combinations; if the speed of the cluster is unknown
%  infer the speed of the streak, and if that is unknown too
%  (IsEdge) use only colinearity

% discriminating different cases: new streak from an epoch
%  already in cluster or not, with or without edge points
% all could be relaxed for weaker streaks (not done yet)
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
    Args.InitialCluster AstroTrack = AstroTrack.empty(0,1);
    Args.CrossTolerance (1,1) double = 0.01; % max cross-track angular distance, degrees
    Args.AngleTolerance (1,1) double = 0.5; % max angle between great circles, degrees
    Args.SpeedTolerance (1,1) double = 0.2; % fractional tolerance
    Args.Update (1,1) logical = false; % update speeds and JD extremes if possible
    Args.TimeJitter (1,1) double = 50/86400000; % days; timestamp tolerance
end

StreakCluster=Args.InitialCluster;

Nclusters=numel(StreakCluster);
for k=1:numel(A)
    if ~isempty(A(k).RA) && ~isempty(A(k).ExtentIndices) && ...
         A(k).ExtentIndices(2)>A(k).ExtentIndices(1)
        % test if this streak is compatible with an existing cluster. Note
        %  that these are "first found" criteria, not "best match"
        found=false;
        for j=1:Nclusters
            if ~isempty(A(k).RAExtremes)
                collinear=A(k).isCollinear([StreakCluster(j).RA; ...
                                        StreakCluster(j).Dec], ...
                                       'CrossTolerance',Args.CrossTolerance, ...
                                       'AngleTolerance',Args.AngleTolerance);
            else
                % skip, if it has no RAExtremes (this excludes,
                % rightly, streaklets with a single acceptable point)
                break
            end
            
            % check if compatible with any of the members of cluster j
            if collinear
                compatible=false;
                for A2=StreakCluster(j).Streaklets
                    compatible = compatible || ...
                        A2.timeCompatibility(A(k),...
                        'SpeedTolerance',Args.SpeedTolerance, ...
                        'TimeJitter',Args.TimeJitter,...
                        'Update',Args.Update);
                end
            end
            found=collinear && compatible;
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

