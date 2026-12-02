function StreakCluster = clusterStreak(A,Args)
% cluster together a set streaklets, reconstructing a set of streaks
%
% Output:
%
% StreakCluster=struct('indices',[], ... % N - ref to A(k)
%                      'JDbounds',[], ... % 1x2 min and max JD of the two endpoints
%                      'RA',[],'Dec',[],... % 2x1 endpoints of the cluster (time ordered: from->to)
%                      'directions',[],...  % for each member: +1 like above, -1 opposite, 0 not known (for single streak clusters)
%                      'speed',[] ); % arcsec/sec, stored for convenience, could be computed a posteriori
%
% Optional key-values:
%     CrossTolerance - max cross-track angular distance, degrees, [0.01]
%     AngleTolerance - max angle between great circles, degrees [0.5]
%     SpeedTolerance - fractional speed estimaton tolerance [0.2]
%     Update - update speeds and JD extremes if possible [false]
%     TimeJitter - in days; timestamp tolerance [50ms]

    arguments
        A AstroStreak
        Args.CrossTolerance (1,1) double = 0.01; % max cross-track angular distance, degrees
        Args.AngleTolerance (1,1) double = 0.5; % max angle between great circles, degrees
        Args.SpeedTolerance (1,1) double = 0.2; % fractional tolerance
        Args.Update (1,1) logical = false; % update speeds and JD extremes if possible
        Args.TimeJitter (1,1) double = 50/86400000; % days; timestamp tolerance
    end

RAD=180/pi;


StreakCluster=struct('indices',[], ... % N - ref to A(k)
                     'JDbounds',[], ... % 1x2 min and max JD of the two endpoints
                     'RA',[],'Dec',[],... % 2x1 endpoints of the cluster (time ordered: from->to)
                     'directions',[],...  % for each member: +1 like above, -1 opposite, 0 not known (for single streak clusters)
                     'speed',[] ); % arcsec/sec, stored for convenience, could be computed a posteriori 
Nclusters=0;
for i=1:numel(A)
    % check if we already have this index in a cluster; if no, initialize a
    %  new one
    if ~any([StreakCluster.indices]==i)
        Nclusters=Nclusters+1;
        StreakCluster(Nclusters).indices=i;
        StreakCluster(Nclusters).directions=0;
    end
    % now check compatibility with all pairs
    for j=1:numel(A)
        % if A(i) is collinear and time compatible with A(j), search if any
        %  existing cluster contains already the index i, and attach j to
        %  them. Avoid checking the compatibility of a streaklet with
        %  itself, and skip streaklets without RA,DecExtremes, (bad 
        %  astrometry or bad fit)
        if ~isempty(A(i).RAExtremes) && ~isempty(A(j).RAExtremes) && i~=j && ...
                A(i).isCollinear(A(j), ...
                'CrossTolerance',Args.CrossTolerance,...
                'AngleTolerance',Args.AngleTolerance)
            [compatible,dir1,dir2]=A(i).streakletTimeCompatibility(A(j),'SpeedTolerance',.2);
            if compatible
                for k=1:Nclusters
                    if any(StreakCluster(k).indices==i) && ~any(StreakCluster(k).indices==j)
                        StreakCluster(k).indices=[StreakCluster(k).indices,j];
                        StreakCluster(k).directions=[StreakCluster(k).directions,dir2];
                        break
                    end
                end
            end
        end
    end
end

% now that we have the indices, set all the other properties of each
%  cluster (TODO)
for k=1:Nclusters
end