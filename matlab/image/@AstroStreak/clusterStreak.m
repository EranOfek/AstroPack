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

N=numel(A);
% build the adjacency matrix first
C=sparse(N,N,false);
dir1=sparse(N,N,0);
dir2=dir1;
for i=1:N
    for j=1:N
        if ~isempty(A(i).RAExtremes) && ~isempty(A(j).RAExtremes) && i~=j && ...
                (A(i).isCollinear(A(j), ...
                 'CrossTolerance',Args.CrossTolerance,...
                 'AngleTolerance',Args.AngleTolerance))
             [C(i,j),dir1(i,j),dir2(i,j)]=A(i).streakletTimeCompatibility(A(j),'SpeedTolerance',.2);
        end
     end
end

StreakCluster=struct('indices',[], ... % N - ref to A(k)
                     'JDbounds',[], ... % 1x2 min and max JD of the two endpoints
                     'RA',[],'Dec',[],... % 2x1 endpoints of the cluster (time ordered: from->to)
                     'directions',[],...  % for each member: +1 like above, -1 opposite, 0 not known (for single streak clusters)
                     'speed',[] ); % arcsec/sec, stored for convenience, could be computed a posteriori 

% build clusters from all streaklets which are compatible or reverse
%  compatible
G=graph(C | C');
componentId = conncomp(G);
ids = unique(componentId);
Nclusters=numel(ids);
for k=1:Nclusters
    StreakCluster(k).indices = find(componentId == ids(k));
end

% now that we have the indices, set all the other properties of each
%  cluster (TODO)
for k=1:Nclusters
end