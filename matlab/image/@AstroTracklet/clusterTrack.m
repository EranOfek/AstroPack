function [StreakCluster,C,indices] = clusterTrack(A,Args)
% cluster together a set of streaklets, reconstructing a set of streaks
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
%     DirectedGraph - if true, use asymmetric adjacency matrix [false]
%
% Output:
%
%   StreakCluster - array of AstroTrack (clusters of AstroTracklets)
%       C         - compatibility (graph adjacency) matrix

arguments
    A AstroTracklet
    Args.CrossTolerance (1,1) double = 10/3600; % max cross-track angular distance, degrees
    Args.AngleTolerance (1,1) double = 0.5; % max angle between great circles, degrees
    Args.SpeedTolerance (1,1) double = 0.2; % fractional tolerance
    Args.Update (1,1) logical = false; % update speeds and JD extremes if possible
    Args.TimeJitter (1,1) double = 50/86400000; % days; timestamp tolerance
    Args.DirectedGraph (1,1) logical = false; % nonsymmetric adjacency
    % Args.MinConnectivity = 1;
end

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
             [C(i,j),dir1(i,j),dir2(i,j)]=A(i).timeCompatibility(A(j),...
                 'SpeedTolerance',Args.SpeedTolerance);
        end
     end
end

% remove from C connections between nodes with few connections. Not really
%  viable
% f=sum(C,2)<Args.MinConnectivity;
% for i=find(f)
%     C(i,:)=false;
%     C(:,i)=false;
% end

% build clusters from all streaklets which are compatible or reverse
%  compatible
if Args.DirectedGraph
    G=digraph(C);
else
    G=graph(C | C');
end

componentId = conncomp(G);
ids = unique(componentId);
Nclusters=numel(ids);
StreakCluster=AstroTrack.empty(0,Nclusters);
indices=cell(1,Nclusters);
for k=1:Nclusters
    indices{k}=find(componentId == ids(k));
    % (AstroTrack's creator called this way also populates various properties)
    StreakCluster(k) = AstroTrack(A(indices{k}));
end
