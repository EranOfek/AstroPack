function [StreakCluster,indices,Orphans] = tripletGreedyGroupTrack(A,C,Args)
% cluster together a set of streaklets, reconstructing a set of streaks,
%  using a greedy algorithm (first found, not best match)
% Differently than greedyGroupTrack, the binary compatibility between
%  tracklets is supposed to have already been computed (like by clusterTrack),
%  and is given. This method bases clustering on maintaining a low cross
%  track deviation when new tracklets are attached to an existing cluster,
%  and seeds clusters initially with three tracklets. This is expected to
%  decrease significantly the occurrence of misaligned tracklets joining
%  unreated tracks and lumping them in a single cluster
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
    Args.CrossTolerance (1,1) double = 5/3600; % max cross-track angular distance, degrees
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

pool= A.hasAstrometry & A.hasExtent;
% probably we want that C is symmetrical (nondirected graph), so that
%  we can indifferently sum on either dimension
nneigh=sum(C,1);
maybetriplets=true;
indices={};

while maybetriplets
    % search the next candidate triplet. To make things easy, start from a
    % tracklet which has two neighbors or more
    a1=find(nneigh>=2 & pool);
    for i1=a1
        found=false;
        Nclusters=numel(StreakCluster);
        c1=find(C(i1,:) & pool & pool(i1));
        % i1 may have already been removed from a1 by a previous step
        for i2=c1
            for i3=c1(c1~=i2)
                RA=[A(i1).RAExtremes,A(i2).RAExtremes,A(i3).RAExtremes];
                Dec=[A(i1).DecExtremes,A(i2).DecExtremes,A(i3).DecExtremes];
                [~, crosstrack] = imUtil.streaks.fitGreatCircle(RA, Dec);
                if max(abs(crosstrack))<Args.CrossTolerance
                    found=true;
                    break
                end
            end
            if found
                break
            end
        end
        if found
            fprintf('suitable triplet found: {%d,%d,%d}\n',i1,i2,i3);
            % exclude what found from pool
            pool([i1,i2,i3])=false;
            % make a cluster with these three and try to add more
            %  from the pool
            Nclusters=Nclusters+1;
            StreakCluster(Nclusters).Streaklets = A([i1,i2,i3]);
            indices{Nclusters}=[i1,i2,i3];
            for ia=find(pool)
                RA=[StreakCluster(Nclusters).Streaklets.RAExtremes,A(ia).RAExtremes];
                Dec=[StreakCluster(Nclusters).Streaklets.DecExtremes,A(ia).DecExtremes];
                [~, crosstrack] = imUtil.streaks.fitGreatCircle(RA, Dec);
                if max(abs(crosstrack))<Args.CrossTolerance
                    % add this tracklet to the cluster
                    StreakCluster(Nclusters).Streaklets=...
                        [StreakCluster(Nclusters).Streaklets,A(ia)];
                    pool(ia)=false;
                    fprintf(' %d',ia);
                    indices{Nclusters} = [indices{Nclusters},ia];
                end
            end
            fprintf('   total of %d tracklets clustered\n',...
                numel(StreakCluster(Nclusters).Streaklets));
            % fit all together to populate the remaining AstroTrack fields
            StreakCluster(Nclusters).fitGreatCircleArc
        end
    end
    
    % at this point, we should have exhausted the check for tiplets
    maybetriplets=false;
    
    % if there is no tracklet with at least two neighbors, try those which
    % have only one, and check the neighbors of the neighbor
    
end

fprintf('%d triplet-seeded clusters found\n',Nclusters);

% now append all clusters which have only two members. The information in C
% is sufficient without testinng further for triplets

% what is still in pool are the orphans
Orphans=A(pool);