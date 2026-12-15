function trace = tracePoints(StreakCluster)
% retuns a structure with Ra, Dec, Flux, Tbounds vectors of all Tracklets
%  in the track

    trace=struct('RA',[],'Dec',[],'Flux',[],'Tbounds',[]);
    
    for j=1:numel(StreakCluster)
        N=numel(StreakCluster(j).Streaklets);
        npoints=zeros(1,N);
        for k=1:N
            A=StreakCluster(j).Streaklets(k);
            if ~isempty(A.ExtentIndices)
                npoints(k)=numel(find(A.Acceptable(A.ExtentIndices(1):A.ExtentIndices(2))));
            end
        end
        M=[0,cumsum(npoints(1:N-1))];
        trace(j).RA=nan(1,M(end));
        trace(j).Dec=nan(1,M(end));
        trace(j).Flux=nan(1,M(end));
        trace(j).Tbounds=nan(2,M(end));
        for k=1:N
            A=StreakCluster(j).Streaklets(k);
            ipoints=M(k)+(1:npoints(k));
            apoints=A.ExtentIndices(1)-1 +...
                  find(A.Acceptable(A.ExtentIndices(1):A.ExtentIndices(2)));
            trace(j).RA(ipoints)=A.RA(apoints);
            trace(j).Dec(ipoints)=A.Dec(apoints);
            trace(j).Flux(ipoints)=A.SliceFlux(apoints);
            trace(j).Tbounds(:,ipoints)=A.Tbounds(:,apoints);
        end
    end

end

