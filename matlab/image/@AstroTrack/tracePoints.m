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
        M=[0,cumsum(npoints)];
        trace(j).RA=nan(1,M(end));
        trace(j).Dec=nan(1,M(end));
        trace(j).Flux=nan(1,M(end));
        trace(j).Tbounds=nan(2,M(end));
        trace(j).alongTrack=nan(1,M(end));
        trace(j).crossTrack=nan(1,M(end));
        for k=1:N
            A=StreakCluster(j).Streaklets(k);
            if ~isempty(A.ExtentIndices) && ~isempty(A.RA)
                ipoints=M(k)+(1:npoints(k));
                apoints=A.ExtentIndices(1)-1 +...
                    find(A.Acceptable(A.ExtentIndices(1):A.ExtentIndices(2)));
                trace(j).RA(ipoints)=A.RA(apoints);
                trace(j).Dec(ipoints)=A.Dec(apoints);
                trace(j).Flux(ipoints)=A.SliceFlux(apoints);
                if ~isempty(A.Tbounds)
                    trace(j).Tbounds(:,ipoints)=A.Tbounds(:,apoints);
                else
                    trace(j).Tbounds(1,ipoints)=A.JD(1);
                    trace(j).Tbounds(2,ipoints)=A.JD(2);
                end
            end
        end
        if numel(find(~isnan(trace(j).RA)))>1
            [~,trace(j).crossTrack,~,~,trace(j).alongTrack]=...
                       imUtil.streaks.fitGreatCircle(trace(j).RA,trace(j).Dec);
        end
        % sort all data in order of increasing mean Tbound
        [~,q] = sort(trace(j).Tbounds(1,:)+trace(j).Tbounds(2,:));
        trace(j).RA = trace(j).RA(q);
        trace(j).Dec = trace(j).Dec(q);
        trace(j).Flux = trace(j).Flux(q);
        trace(j).Tbounds = trace(j).Tbounds(:,q);
        trace(j).alongTrack = trace(j).alongTrack(q)';
        trace(j).crossTrack = trace(j).crossTrack(q)';
    end

end

