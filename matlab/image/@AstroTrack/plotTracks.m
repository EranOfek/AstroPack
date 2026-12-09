function plotTracks(StreakCluster,Args)
% plot and label all streaklets of an array of AstroTracks, for
% visualization and debugging
    arguments
        StreakCluster AstroTrack
        Args.LabelTracklets=false;
        Args.DecTimePlot=false;
        Args.HADecPlot=false;
        Args.TimeColor=false;
        Args.RedOrphans = true;
    end

    Lon=35.0407331; % for Neot Smadar; consider changing

    %ncolors=256;
    tt=[StreakCluster.JDbounds];
    if isempty(tt)
        tt=[0,1];
    end
    tt1=min(tt);
    tt2=max(tt);

    if Args.TimeColor
        ncolors=256;
        linecolors=turbo(ncolors);
    else
        ncolors=numel(StreakCluster);
        linecolors=lines(ncolors);
    end

    orphans=0;
    noastro=0;

    clf
    hold on
    for j=1:numel(StreakCluster)
        N=numel(StreakCluster(j).Streaklets);
        if N==1
            orphans=orphans+1;
            if isempty(StreakCluster(j).Streaklets(1).RAExtremes)
                noastro=noastro+1;
                %             fprintf('orphan cluster %d, streaklet %d has no astrometry\n',...
                %                 j,StreakCluster(j).indices);
                break
            end
        end
        for k=1:N
            A=StreakCluster(j).Streaklets(k);
            if ~isempty(A.JDExtremes)
                TT=A.JDExtremes;
            else
                TT=A.JD;
            end
            At=(TT-tt1)*86400;
            AR=A.RAExtremes;
            AD=A.DecExtremes;
            if StreakCluster(j).Directions(k)<0
                %At=At([2 1]);
                AR=AR([2 1]);
                %AH=AH([2 1]);
                AD=AD([2 1]);
            end
            LST = celestial.time.lst(TT, deg2rad(Lon),'a').*360;  % deg
            AH=LST-AR;
            if Args.TimeColor
                cc=1+(ncolors-1)*(mean(TT)-tt1)/(tt2-tt1);
                c3=linecolors(round(cc),:);
            else
                c3=linecolors(j,:);
            end
            if Args.DecTimePlot
                if N==1 && Args.RedOrphans
                    plot(At,AD,'r-','LineWidth',2)
                else
                    plot(At,AD,'color',c3)
                end
                if Args.LabelTracklets
                    text(mean(At),mean(AD),sprintf('%d,%d',j,k))
                end
            elseif Args.HADecPlot
                if N==1 && Args.RedOrphans
                    plot(AH,AD,'r-','LineWidth',2)
                else
                    plot(AH,AD,'color',c3)
                end
                if Args.LabelTracklets
                    text(mean(AH),mean(AD),sprintf('%d,%d',j,k))
                end
            else
                if N==1 && Args.RedOrphans
                    plot(AR,AD,'r-','LineWidth',2)
                else
                    plot(AR,AD,'color',c3)
                end
                if Args.LabelTracklets
                    text(mean(AR),mean(AD),sprintf('%d,%d',j,k))
                end
            end
        end
    end
    hold off
    title(sprintf('%d clusters, %d linked, %d orphans (%d no astrometry)',...
                   numel(StreakCluster),numel(StreakCluster)-orphans,orphans,noastro))
    if Args.DecTimePlot
        xlabel('time')
    elseif Args.HADecPlot
        xlabel('\circHA')
    else
        xlabel('\circRA')
    end
    ylabel('\circDec')

    grid on
end

