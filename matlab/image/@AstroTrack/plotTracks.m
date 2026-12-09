function plotTracks(StreakCluster,Args)
% plot and label all streaklets of an array of AstroTracks, for
% visualization and debugging
    arguments
        StreakCluster AstroTrack
        Args.LabelStreaklets=false;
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
        if numel(StreakCluster(j).Streaklets)<2
            orphans=orphans+1;
            if isempty(StreakCluster(j).Streaklets.RAExtremes)
                noastro=noastro+1;
    %             fprintf('orphan cluster %d, streaklet %d has no astrometry\n',...
    %                 j,StreakCluster(j).indices);
            else
                At=(StreakCluster(j).Streaklets.JD-tt1)*86400;
                AR=StreakCluster(j).Streaklets.RAExtremes;
                AD=StreakCluster(j).Streaklets.DecExtremes;
                LST = celestial.time.lst(StreakCluster(j).Streaklets.JD, deg2rad(Lon),'a').*360;  % deg
                AH=LST-AR;
                % even if the directions of orphans are not set by
                %  clustering, honor them in case they are set at hand
                if StreakCluster(j).Directions(1)<0
                    At=At([2 1]);
                    AR=AR([2 1]);
                    AD=AD([2 1]);
                end
                if Args.DecTimePlot
                    plot(At, AD, 'r-','LineWidth',2)
                    if Args.LabelStreaklets
                        text(mean(At),mean(AD),num2str(j))
                    end
                elseif Args.HADecPlot
                    if Args.RedOrphans
                        plot(AH,AD,'r-','LineWidth',2)
                    else
                        plot(AH,AD,'color',c3)
                        if Args.LabelStreaklets
                            text(mean(AH),mean(AD),sprintf('%d,%d',j,k))
                        end
                    end
                else
                    if Args.RedOrphans
                        plot(AR,AD,'r-','LineWidth',2)
                    else
                        cc=1+(ncolors-1)*(mean(At))/(tt2-tt1)/86400;
                        c3=linecolors(round(cc),:);
                        plot(AR,AD,'color',c3,'LineWidth',2)
                    end
                    if Args.LabelStreaklets
                        text(mean(AR),mean(AD),num2str(j),'color','r')
                    end
                end
            end
        else
            for k=1:numel(StreakCluster(j).Streaklets)
                A=StreakCluster(j).Streaklets(k);
                At=(A.JD-tt1)*86400;
                AR=A.RAExtremes;
                AD=A.DecExtremes;
                LST = celestial.time.lst(A.JD, deg2rad(Lon),'a').*360;  % deg
                AH=LST-AR;
                if StreakCluster(j).Directions(k)<0
                    AR=AR([2 1]);
                    AH=AH([2 1]);
                    AD=AD([2 1]);
                end
                if Args.TimeColor
                    cc=1+(ncolors-1)*(mean(A.JD)-tt1)/(tt2-tt1);
                    c3=linecolors(round(cc),:);
                else
                    c3=linecolors(j,:);
                end
                if Args.DecTimePlot
                    plot(At,AD,'color',c3)
                    if Args.LabelStreaklets
                        text(mean(At),mean(AD),sprintf('%d,%d',j,k))
                    end
                elseif Args.HADecPlot
                    plot(AH,AD,'color',c3)
                    if Args.LabelStreaklets
                        text(mean(AH),mean(AD),sprintf('%d,%d',j,k))
                    end
                else
                    plot(AR,AD,'color',c3)
                    if Args.LabelStreaklets
                        text(mean(AR),mean(AD),sprintf('%d,%d',j,k))
                    end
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

