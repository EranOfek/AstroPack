function plotStreaks(StreakCluster,Args)
%PLOTSTREAKS Summary of this function goes here
%   Detailed explanation goes here
    arguments
        StreakCluster AstroStreak
        Args.LabelStreaklets=false;
        Args.DecTimePlot=false;
    end

    %ncolors=256;
    tt=vertcat(StreakCluster.JDbounds);
    if isempty(tt)
        tt=[0,1];
    end
    tt1=min(tt);
    tt2=max(tt);

    linecolors=colormap(lines);

    ncolors=numel(StreakCluster); linecolors=turbo(ncolors);

    orphans=0;
    noastro=0;

    clf
    hold on
    for j=1:numel(StreakCluster)
        if numel(StreakCluster(j).Streaklet)<2
            orphans=orphans+1;
            if isempty(StreakCluster(j).Streaklet.RAExtremes)
                noastro=noastro+1;
    %             fprintf('orphan cluster %d, streaklet %d has no astrometry\n',...
    %                 j,StreakCluster(j).indices);
            else
                if Args.DecTimePlot
                    plot((StreakCluster(j).Streaklet.JD-tt1)*86400,...
                         StreakCluster(j).Streaklet.DecExtremes,...
                         'r-','LineWidth',2)
                    if Args.LabelStreaklets
                        text(mean((StreakCluster(j).Streaklet.JD-tt1)*86400),...
                             mean(StreakCluster(j).Streaklet.DecExtremes),num2str(j))
                    end
                else
                    plot(StreakCluster(j).Streaklet.RAExtremes,...
                         StreakCluster(j).Streaklet.DecExtremes,...
                         'r-','LineWidth',2)
                    if Args.LabelStreaklets
                        text(mean(StreakCluster(j).Streaklet.RAExtremes),...
                             mean(StreakCluster(j).Streaklet.DecExtremes),num2str(j))
                    end
                end
            end
        else
            for k=1:numel(StreakCluster(j).Streaklet)
                A=StreakCluster(j).Streaklet(k);
                cc=1+(ncolors-1)*(A.JD(1)-tt1)/(tt2-tt1);
                if Args.DecTimePlot
                    plot((A.JD-tt1)*86400,A.DecExtremes,'color',linecolors(j,:))
                    if Args.LabelStreaklets
                        text(mean((A.JD-tt1)*86400),mean(A.DecExtremes),sprintf('%d,%d',j,k))
                    end
                else
                    plot(A.RAExtremes,A.DecExtremes,'color',linecolors(j,:))
                    if Args.LabelStreaklets
                        text(mean(A.RAExtremes),mean(A.DecExtremes),sprintf('%d,%d',j,k))
                    end
                end
                %        plot(A(k).RAExtremes,A(k).DecExtremes,'color',linecolors(round(cc),:))
            end
        end
    end
    hold off
    title(sprintf('%d clusters, %d linked, %d orphans (%d no astrometry)',...
                   numel(StreakCluster),numel(StreakCluster)-orphans,orphans,noastro))
    grid on
end

