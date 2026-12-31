function plotTracklets(A,Args)

arguments
    A AstroTracklet
    Args.LabelStreaks logical = true;
    Args.PlotExtremes logical = false;
end

tt=vertcat(A.JD);
if isempty(tt)
    tt=[0,1];
end
tt1=min(tt);
tt2=max(tt);

ncolors=256;
linecolors=turbo(ncolors);

clf; hold on
for i=1:numel(A)
    if ~isempty(A(i).ExtentIndices) && ~isempty(A(i).RA)
        acc=A(i).ExtentIndices(1):A(i).ExtentIndices(end);
        RA=A(i).RA(acc);
        Dec=A(i).Dec(acc);
        cc=1+(ncolors-1)*(mean(A(i).JD)-tt1)/(tt2-tt1);
        c3=linecolors(round(cc),:);
        if Args.PlotExtremes
            plot(A(i).RAExtremes,A(i).DecExtremes,'k','LineWidth',1)
        end
        plot(RA,Dec,'color',c3,'LineWidth',2)
        if Args.LabelStreaks
            text(mean(RA),mean(Dec),sprintf('%d',i),'color',c3)
        end
        e=A(i).IsEdge;
        %  plot(A(i).RA(e),A(i).Dec(e),'kx','color',c3,'MarkerSize',12)
    end
end
hold off

xlabel('RA, \circ')
ylabel('Dec, \circ')
grid on
set(gca,'box','on')

title([datestr(tt1-1721058.5) ' - ' datestr(tt2-1721058.5,'HH:MM:SS')])
