function setTbounds(S,TimeTolerance)
% Set AstroStreaklet.Tbounds for the extent part of the streaklet, if 
%  .AngSpeed and .JDExtremes are defined. Relax the bounds if the tracklet
%  reaches the edges
arguments
    S AstroTracklet
    TimeTolerance double = 50/86400000;
end
for s=S
    if ~isempty(s.AngSpeed) && ~isempty(s.JDExtremes) && ~isempty(s.ExtentIndices)
        lint=linspace(s.JDExtremes(1),s.JDExtremes(2),...
            s.ExtentIndices(2)-s.ExtentIndices(1)+1);
        extent=s.ExtentIndices(1):s.ExtentIndices(2);
        if s.IsEdge(1)
            if s.AngSpeed>0
                s.Tbounds(1,extent)=s.JDExtremes(1);
            else
                s.Tbounds(1,extent)=s.JDExtremes(2);
            end
        else
            s.Tbounds(1,extent)= lint-TimeTolerance;
        end
        if s.IsEdge(2)
            if s.AngSpeed>0
                s.Tbounds(2,extent)=s.JDExtremes(2);
            else
                s.Tbounds(2,extent)=s.JDExtremes(1);
            end
        else
            s.Tbounds(2,extent)= lint+TimeTolerance;
        end
    end
end