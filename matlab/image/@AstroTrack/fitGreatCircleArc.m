function fitGreatCircleArc(S)
% for each element of an astroStreak array, find the fitting great circle arc
%   project all points on it in order to find the mean RA,Dec extremes,
%   compute the standard deviation of the cross track distances
%   as an indication of the consistency of the streak, and update in place
%   the relevant properties
   
   for s=S
       % flag the streaklets which have astrometry
       N=numel(s.Streaklets);
       q=false(1,N);
       for i=1:N
           if ~isempty(s.Streaklets(i).RAExtremes)
               q(i)=true;
           end
       end
       % fit a great circle arc to all extremes of streaks which have them
       RA=[s.Streaklets.RAExtremes];
       Dec=[s.Streaklets.DecExtremes];
       N1=numel(RA)/2; % assuming always couples of extremes
       s.Directions=zeros(1,N);
       if ~isempty(RA)
           [pole, crosstrack,  RAExtremes, DecExtremes, alongtrack] = ...
               imUtil.streaks.fitGreatCircle(RA, Dec);           
           s.RA=RAExtremes;
           s.Dec=DecExtremes;
           s.CrossSpread=max(crosstrack,[],'omitnan')*3600;
           % assign directions according to increasing or decreasing alongtrack
           s.Directions(q)=sign(alongtrack(2:2:end)-alongtrack(1:2:end-1));
           for i=1:N
               % set JDExtremes and AngSpeed
               s.Streaklets(i).setAngSpeed(s.Directions(i))
           end
           s.Streaklets.setTbounds
       end
   end

end
