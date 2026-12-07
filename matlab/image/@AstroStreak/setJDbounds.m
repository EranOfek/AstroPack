function setJDbounds(S)
% set the extremal JD of each streak in the AstroStreak array
   for s=S
       s.JDbounds=nan(1,2);
       N=numel(s.Streaklet);
       for i=1:N
           if ~isempty(s.Streaklet(i).JDExtremes)
               t=s.Streaklet(i).JDExtremes;
           else
               t=s.Streaklet(i).JD;
           end
           s.JDbounds=[min(s.JDbounds(1),min(t)), ...
                       max(s.JDbounds(2),max(t))];
       end
   end

end

