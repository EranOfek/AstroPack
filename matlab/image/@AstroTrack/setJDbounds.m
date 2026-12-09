function setJDbounds(S)
% set the extremal JD of each streak in the AstroStreak array
   for s=S
       s.JDbounds=nan(1,2);
       N=numel(s.Streaklets);
       for i=1:N
           if ~isempty(s.Streaklets(i).JDExtremes)
               t=s.Streaklets(i).JDExtremes;
           else
               t=s.Streaklets(i).JD;
           end
           s.JDbounds=[min(s.JDbounds(1),min(t)), ...
                       max(s.JDbounds(2),max(t))];
       end
   end

end

