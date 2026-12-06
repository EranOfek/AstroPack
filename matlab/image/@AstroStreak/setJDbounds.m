function setJDbounds(S)
% set the extremal JD of each streak in the AstroStreak array
   for i=1:numel(S)
       t=vertcat(S(i).Streaklet.JD);
       S(i).JDbounds=[min(t),max(t)];
   end

end

