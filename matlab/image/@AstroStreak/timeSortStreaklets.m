function timeSortStreaklets(S)
% sort the streaklets within each element of an astroStreak array,
%  in order of increasing mean JD (use Streaklet.JD if
%  Streaklet.JDExtremes is absent)
   for s=S
       N=numel(s.Streaklet);
       midtime=nan(1,N);
       for i=1:N
           if ~isempty(s.Streaklet(i).JDExtremes)
               midtime(i)=(s.Streaklet(i).JDExtremes(1)+s.Streaklet(i).JDExtremes(2))/2;
           elseif ~isempty(s.Streaklet(i).JD)
               midtime(i)=(s.Streaklet(i).JD(1)+s.Streaklet(i).JD(2))/2;
           end
       end
       [~,k]=sort(midtime);
       s.Streaklet=s.Streaklet(k);
       if ~isempty(s.Directions)
           S.Directions=s.Directions(k);
       end
   end

end

