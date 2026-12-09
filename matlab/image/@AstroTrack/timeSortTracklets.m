function timeSortTracklets(S)
% sort the streaklets within each element of an AstroTrack array,
%  in order of increasing mean JD (use Streaklets.JD if
%  Streaklets.JDExtremes is absent)
   for s=S
       N=numel(s.Streaklets);
       midtime=nan(1,N);
       for i=1:N
           if ~isempty(s.Streaklets(i).JDExtremes)
               midtime(i)=(s.Streaklets(i).JDExtremes(1)+s.Streaklets(i).JDExtremes(2))/2;
           elseif ~isempty(s.Streaklets(i).JD)
               midtime(i)=(s.Streaklets(i).JD(1)+s.Streaklets(i).JD(2))/2;
           end
       end
       [~,k]=sort(midtime);
       s.Streaklets=s.Streaklets(k);
       if ~isempty(s.Directions)
           S.Directions=s.Directions(k);
       end
   end

end

