function timeSortTracklets(S)
% sort the streaklets within each element of an AstroTrack array,
%  in order of increasing mean JD (use Streaklets.JD if
%  Streaklets.JDExtremes is absent)
   for s=S
       [s.Streaklets,k] = s.Streaklets.timeSort;
       if ~isempty(s.Directions)
           S.Directions=s.Directions(k);
       end
   end
end

