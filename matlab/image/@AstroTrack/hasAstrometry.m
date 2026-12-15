function flag = hasAstrometry(A)
% Returns true for each of the elements of A in which .RA is not empty,
%  sign that the astrometry was computed and applied to the streak.
% Note that Tracks containing all Tracklets wit no or identical extent indices
%  (tracklets with a single acceptable point) wil also return false
   N=length(A);
   flag=false(1,N);
   for i=1:N
       flag(i)=~isempty(A(i).RA);
   end
end
