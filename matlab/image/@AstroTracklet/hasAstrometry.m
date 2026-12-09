function flag = hasAstrometry(A)
% returns true for each of the elements of A in which .RA is not empty,
% sign that the astrometry was computed and applied to the streak
   N=length(A);
   flag=false(1,N);
   for i=1:N
       flag(i)=~isempty(A(i).RA);
   end
end
