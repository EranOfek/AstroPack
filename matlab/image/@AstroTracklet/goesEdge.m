function flag = goesEdge(A)
% returns true for each of the elements of A in which at least one of .IsEdge is true
   N=length(A);
   flag=false(1,N);
   for i=1:N
       flag(i)=any(A(i).IsEdge);
   end
end

