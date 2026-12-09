function flag = hasExtent(A)
% returns true for each of the elements of A which has at least two
%  acceptable points, flagged by nonempty and distinct .ExtentIndices
   N=length(A);
   flag=false(1,N);
   for i=1:N
       flag(i)=~isempty(A(i).ExtentIndices) && A(i).ExtentIndices(2)>A(i).ExtentIndices(1);
   end
end

