function [A,k]=timeSort(A)
% sort the AstroTracklet array in order of increasing mean JD (use A.JD if
%  A.JDExtremes is absent)
   N=numel(A);
   midtime=nan(1,N);
   for i=1:N
       if ~isempty(A(i).JDExtremes)
           midtime(i)=(A(i).JDExtremes(1)+A(i).JDExtremes(2))/2;
       elseif ~isempty(A(i).JD)
           midtime(i)=(A(i).JD(1)+A(i).JD(2))/2;
       end
   end
   [~,k]=sort(midtime);
   A=A(k);
end

