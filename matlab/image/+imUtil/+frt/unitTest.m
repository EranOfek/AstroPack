function Result = unitTest()
    % unitTest for imUtil.frt package
    
   
    % create an image with two lines:
    Image = imUtil.frt.createLine([1700 1700],'A',[0.8;-0.3],'B',[500,200],'Fun','gauss', 'PixClass','double');

    % apply gaussian filter:
    FiltImage = imUtil.filter.filter2_fast(Image, imUtil.kernel2.gauss(2));
    
    % Calculate the FRT
    [R,P] = imUtil.frt.frt(FiltImage,'NumThreads',4);
    [Max, PeakI] = tools.math.stat.maxnd(R);
    [A,B,Theta,X0,L]=imUtil.frt.transformRadonCoo(PeakI(1), 1, PeakI(2), size(FiltImage), size(P{end}), numel(P));
    % A, B need to be similar to 0.8, 500
    if abs(A-0.8)>0.01 || abs(B-500)>2
        error('imUtil.frt.transformRadonCoo: wrong line parameters (A=%g, B=%g)', A, B);
    end
    
    % steep line on a non-square image - found in the FRT of the transposed image
    Image = imUtil.frt.createLine([1000 1500],'A',3,'B',-500,'Fun','gauss', 'PixClass','double');
    [R,P] = imUtil.frt.frt(Image,'NumThreads',4,'Transpose',true);
    [~, PeakI] = tools.math.stat.maxnd(R);
    [A,B,Theta,X0]=imUtil.frt.transformRadonCoo(PeakI(1), 1, PeakI(2), size(Image), size(P{end}), numel(P), false, true);
    % A, B, X0 need to be similar to 3, -500, 166.7
    if abs(A-3)>0.03 || abs(X0-500/3)>1 || abs(B+500)>3
        error('imUtil.frt.transformRadonCoo: wrong line parameters for IsTranspose=true (A=%g, B=%g, X0=%g)', A, B, X0);
    end
    
    % vertical line at X=700 - found in the FRT of the transposed image
    Image = zeros(1000, 1500);
    Image(:,700) = 1;
    [R,P] = imUtil.frt.frt(Image,'NumThreads',4,'Transpose',true);
    [~, PeakI] = tools.math.stat.maxnd(R);
    [A,B,Theta,X0]=imUtil.frt.transformRadonCoo(PeakI(1), 1, PeakI(2), size(Image), size(P{end}), numel(P), false, true);
    if ~(isinf(A) && isnan(B) && Theta==90 && abs(X0-700)<0.5)
        error('imUtil.frt.transformRadonCoo: wrong vertical line parameters (A=%g, B=%g, Theta=%g, X0=%g)', A, B, Theta, X0);
    end
    
    
    
    % [FlatR] = imUtil.frt.frt(ones(size(Image)),'NumThreads',4);
    
    Result = true;
end