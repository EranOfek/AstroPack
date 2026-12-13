function collinear = isCollinear(A1,A2,Args)
% check if one or many streaklets A1 can be considered to lie on the same great circle
%  defined either by a reference streaklet A2, or by the RA,Dec coordinates of
%  a couple of extreme points
%
% Optional key-values:
%     CrossTolerance - max cross-track angular distance, degrees, [0.01]
%     AngleTolerance - max angle between great circles, degrees [0.5]
%
% Output: a logical array of the same size of A1
    arguments
        A1 AstroTracklet
        A2
        Args.CrossTolerance (1,1) double = 0.01; % max cross-track angular distance, degrees
        Args.AngleTolerance (1,1) double = 0.5; % max angle between great circles, degrees
    end

    collinear = false(1,numel(A1));

    if isa(A2,'AstroTracklet') && numel(A2)==1
        RA=A2.RAExtremes;
        Dec=A2.DecExtremes;
    elseif isnumeric(A2) && all(size(A2)==2)
        RA=A2(1,:);
        Dec=A2(2,:);
    elseif  isempty(A2)
        return
    else
        error('A2 must be a scalar AstroTracklet or a 2-by-2 double array.');
    end
    
    RAD=180/pi;
    
    for i=1:numel(A1)
        % with the notation of trackletclustering.lyx, beta is the cross track
        %  angular distance of the extremes of A2, gamma the angle between the
        %  great circles of A1 and A2
        [cbeta,cgamma]=...
            imUtil.streaks.crossTrackAngularDistance(A1(i).RAExtremes/RAD,...
            A1(i).DecExtremes/RAD, RA/RAD, Dec/RAD);
        %l1=abs(calpha1(1)-calpha2(1));
        
        collinear(i)=all(abs(cbeta)*RAD < Args.CrossTolerance) && ...
                     abs(cgamma)*RAD < Args.AngleTolerance;
    end
