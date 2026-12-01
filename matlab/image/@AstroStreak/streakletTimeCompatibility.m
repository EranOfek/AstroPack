function [compatible,dir1,dir2,distinctTimes] = streakletTimeCompatibility(A1,A2,Args)
% check if a couple of streaklets are time compatible, in the sense that
%  their time stamps and extents are such that they are sampled from
%  the same trajectory. For that, it has to be possible to define a signed
%  speed for at least one of the two streaklets; which is possible if they
%  don't have edge extremes.
% Near collinearity of A1 and A2 is assumed, and is not checked by this
%  function.
% If a speed cannot be defined for either streaklet, declare them
%  compatible in the following cases:
%  - their calpha track spans overlap and their time spans overlap
%  - ...
% Corrects in place the streaklets A1 and A2, if they were found
%  compatible, that is objects in which the speed is updated, the time extent
%  JD is corrected for rolling shutter effects, if 'Update' is true
    arguments
        A1 AstroStreak
        A2 AstroStreak
        Args.SpeedTolerance = 0.2; % fraction
        Args.Update = false; % update the streaks with JDextremes and AngSpeed if possible
        Args.TimeJitter = 50/86400000; % tolerance, because our timestamping is not exact (e.g. 50ms in day units)
    end

    RAD=180/pi;

    [cbeta,calpha1,calpha2,cgamma]=imUtil.streaks.crossTrackAngularDistance(...
        A1.RAExtremes/RAD,A1.DecExtremes/RAD, ...
        A2.RAExtremes/RAD,A2.DecExtremes/RAD);

    % enumeration of many cases - whch grouping is more readable and clever?
    compatible=false;

    % enumeration by great circle intercalation order
    % if (all(calpha1>0) && all(calpha2>0))
    %     % A1. A1. A2. A2.
    %     if all(A2.JD>A1.JD(2)-Args.TimeJitter/86400000)
    %         % disjoint exposure intervals, 2 after 1
    %         dir1=sign(calpha2(1)-calpha1(1));
    %         dir2=sign(calpha1(2)-calpha1(1));
    %         % now we should check if speeds are consistent with displacements
    %         [speed1,JDExtremes1]=A1.computeAngSpeed(dir1);
    %         compatible=true;
    %     elseif all(A2.JD==A1.JD)
    %         % likely different crops of the same image
    %         % One could either accept all (rely separately on collinearity to
    %         %  filter out), or accept only if both streaklets share an edge
    %         %  point (but then we may discard incompletely detected streaks)
    %         compatible=true;
    %     end
    %     % A1. A2. A1. A2.
    %     % A1. A2. A2. A1.
    %     % A2. A1. A2. A1.
    %     % A2. A2. A1. A1.
    %     % A2. A1. A1. A2.
    % end

    % enumeration by number of IsEdge
    % if all(A1.IsEdge) &&  all(A2.IsEdge)
    %     % tracks may extend indefinitely in the past or in the future, so times
    %     %  are always compatible
    %     compatible=true;
    % elseif any(A1.IsEdge) &&  ~all(A2.IsEdge)
    % elseif ~all(A1.IsEdge) &&  any(A2.IsEdge)
    % elseif any(A1.IsEdge) &&  any(A2.IsEdge)
    % else
    %     % none of the extremes IsEdge - really check if displacements are compatible
    %     [v11,dt11]=computeAngSpeed(A1,1);
    %     [v12,dt12]=computeAngSpeed(A1,-1);
    %     [v21,dt21]=computeAngSpeed(A2,1);
    %     [v22,dt22]=computeAngSpeed(A2,-1);
    %     D1=abs(v11*dt11-calpha2(1));
    %     D2=abs(v12*dt12-calpha2(1));
    %     D3=abs(v11*dt11-calpha2(2));
    %     D4=abs(v12*dt12-calpha2(1));
    % end

    % like in the draft trackletclustering.lyx
    l1=abs(calpha1(1)-calpha2(1));
    d1 = [1  1 -1 -1];
    d2 = [1 -1  1 -1];
    alpha1 = [calpha1(1),calpha1(1),calpha1(2),calpha1(2)]; %?
    alpha2 = [calpha2(2),calpha2(1),calpha2(2),calpha2(1)]; %?
    f1 = [A1.IsEdge(1),A1.IsEdge(1),A1.IsEdge(2),A1.IsEdge(2)];
    f2 = [A2.IsEdge(1),A2.IsEdge(2),A2.IsEdge(1),A2.IsEdge(2)];
    dalpha1=nan(1,4);
    dalpha2=nan(1,4);
    distinctTimes=true;
    H=@(T,e)(T+sign(T)*e);
    for i=1:4
        [omega1,t1]=computeAngSpeed(A1,d1(i));
        omega1=omega1*86400/(3600*RAD); % convert in radian/days
        [~,t2]=computeAngSpeed(A2,d2(i));
        dalpha1(i) = alpha1(i) - omega1*(t2(1)-t1(1));
        dalpha2(i) = alpha2(i) - omega1*(t2(2)-t1(2));
        H1 = H(t2(1)-t1(1),Args.TimeJitter);
        H2 = H(t2(2)-t1(2),Args.TimeJitter);
        distinctTimes =  distinctTimes && ...
                            ~(abs(t1(1)-t2(1)) < 2*Args.TimeJitter && ...
                              abs(t1(2)-t2(2)) < 2*Args.TimeJitter );
        compatible = compatible || ( ...
            (-Args.SpeedTolerance*omega1*H1 <  dalpha1(i) || f2(1) ) && ...
            ( dalpha1(i) < Args.SpeedTolerance*omega1*H1 || any(f1) ) && ...
            (-Args.SpeedTolerance*omega1*H2 <  dalpha2(i) ) && ...
            ( dalpha2(i) < Args.SpeedTolerance*omega1*H2 || any(f1) || f2(2) ) );
    end

    if compatible && distinctTimes
        [~,k]=min(abs(dalpha1)+abs(dalpha2));
        dir1=d1(k);
        dir2=d2(k);
    else
        dir1=0;
        dir2=0;
    end

    if compatible && Args.Update
        % update in place
        A1.setAngSpeed(dir1)
        A2.setAngSpeed(dir2)
    end

end
