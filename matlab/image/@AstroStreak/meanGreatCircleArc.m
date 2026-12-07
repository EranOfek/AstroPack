function meanGreatCircleArc(S)
% for each element of an astroStreak array, find the mean great circle arc
%  by averaging all pole vectors of the individual streaklets,
%   project all points on it in order to find the mean RA,Dec extremes,
%   compute the standard deviation of the cross track distances
%   as an indication of the consistency of the streak, and update in place
%   the relevant properties
   for s=S
       N=numel(s.Streaklet);
       % average pole vector (unnormalized)
       pole=[0,0,0];
       for i=1:N
          if ~isempty(s.Streaklet(i).RAExtremes)
              pole=pole+imUtil.streaks.greatCirclePoleVector(...
                  s.Streaklet(i).RAExtremes, s.Streaklet(i).DecExtremes);
          end
       end
       % normalize
       pole=pole/(pole'*pole);
       % project each streaklet alongtrack and crosstrack
       for i=1:N
          if ~isempty(s.Streaklet(i).RAExtremes)
              RA=s.Streaklet(i).RAExtremes;
              Dec=s.Streaklet(i).RAExtremes;
              v=[cos(RA).*cos(Dec); sin(RA).*cos(Dec); sin(Dec)];
          end
       end
   end

end

% v=[cos(RA).*cos(Dec); sin(RA).*cos(Dec); sin(Dec)];

% RA =atan2(v(3,:),sqrt(v(1,:).^2+v(2,:).^2));
% Dec=atan2(v(2,:),v(1,:));