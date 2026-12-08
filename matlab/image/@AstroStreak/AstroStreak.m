classdef AstroStreak < Base
    %AstroStreak - a collection of clustered AstroStreaklets, representing
    % a set of observations of a track of a streaking object
    
    properties
        Streaklet AstroStreaklet % elemental streaklet components
        JDbounds % 1x2 min and max JD of the two endpoints
        RA % 2x1 RA endpoints of the cluster (time ordered: from->to)
        Dec % 2x1 Dec endpoints of the cluster (time ordered: from->to)
        Directions % for each member: +1 like above, -1 opposite, 0 not known (for clusters with a single streak)
        Speed % arcsec/sec, stored for convenience, could be computed a posteriori
        CrossSpread % arcsec standard deviation of the cross track distances
    end
    
    methods
        function S = AstroStreak(Streaklets)
            % Construct an instance of this class. Optionally, from a set
            % of streaklets (whether related or not, responsibility of the
            % caller
            arguments
                Streaklets {mustBeA(Streaklets,'AstroStreaklet')} =AstroStreaklet.empty;
            end
            if ~isempty(Streaklets)
                S.Streaklet=Streaklets;
                S.setJDbounds
                S.timeSortStreaklets
                S.fitGreatCircleArc
            end
        end
        
    end
end

