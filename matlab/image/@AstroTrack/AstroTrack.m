classdef AstroTrack < Base
    %AstroTrack - a collection of clustered AstroTracklets, representing
    % a set of observations of a track of a streaking object
    
    properties
        Streaklets AstroTracklet % elemental streaklet components
        JDbounds % 1x2 min and max JD of the two endpoints
        RA % 2x1 RA endpoints of the cluster (time ordered: from->to)
        Dec % 2x1 Dec endpoints of the cluster (time ordered: from->to)
        Directions % for each member: +1 like above, -1 opposite, 0 not known (for clusters with a single streak)
        Speed % arcsec/sec, stored for convenience, could be computed a posteriori
        CrossSpread % arcsec, max deviation of the cross track distances from fitting great circle
    end
    
    methods
        function S = AstroTrack(Streaklets)
            % Construct an instance of this class. Optionally, from a set
            % of streaklets (whether related or not, responsibility of the
            % caller
            arguments
                Streaklets {mustBeA(Streaklets,'AstroTracklet')} =AstroTracklet.empty;
            end
            if ~isempty(Streaklets)
                S.Streaklets=Streaklets;
                S.setJDbounds
                S.timeSortTracklets
                S.fitGreatCircleArc
            end
        end
        
    end
end

