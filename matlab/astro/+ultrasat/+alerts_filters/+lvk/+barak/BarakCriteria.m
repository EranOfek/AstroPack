%==========================================================================
% Project     : ULTRASAT Incoming Alerts Filter
% File        : +ultrasat/+alerts_filters/+lvk/+barak/BarakCriteria.m
% Created     : 23/12/2026
% Updated     : 24/12/2026
% Description : All tunable thresholds of lvk_filter_barak, in one place.
%
% HOW TO CHANGE A THRESHOLD
%   a) Permanently: edit the default value below.
%   b) For one call: BarakCriteria("distance_max_mpc", 2000, "require_significant", true)
%   c) From a JSON file holding only the fields to change:
%      BarakCriteria.loadFromJsonFile("criteria.json")
%==========================================================================

classdef BarakCriteria

    properties
        % ---- Basic gates (an alert missing one of these values is rejected)
        distance_max_mpc double = 2500                  % skymap DISTMEAN [Mpc]
        far_max_per_year double = 1.2e-5 * 31557600     % false alarm rate, 1.2e-5 Hz in 1/year
        terrestrial_max  double = 0.95                  % probability of being noise

        % ---- Significance
        % false: non-significant alerts can pass, with priority "low" (catch-all).
        % true : only alerts marked significant by LVK can pass (far fewer triggers).
        require_significant logical = false

        % ---- Chirp mass gate (skipped when the alert has no chirp mass)
        use_chirp_mass   logical = true     % false: ignore chirp mass completely
        mchirp_max_msun  double = 11        % source frame [Msun]. LVK has a bin edge at 11;
                                            % Barak's limit is 10.
        mchirp_prob_min  double = 0.5       % pass if P(chirp mass < mchirp_max_msun) >= this

        % ---- Network access
        % true: if a significant alert carries no chirp mass, read it from GraceDB.
        % Off by default, so the filter does not depend on the network.
        fetch_from_gracedb logical = false
        gracedb_timeout_sec double = 10
    end


    methods
        function obj = BarakCriteria(varargin)
            % Name/value pairs override the defaults above.
            if mod(nargin, 2) ~= 0
                error("BarakCriteria:Constructor", "Arguments must be name/value pairs");
            end
            for i = 1:2:nargin
                if ~isprop(obj, varargin{i})
                    error("BarakCriteria:InvalidProperty", "Unknown property: %s", varargin{i});
                end
                obj.(varargin{i}) = varargin{i+1};
            end
        end
    end


    methods (Static)
        function obj = fromStruct(s)
            % Fields missing from s keep their defaults; unknown fields are an error.
            pairs = [fieldnames(s), struct2cell(s)]';
            obj = ultrasat.alerts_filters.lvk.barak.BarakCriteria(pairs{:});
        end

        function obj = loadFromJsonFile(file_path)
            obj = ultrasat.alerts_filters.lvk.barak.BarakCriteria.fromStruct( ...
                jsondecode(fileread(file_path)));
        end
    end
end
