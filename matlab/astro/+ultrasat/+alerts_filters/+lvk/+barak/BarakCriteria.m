%==========================================================================
% Project     : ULTRASAT Incoming Alerts Filter
% File        : +ultrasat/+alerts_filters/+lvk/+barak/BarakCriteria.m
% Created     : 23/12/2026
% Description : Thresholds of the Barak-proxy filter (lvk_filter_barak).
%==========================================================================

classdef BarakCriteria
    % Thresholds derived from 39 O4 events that pass Barak's GWTC criteria.

    properties
        distance_max_mpc double = 2500                  % skymap DISTMEAN
        far_max_per_year double = 1.2e-5 * 31557600     % 1.2e-5 Hz
        terrestrial_max  double = 0.95
    end

    methods
        function obj = BarakCriteria(varargin)
            % Name/value pairs, e.g. BarakCriteria("distance_max_mpc", 2000)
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
