%==========================================================================
% Project     : ULTRASAT Incoming Alerts Filter
% File        : +ultrasat/+alerts_filters/+lvk/+barak/lvk_filter_barak.m
% Created     : 23/12/2026
% Description : Alert-only proxy for Barak's event criteria.
%==========================================================================

function result = lvk_filter_barak(alert, criteria, logger)
    % lvk_filter_barak - accept alerts that could be a Barak-criteria event.
    %
    % Input  : alert    - hydrated LvkParsedAlert.
    %          criteria - BarakCriteria (optional, default thresholds).
    %          logger   - MsgLogger (optional).
    % Output : LvkFilterResult. is_too is the catch-all rule:
    %          real event, CBC, distance, FAR and terrestrial gates all pass.
    %          flags.strict (significant + CBC + distance) sets priority "high",
    %          otherwise an accepted alert has priority "low".
    %
    % Chirp mass and SNR are not in the alert, so this does not reproduce
    % Barak's criteria: see README.md.

    if nargin < 2 || isempty(criteria)
        criteria = ultrasat.alerts_filters.lvk.barak.BarakCriteria();
    end
    if nargin < 3 || isempty(logger)
        logger = MsgLogger.getSingleton();
    end

    distance = distanceMpc(alert.fits_header);

    % A comparison with NaN is false, so a missing value rejects.
    gates = struct( ...
        "real_event",     ~isempty(regexp(alert.superevent_id, "^S\d", "once")), ...
        "cbc",            alert.group == "CBC", ...
        "distance_ok",    distance <= criteria.distance_max_mpc, ...
        "far_ok",         alert.far_per_year <= criteria.far_max_per_year, ...
        "terrestrial_ok", alert.prob_terrestrial <= criteria.terrestrial_max);
    descriptions = [ ...
        sprintf("superevent_id '%s' is not a real event", alert.superevent_id), ...
        sprintf("group '%s' is not CBC", alert.group), ...
        sprintf("distance %.0f Mpc not <= %.0f", distance, criteria.distance_max_mpc), ...
        sprintf("far_per_year %.4g not <= %.4g", alert.far_per_year, criteria.far_max_per_year), ...
        sprintf("terrestrial %.3f not <= %.2f", alert.prob_terrestrial, criteria.terrestrial_max)];

    passed = cell2mat(struct2cell(gates))';
    strict = gates.real_event && gates.cbc && gates.distance_ok && alert.significant;

    result = ultrasat.alerts_filters.lvk.models.LvkFilterResult();
    result.class_probs = struct( ...
        "bns", alert.prob_bns, "nsbh", alert.prob_nsbh, ...
        "bbh", alert.prob_bbh, "terrestrial", alert.prob_terrestrial);
    result.flags = gates;           % booleans only (Python LvcFilterResultData)
    result.flags.strict = strict;
    result.flags.has_skymap = strlength(alert.skymap_path) > 0;
    result.reasons = {sprintf("distance=%.0f Mpc, far_per_year=%.4g, terrestrial=%.3g, significant=%d", ...
        distance, alert.far_per_year, alert.prob_terrestrial, alert.significant)};

    % The planner needs a probability map.
    result.is_too = all(passed) && result.flags.has_skymap;
    if result.is_too
        result.decision = "accept";
        if strict
            result.priority = "high";
            result.score = 2;
        else
            result.priority = "low";
            result.score = 1;
        end
        result.decision_reasons = {sprintf("ACCEPT: all gates passed, strict=%d", strict)};
    else
        why = "REJECT: " + descriptions(~passed);
        if ~result.flags.has_skymap
            why(end+1) = "REJECT: skymap_path empty";
        end
        result.decision_reasons = cellstr(why);
    end

    logger.info("Barak filter %s: is_too=%d priority=%s", ...
        alert.alert_id, result.is_too, result.priority);
end


function distance = distanceMpc(header)
    % DISTMEAN arrives as a string in parsed_alert.json; absent gives NaN.
    distance = NaN;
    if isfield(header, "DISTMEAN")
        value = header.DISTMEAN;
        if isnumeric(value) && isscalar(value)
            distance = double(value);
        elseif ischar(value) || isstring(value)
            distance = str2double(value);
        end
    end
end
