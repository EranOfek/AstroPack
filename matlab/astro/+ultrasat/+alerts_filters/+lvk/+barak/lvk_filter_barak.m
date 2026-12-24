%==========================================================================
% Project     : ULTRASAT Incoming Alerts Filter
% File        : +ultrasat/+alerts_filters/+lvk/+barak/lvk_filter_barak.m
% Created     : 23/12/2026
% Updated     : 24/12/2026
% Description : Decide whether an LVK alert is a ToO candidate, as close to
%               Barak's criteria as the information at alert time allows.
%
% THE DECISION
%   An alert is a ToO candidate (result.is_too) if ALL of these hold:
%     1. real_event      superevent_id is "S..." (not mock "MS" or test "TS")
%     2. cbc             compact binary (not an unmodeled burst)
%     3. distance_ok     near enough
%     4. far_ok          false alarm rate low enough
%     5. terrestrial_ok  not almost surely noise
%     6. significant_ok  only matters if criteria.require_significant
%     7. mass_ok         chirp mass low enough, IF the alert has a chirp mass
%     8. has_skymap      the planner needs a probability map
%
%   Priority of an accepted alert:
%     "high"  LVK marks it significant
%     "low"   not (yet) significant: watch it; a later alert may change that
%
% WHERE TO CHANGE THINGS
%   Thresholds : BarakCriteria.m
%   Chirp mass : readChirpMass.m
%   A new gate : add it to "gates" and its text to "reasonsText", same order.
%
% LIMITS
%   SNR, mass ratio and total mass are not available, so Barak's criteria
%   cannot be reproduced exactly. See README.md.
%==========================================================================

function result = lvk_filter_barak(alert, criteria, logger, mchirp)
    % Input  : alert    - hydrated LvkParsedAlert.
    %          criteria - BarakCriteria (optional, default thresholds).
    %          logger   - MsgLogger (optional).
    %          mchirp   - optional struct with bin_edges and probabilities,
    %                     used instead of the one in the alert.
    % Output : LvkFilterResult.

    if nargin < 2 || isempty(criteria)
        criteria = ultrasat.alerts_filters.lvk.barak.BarakCriteria();
    end
    if nargin < 3 || isempty(logger)
        logger = MsgLogger.getSingleton();
    end
    if nargin < 4
        mchirp = [];
    end

    % ---- 1. Collect the values ------------------------------------------
    distance = distanceMpc(alert.fits_header);

    probLowMass = NaN;          % P(chirp mass < limit); NaN means unknown
    massSource = "none";
    if criteria.use_chirp_mass
        [probLowMass, massSource] = ultrasat.alerts_filters.lvk.barak.readChirpMass( ...
            alert, criteria, mchirp, logger);
    end
    hasMass = ~isnan(probLowMass);

    % ---- 2. Gates --------------------------------------------------------
    % A comparison with NaN is false, so a missing value in gates 3-5 rejects.
    % Chirp mass is the exception: unknown mass does not reject.
    gates = struct( ...
        "real_event",     ~isempty(regexp(alert.superevent_id, "^S\d", "once")), ...
        "cbc",            alert.group == "CBC", ...
        "distance_ok",    distance <= criteria.distance_max_mpc, ...
        "far_ok",         alert.far_per_year <= criteria.far_max_per_year, ...
        "terrestrial_ok", alert.prob_terrestrial <= criteria.terrestrial_max, ...
        "significant_ok", alert.significant || ~criteria.require_significant, ...
        "mass_ok",        ~hasMass || probLowMass >= criteria.mchirp_prob_min);

    % One text per gate, in the same order, shown when the gate fails.
    reasonsText = [ ...
        sprintf("superevent_id '%s' is not a real event", alert.superevent_id), ...
        sprintf("group '%s' is not CBC", alert.group), ...
        sprintf("distance %.0f Mpc not <= %.0f", distance, criteria.distance_max_mpc), ...
        sprintf("far_per_year %.4g not <= %.4g", alert.far_per_year, criteria.far_max_per_year), ...
        sprintf("terrestrial %.3f not <= %.2f", alert.prob_terrestrial, criteria.terrestrial_max), ...
        "not significant", ...
        sprintf("P(chirp mass < %.3g) = %.2f < %.2f", ...
            criteria.mchirp_max_msun, probLowMass, criteria.mchirp_prob_min)];

    passed = cell2mat(struct2cell(gates))';

    % ---- 3. Fill the result ---------------------------------------------
    result = ultrasat.alerts_filters.lvk.models.LvkFilterResult();
    result.class_probs = struct( ...
        "bns", alert.prob_bns, "nsbh", alert.prob_nsbh, ...
        "bbh", alert.prob_bbh, "terrestrial", alert.prob_terrestrial);

    % flags must hold booleans only (the Python service expects that).
    result.flags = gates;
    result.flags.has_skymap = strlength(alert.skymap_path) > 0;
    result.flags.has_chirp_mass = hasMass;
    % "strict" = the high-purity selection, without the chirp mass.
    result.flags.strict = gates.real_event && gates.cbc && gates.distance_ok && alert.significant;

    massText = "unknown";
    if hasMass
        massText = sprintf("%.2f (from %s)", probLowMass, massSource);
    end
    result.reasons = {sprintf( ...
        "distance=%.0f Mpc, far_per_year=%.4g, terrestrial=%.3g, significant=%d, P(low chirp mass)=%s", ...
        distance, alert.far_per_year, alert.prob_terrestrial, alert.significant, massText)};

    % ---- 4. Decision -----------------------------------------------------
    result.is_too = all(passed) && result.flags.has_skymap;

    if result.is_too
        result.decision = "accept";
        if alert.significant
            result.priority = "high";
            result.score = 2;
        else
            result.priority = "low";
            result.score = 1;
        end
        result.decision_reasons = {sprintf("ACCEPT: all gates passed, priority %s", result.priority)};
    else
        why = "REJECT: " + reasonsText(~passed);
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
