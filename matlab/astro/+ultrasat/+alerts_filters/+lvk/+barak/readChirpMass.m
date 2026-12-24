%==========================================================================
% Project     : ULTRASAT Incoming Alerts Filter
% File        : +ultrasat/+alerts_filters/+lvk/+barak/readChirpMass.m
% Created     : 24/12/2026
% Description : Probability that the source chirp mass is below a limit.
%
% LVK does not give one chirp mass value. It gives probabilities in mass bins:
%   mchirp_source.bin_edges     = [0.1 0.87 1.0 ... 5.5 11 22 44 88 1000]  [Msun]
%   mchirp_source.probabilities = one value per bin (one fewer than the edges)
%
% The data is looked for in this order:
%   1) the mchirp argument, if the caller passes one
%   2) the alert itself:  alert.alert.event.mchirp_source  (IR1 notices)
%   3) GraceDB, only if criteria.fetch_from_gracedb and the alert is significant
%
% Note: the probabilities assume the event is real. They say nothing about
% whether it is noise; the FAR and terrestrial gates do that.
%==========================================================================

function [probBelow, source] = readChirpMass(alert, criteria, mchirp, logger)
    % Input  : alert    - LvkParsedAlert
    %          criteria - BarakCriteria
    %          mchirp   - [] or struct with bin_edges and probabilities
    %          logger   - object with an info() method
    % Output : probBelow - P(chirp mass < criteria.mchirp_max_msun), NaN if unknown
    %          source    - "argument" | "alert" | "gracedb" | "none"

    probBelow = NaN;
    source = "none";

    if ~isempty(mchirp)
        source = "argument";
    else
        mchirp = fromAlert(alert);
        if ~isempty(mchirp)
            source = "alert";
        elseif criteria.fetch_from_gracedb && alert.significant
            mchirp = fromGraceDB(alert.superevent_id, criteria.gracedb_timeout_sec, logger);
            if ~isempty(mchirp)
                source = "gracedb";
            end
        end
    end
    if isempty(mchirp)
        return
    end

    % Bad data is treated as "no chirp mass", so it never rejects an alert.
    if ~isstruct(mchirp) || ~isfield(mchirp, "bin_edges") || ~isfield(mchirp, "probabilities")
        logger.info("chirp mass of %s: unexpected format, ignored", alert.superevent_id);
        source = "none";
        return
    end
    edges = double(mchirp.bin_edges(:));
    prob = double(mchirp.probabilities(:));
    if numel(edges) ~= numel(prob) + 1 || any(diff(edges) <= 0) || ~all(isfinite(prob)) ...
            || any(prob < 0) || abs(sum(prob) - 1) > 0.01
        logger.info("chirp mass of %s: inconsistent bins, ignored", alert.superevent_id);
        source = "none";
        return
    end

    % Share of each bin that lies below the limit: 1 = whole bin, 0 = none.
    % A limit inside a bin (for example 10, in the bin 5.5 to 11) counts that
    % share of the bin, assuming the probability is spread evenly in it.
    lower = edges(1:end-1);
    upper = edges(2:end);
    share = min(max((criteria.mchirp_max_msun - lower) ./ (upper - lower), 0), 1);
    probBelow = min(sum(prob .* share), 1);
end


function mchirp = fromAlert(alert)
    % The parser keeps the LVK notice (without the skymap) in alert.alert.
    mchirp = [];
    notice = alert.alert;
    if isfield(notice, "event") && isstruct(notice.event) && isfield(notice.event, "mchirp_source")
        mchirp = notice.event.mchirp_source;
    end
end


function mchirp = fromGraceDB(superevent_id, timeout_sec, logger)
    % Public GraceDB files. The _PE file is the later, better estimate.
    mchirp = [];
    base = "https://gracedb.ligo.org/api/superevents/" + superevent_id + "/files/";
    options = weboptions("Timeout", timeout_sec, "ContentType", "json");
    for name = ["mchirp_source_PE.json", "mchirp_source.json"]
        try
            mchirp = webread(base + name, options);
            return
        catch err
            logger.info("GraceDB %s of %s not read: %s", name, superevent_id, err.message);
        end
    end
end
