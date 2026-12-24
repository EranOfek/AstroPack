%==========================================================================
% Project     : ULTRASAT Incoming Alerts Filter
% File        : +ultrasat/+alerts_filters/+lvk/+barak/debug_lvk_filter_barak.m
% Created     : 23/12/2026
% Updated     : 24/12/2026 - chirp mass cases
% Description : Tests and parity check for lvk_filter_barak. Writes nothing on
%               the share unless OutCsv is given.
%
% Run (Linux on socsrv, or Windows with access to \\socsrv\rwshare_data):
%   ultrasat.alerts_filters.lvk.barak.debug_lvk_filter_barak()
%   ultrasat.alerts_filters.lvk.barak.debug_lvk_filter_barak(ShareRoot="Z:\gw_coverage_experiment_2026_08")
% The default ShareRoot is env var GW_SHARE_ROOT, else the socsrv share for this OS.
%==========================================================================

function debug_lvk_filter_barak(Args)

    arguments
        Args.ShareRoot (1,1) string = ""    % empty: see defaultShareRoot
        Args.OutCsv    (1,1) string = ""    % optional per-stage results
    end

    shareRoot = Args.ShareRoot;
    if strlength(shareRoot) == 0
        shareRoot = defaultShareRoot();
    end
    shareRoot = string(regexprep(char(shareRoot), '[\\/]+$', ''));
    assert(isfolder(shareRoot), "Share folder not reachable: %s", shareRoot);
    fprintf('Share: %s\n', shareRoot);

    quiet = struct("info", @(varargin) []);
    testCases(quiet);
    testChirpMass(quiet);
    testBarakStages(shareRoot, Args.OutCsv, quiet);
    testAllRealAlerts(shareRoot, quiet);
    testChirpMassReplay(shareRoot, quiet);
    fprintf('ALL CHECKS PASSED\n');
end


function shareRoot = defaultShareRoot()
    shareRoot = string(getenv("GW_SHARE_ROOT"));
    if strlength(shareRoot) > 0
        return
    end
    if ispc
        shareRoot = "\\socsrv\rwshare_data\gw_coverage_experiment_2026_08";
    else
        shareRoot = "/data/rwshare_data/gw_coverage_experiment_2026_08";
    end
end


function testCases(logger)
    % Each gate rejects on its own; missing values reject.
    base = {"superevent_id", "S250101a", "group", "CBC", "significant", true, ...
        "far_per_year", 1, "prob_terrestrial", 0.01, "skymap_path", "x.mat", ...
        "fits_header", struct("DISTMEAN", "1000.5")};
    cases = { ...
        "accept",            {},                                       true,  "high"
        "not significant",   {"significant", false},                   true,  "low"
        "mock event",        {"superevent_id", "MS250101a"},           false, "none"
        "burst",             {"group", "Burst"},                       false, "none"
        "too far",           {"fits_header", struct("DISTMEAN", 2600)}, false, "none"
        "no distance",       {"fits_header", struct()},                false, "none"
        "high FAR",          {"far_per_year", 400},                    false, "none"
        "no FAR",            {"far_per_year", NaN},                    false, "none"
        "terrestrial",       {"prob_terrestrial", 0.96},               false, "none"
        "no skymap",         {"skymap_path", ""},                      false, "none"};

    for k = 1:size(cases, 1)
        args = [base, cases{k, 2}];
        alert = ultrasat.alerts_filters.lvk.models.LvkParsedAlert(args{:});
        r = ultrasat.alerts_filters.lvk.barak.lvk_filter_barak(alert, [], logger);
        assert(r.is_too == cases{k, 3} && r.priority == cases{k, 4}, ...
            "case '%s': is_too=%d priority=%s", cases{k, 1}, r.is_too, r.priority);
        jsonencode(r.toStruct());
    end

    custom = ultrasat.alerts_filters.lvk.barak.BarakCriteria.fromStruct( ...
        struct("distance_max_mpc", 500));
    r = ultrasat.alerts_filters.lvk.barak.lvk_filter_barak( ...
        ultrasat.alerts_filters.lvk.models.LvkParsedAlert(base{:}), custom, logger);
    assert(~r.is_too, "custom criteria ignored");
    fprintf('Unit cases: %d OK\n', size(cases, 1) + 1);
end


function testChirpMass(logger)
    % Chirp mass gate: from the alert, from the argument, missing and bad data.
    edges = [0.1 0.87 1 1.1 1.2 1.3 1.4 1.5 1.7 1.9 2.1 2.3 3 5.5 11 22 44 88 1000];
    light = bins(edges, 5);     % all probability in bin 5 (1.2 to 1.3 Msun)
    heavy = bins(edges, 16);    % all probability in bin 16 (22 to 44 Msun)
    middle = bins(edges, 14);   % all probability in bin 14 (5.5 to 11 Msun)

    base = {"superevent_id", "S270101a", "group", "CBC", "significant", true, ...
        "far_per_year", 1, "prob_terrestrial", 0.01, "skymap_path", "x.mat", ...
        "fits_header", struct("DISTMEAN", "1000.5")};
    inAlert = @(m) {"alert", struct("event", struct("mchirp_source", m))};
    make = @(extra) ultrasat.alerts_filters.lvk.models.LvkParsedAlert(base{:}, extra{:});
    Criteria = @ultrasat.alerts_filters.lvk.barak.BarakCriteria;
    run = @(alert, criteria, mchirp) ultrasat.alerts_filters.lvk.barak.lvk_filter_barak( ...
        alert, criteria, logger, mchirp);

    r = run(make(inAlert(light)), [], []);
    assert(r.is_too && r.flags.has_chirp_mass, "light binary in alert");
    r = run(make(inAlert(heavy)), [], []);
    assert(~r.is_too && ~r.flags.mass_ok, "heavy binary in alert");
    r = run(make({}), [], heavy);
    assert(~r.is_too, "heavy binary passed as argument");
    r = run(make({}), [], []);
    assert(r.is_too && ~r.flags.has_chirp_mass, "no chirp mass must not reject");
    r = run(make(inAlert(struct("bin_edges", edges, "probabilities", [1 0]))), [], []);
    assert(r.is_too && ~r.flags.has_chirp_mass, "bad bins must be ignored");
    r = run(make(inAlert(heavy)), Criteria("use_chirp_mass", false), []);
    assert(r.is_too, "use_chirp_mass=false");
    r = run(make(inAlert(middle)), Criteria("mchirp_max_msun", 10), []);
    assert(r.is_too, "limit 10: 82%% of the 5.5-11 bin is below");
    r = run(make(inAlert(middle)), Criteria("mchirp_max_msun", 7), []);
    assert(~r.is_too, "limit 7: 27%% of the 5.5-11 bin is below");
    r = run(make({"significant", false}), Criteria("require_significant", true), []);
    assert(~r.is_too, "require_significant");

    % Same through the JSON loader, as the service sees it.
    notice = struct("superevent_id", "S270101a", "alert", ...
        struct("event", struct("group", "CBC", "mchirp_source", heavy)));
    alert = ultrasat.alerts_filters.lvk.models.LvkParsedAlert.fromJsonString(jsonencode(notice));
    r = run(alert, [], []);
    assert(r.flags.has_chirp_mass && ~r.flags.mass_ok, "chirp mass lost by the JSON loader");
    fprintf('Chirp mass cases: 10 OK\n');
end


function m = bins(edges, index)
    probabilities = zeros(1, numel(edges) - 1);
    probabilities(index) = 1;
    m = struct("bin_edges", edges, "probabilities", probabilities);
end


function testChirpMassReplay(shareRoot, logger)
    % Alerts since June 2025, with the chirp mass values read from GraceDB
    % (chirp_mass_gate.csv holds P(chirp mass < 11) per event).
    folder = fullfile(shareRoot, "alert_filter_study");
    T = readAlertTable(fullfile(folder, "real_alerts_features.csv"));
    opts = detectImportOptions(fullfile(folder, "chirp_mass_gate.csv"), "Delimiter", ",");
    opts = setvartype(opts, ["superevent_id", "status"], "string");
    opts = setvartype(opts, "prob_mchirp_below_11", "double");
    G = readtable(fullfile(folder, "chirp_mass_gate.csv"), opts);
    G = G(G.status == "ok", :);

    opts = detectImportOptions(fullfile(folder, "real_alerts_features.csv"), "Delimiter", ",");
    opts = setvartype(opts, "event_time", "string");
    times = readtable(fullfile(folder, "real_alerts_features.csv"), opts).event_time;
    times(ismissing(times)) = "";
    T = T(times >= "2025-06" & T.group == "CBC", :);

    passedWithout = strings(0, 1); passedWith = strings(0, 1);
    for k = 1:height(T)
        alert = alertFromRow(T(k, :));
        r = ultrasat.alerts_filters.lvk.barak.lvk_filter_barak(alert, [], logger);
        if ~r.is_too, continue; end
        passedWithout(end+1) = alert.superevent_id; %#ok<AGROW>
        row = find(G.superevent_id == alert.superevent_id, 1);
        if ~isempty(row)
            p = G.prob_mchirp_below_11(row);
            mchirp = struct("bin_edges", [0.1 11 1000], "probabilities", [min(p, 1), max(1 - p, 0)]);
            r = ultrasat.alerts_filters.lvk.barak.lvk_filter_barak(alert, [], logger, mchirp);
        end
        if r.is_too
            passedWith(end+1) = alert.superevent_id; %#ok<AGROW>
        end
    end
    before = numel(unique(passedWithout));
    after = numel(unique(passedWith));
    fprintf('Since 2025-06: events passing %d without chirp mass, %d with it\n', before, after);
    assert(before == 110 && after == 87);
end


function T = readAlertTable(csvFile)
    opts = detectImportOptions(csvFile, "Delimiter", ",");
    opts = setvartype(opts, ["superevent_id", "group", "significant"], "string");
    opts = setvartype(opts, ["far_hz", "p_terrestrial", "distmean"], "double");
    T = readtable(csvFile, opts);
    T.group(ismissing(T.group)) = "";
end


function alert = alertFromRow(row)
    % Build an alert object from one row of real_alerts_features.csv.
    alert = ultrasat.alerts_filters.lvk.models.LvkParsedAlert( ...
        "superevent_id", row.superevent_id, "group", row.group, ...
        "significant", row.significant == "True", ...
        "far_per_year", row.far_hz * 31557600, ...
        "prob_terrestrial", row.p_terrestrial, "skymap_path", "present", ...
        "fits_header", struct("DISTMEAN", row.distmean));
end


function testBarakStages(shareRoot, outCsv, logger)
    % Every stage of the Barak events, loaded from parsed_alert.json.
    files = dir(fullfile(shareRoot, "**", "parsed_alert.json"));
    n = numel(files);
    stage = strings(n, 1); event = strings(n, 1);
    isToo = false(n, 1); strict = false(n, 1);
    for k = 1:n
        alert = ultrasat.alerts_filters.lvk.models.LvkParsedAlert.loadFromJsonFile( ...
            fullfile(files(k).folder, files(k).name));
        r = ultrasat.alerts_filters.lvk.barak.lvk_filter_barak(alert, [], logger);
        stage(k) = replace(extractAfter(string(files(k).folder), strlength(shareRoot) + 1), "\\", "/");
        event(k) = alert.superevent_id;
        isToo(k) = r.is_too;
        strict(k) = r.is_too && r.flags.strict;
    end
    fprintf('Barak stages: %d, is_too %d (%d events), strict %d (%d events)\n', ...
        n, sum(isToo), numel(unique(event(isToo))), sum(strict), numel(unique(event(strict))));
    assert(n == 148 && sum(isToo) == 148 && numel(unique(event(isToo))) == 39);
    assert(sum(strict) == 140 && numel(unique(event(strict))) == 35);
    if strlength(outCsv) > 0
        writetable(table(stage, event, isToo, strict), outCsv);
    end
end


function testAllRealAlerts(shareRoot, logger)
    % Parity with the Python study on every non-mock alert.
    csvFile = fullfile(shareRoot, "alert_filter_study", "real_alerts_features.csv");
    T = readAlertTable(csvFile);

    isToo = false(height(T), 1); strict = false(height(T), 1);
    for k = 1:height(T)
        alert = alertFromRow(T(k, :));
        r = ultrasat.alerts_filters.lvk.barak.lvk_filter_barak(alert, [], logger);
        isToo(k) = r.is_too;
        strict(k) = r.flags.strict;
    end
    fprintf('Real alerts: %d, is_too %d, strict gate %d\n', height(T), sum(isToo), sum(strict));
    assert(height(T) == 11074 && sum(isToo) == 1263 && sum(strict) == 588);
end
