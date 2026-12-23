%==========================================================================
% Project     : ULTRASAT Incoming Alerts Filter
% File        : +ultrasat/+alerts_filters/+lvk/+barak/debug_lvk_filter_barak.m
% Created     : 23/12/2026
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
    testBarakStages(shareRoot, Args.OutCsv, quiet);
    testAllRealAlerts(shareRoot, quiet);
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
    opts = detectImportOptions(csvFile, "Delimiter", ",");
    opts = setvartype(opts, ["superevent_id", "group", "significant"], "string");
    opts = setvartype(opts, ["far_hz", "p_terrestrial", "distmean"], "double");
    T = readtable(csvFile, opts);

    isToo = false(height(T), 1); strict = false(height(T), 1);
    for k = 1:height(T)
        group = T.group(k);
        if ismissing(group), group = ""; end
        alert = ultrasat.alerts_filters.lvk.models.LvkParsedAlert( ...
            "superevent_id", T.superevent_id(k), "group", group, ...
            "significant", T.significant(k) == "True", ...
            "far_per_year", T.far_hz(k) * 31557600, ...
            "prob_terrestrial", T.p_terrestrial(k), "skymap_path", "present", ...
            "fits_header", struct("DISTMEAN", T.distmean(k)));
        r = ultrasat.alerts_filters.lvk.barak.lvk_filter_barak(alert, [], logger);
        isToo(k) = r.is_too;
        strict(k) = r.flags.strict;
    end
    fprintf('Real alerts: %d, is_too %d, strict gate %d\n', height(T), sum(isToo), sum(strict));
    assert(height(T) == 11074 && sum(isToo) == 1263 && sum(strict) == 588);
end
