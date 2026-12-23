# Changes to existing code: proposed, not applied

The `+barak` package is self-contained. These edits are only needed to call it from elsewhere.

## 1. Service dispatch (needed for `filter="barak"` requests)

`+alerts_filters/+lvk/+filters/lvk_filter.m`, add a case before `otherwise`:

```matlab
        case "barak"
            criteria = [];
            if isfield(Input, 'criteria_file') && ~isempty(Input.criteria_file)
                criteria = ultrasat.alerts_filters.lvk.barak.BarakCriteria.loadFromJsonFile( ...
                    char(string(Input.criteria_file)));
            end
            result = ultrasat.alerts_filters.lvk.barak.lvk_filter_barak(alert, criteria, logger);
```

Effect: `processRequest` and `debug_runAlertFiltersOnShare(Filters="barak", WriteSummary=false)`
can use the filter. Existing filter names behave as before.

## 2. Python CLI choice (optional)

Ultrasat repo, `too_gw_coverage_experiment_2026-08/scripts/build_alert_products.py`:
`choices=("simple", "with_criteria")` -> add `"barak"`.
The bridge model and client already accept any filter name.
