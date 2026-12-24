# +barak: alert-only proxy for Barak's event criteria

`ultrasat.alerts_filters.lvk.barak.lvk_filter_barak(alert)` takes a hydrated `LvkParsedAlert`
and returns the usual `LvkFilterResult`.

| Gate (flag) | Condition |
|---|---|
| `real_event` | `superevent_id` is `S` + digit |
| `cbc` | `group == "CBC"` |
| `distance_ok` | `fits_header.DISTMEAN` <= 2500 Mpc |
| `far_ok` | `far_per_year` <= 378.69 (1.2e-5 Hz) |
| `terrestrial_ok` | `prob_terrestrial` <= 0.95 |
| `significant_ok` | only if `require_significant` (default off) |
| `mass_ok` | P(source chirp mass < 11 Msun) >= 0.5, only when a chirp mass is available |

`is_too` needs all gates and a skymap. A missing value rejects, except a missing chirp mass.
Priority is `high` for a significant alert, otherwise `low`.
Thresholds are in `BarakCriteria.m`.

## Chirp mass
`readChirpMass.m` takes it from `alert.alert.event.mchirp_source` (IR1 notices; the parser keeps
it, so no parser change is needed), or from an optional argument, or from GraceDB when
`fetch_from_gracedb` is set (significant alerts only, off by default).

## What to expect
On O4a + O4b data: all 39 Barak events with alerts pass; about 21 events pass per month, and about
1 in 9 of them is a Barak event. The strict flag alone: 35 of 39, about 7 events per month.
The thresholds were set on the same 39 events, so 39/39 is optimistic for new data.
Full study: `/data/rwshare_data/gw_coverage_experiment_2026_08/alert_filter_study/`.

## Test
```matlab
ultrasat.alerts_filters.lvk.barak.debug_lvk_filter_barak()
```

It runs on Linux and Windows. Windows instructions: Ultrasat repo,
`python/prj/nova/soc/alert_listeners/too_gw_coverage_experiment_2026-08/alert_filter_study/RUN_ON_WINDOWS.md`.

The filter is not yet reachable through the alerts_filter service: see `PROPOSED_CHANGES.md`.
