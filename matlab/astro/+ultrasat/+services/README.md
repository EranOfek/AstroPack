# ULTRASAT SOC — MATLAB Workers

Long-running MATLAB processes that serve the ULTRASAT Science Operations Center via **file-based IPC** with Python FastAPI bridges. MATLAB and Python never talk over sockets directly in this pattern.

Diagram: [[diagrams/services_overview.mmd]] · IPC sequence: [[../diagrams/ipc_flow.mmd]]

---

## Architecture

```
Python client  →  FastAPI bridge  →  JSON file  →  MATLAB service  →  .out.json  →  bridge  →  client
```

Exchange folders live under:

```
$SOC_PATH/runtime/exchange/<service_name>/
├── input/
├── processed/
└── <service>.watchdog
```

Shared infrastructure: `+common/JsonFileIpc.m` — polls `input/`, calls a callback, writes `*.out.json`, archives to `processed/yyyy/MM/dd/`.

---

## Services

| Service | MATLAB entry | Dispatcher | Python bridge |
|---------|--------------|------------|---------------|
| Slew calc | `+slew_calc/slew_calc_service.m` | `processRequest.m` | `python/prj/nova/soc/matlab_bridges/slew_calc_bridge/` |
| SNR calc | `+snr_calc/snr_calc_service.m` | `processRequest.m` | `+snr_calc/webapp/` |
| TOO planner | `+too_planner/too_planner_service.m` | `processRequest.m` | `python/prj/nova/soc/matlab_bridges/too_planner_bridge/` |
| Alerts filter | `+alerts_filter/alerts_filter_service.m` | `processRequest.m` | `python/prj/nova/soc/matlab_bridges/alerts_filter_bridge/` |
| On-demand pipeline | `+on_demand/on_demand_service.m` | `processRequest.m` | _(client writes triggers to share)_ |

Bridge overview: `python/prj/nova/soc/matlab_bridges/README.md`

On-demand workers use **`ON_DEMAND_PATH`** (not `$SOC_PATH/runtime/exchange`). Docs: [[+on_demand/docs/README|+on_demand/docs]].

---

## Common (`+common/`)

| File | Role |
|------|------|
| `JsonFileIpc.m` | Generic file-IPC loop (poll, callback, response, archive, watchdog) |
| `setLogFile.m` | Set log file path for deployed workers |
| `runDeployedBootstrap.m` | Path bootstrap for MCR-deployed executables |
| `scripts/` | Shared run scripts (Windows, Linux) and path setup |
| `deploy/` | systemd units, watchdog and installer: [[+common/deploy/README]] |
| `+debug/+ultrasat/+services/+common/debug_JsonFileIpc.m` | IPC unit debug |

---

## Service details

### Slew calculator — [[+slew_calc/README|+slew_calc]]

Actions: `health`, `slew`, `slew_batch`, `power_limits`. Wraps `ultrasat.tools.calcSlew` and `PowerLimits`.

### SNR calculator — [[+snr_calc/README|+snr_calc]]

SNR and limiting magnitude for the web SNR calculator. Runs from source or compiled (MATLAB Runtime).

### TOO planner — [[+too_planner/README|+too_planner]]

Runs `TooPlannerRunner` from JSON config; generates plan artifacts and `summary.json`. Comprehensive docs in that README.

### Alerts filter — [[+alerts_filter/README|+alerts_filter]]

Action `filter_lvk`: loads LVK alert from file, dispatches to `+alerts_filters/+lvk/+filters/`. Science logic stays in `+alerts_filters/`.

### On-demand pipeline — [[+on_demand/README|+on_demand]]

`OnDemandFileIpc` with claim/reclaim; actions `forced_photometry`, `custom_coadd` (validate + optional `dry_run`; science TBD). Per-type inbox on `ON_DEMAND_PATH`. See [[+on_demand/docs/SPEC|SPEC]].

---

## Environment

| Variable | Purpose |
|----------|---------|
| `SOC_PATH` | Runtime exchange folders, logs, config |
| `ON_DEMAND_PATH` | Root for on-demand share tree (`+on_demand`; not under SOC exchange) |
| `ASTROPACK_DATA_PATH` | Required for TOO planner (grids, probability maps) and SNR calculator |
| `ASTROPACK_CONFIG_PATH` | AstroPack configuration; the run scripts default to the checkout's `config/` |
| `MATLAB_EXE` | Optional: MATLAB executable used by the run scripts |

---

## Running services

### Scripts

Each service has `scripts/run_service_windows.bat` and
`scripts/run_service_linux.sh` (on-demand takes the processing type as argument).
They need `SOC_PATH`, set the MATLAB path themselves and restart MATLAB if it
exits.

```bat
set SOC_PATH=c:\soc
+slew_calc\scripts\run_service_windows.bat
```

### MATLAB session

```matlab
ultrasat.services.slew_calc.slew_calc_service()
ultrasat.services.snr_calc.snr_calc_service()
ultrasat.services.too_planner.too_planner_service()
ultrasat.services.alerts_filter.alerts_filter_service()
ultrasat.services.on_demand.on_demand_service('Type', 'forced_photometry')
```

### Production (Linux)

systemd units, one watchdog for all workers and the installer:
[+common/deploy/README.md](+common/deploy/README.md). The web application of the
SNR calculator runs in Docker with a restart policy.

---

## Design rules

- Workers are **thin loops** — file I/O separate from computation
- Never crash on bad input — write error response JSON
- No GUI code in services
- Core algorithms must be callable without the file system (for unit tests)

Cursor rules: `.cursor/rules/01_matlab_file_based_ipc_with_python.mdc`, `06_matlab_services_workers_and_long_running_processes.mdc`

---

## Python cross-references

| Topic | Path |
|-------|------|
| Bridge architecture | `python/prj/nova/soc/matlab_bridges/README.md` |
| Slew models | `python/prj/nova/soc/common/models/matlab_bridges/api/slew_calc.py` |
| TOO models | `python/prj/nova/soc/common/models/matlab_bridges/api/too_planner.py` |
| Alerts filter | `python/prj/nova/soc/matlab_bridges/alerts_filter_bridge/README.md` |
| Deploy | `python/prj/nova/deploy/socsrv/README.md` |

---

_Last updated: 2026-12_
