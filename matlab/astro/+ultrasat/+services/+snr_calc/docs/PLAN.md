# SNR Calculator - migration plan

- Author: Chen Tishler (drafted with Claude Code)
- Created: 29/11/2026
- Status: **implemented and tested on the Windows laptop (29/11/2026); not yet run on Linux.**
  Decisions are in section 7, progress in section 8.

Server-specific steps (EC2, load balancer, systemd install) are in the private
`astro-infra` repository, `servers/aws-linux-01/snr_calc/PLAN.md`.
This repository is public: no secrets, host addresses or account identifiers here.

## 1. Goal

Move the ULTRASAT SNR Calculator from Windows to Ubuntu, and reduce it to two components.

| | Old (in production) | New |
|---|---|---|
| Web UI | Delphi UniGUI | HTML pages served by FastAPI |
| API | FastAPI bridge, `POST /snr1` | the same slim FastAPI app, in Docker |
| Worker | compiled MATLAB, `FileProcessor` | MATLAB under systemd, `JsonFileIpc` (as `+too_planner`) |
| Protocol | nested, escaped `json_text` | flat JSON |
| Config | INI files | TOML files |
| Source | several repositories | this folder (`+snr_calc`) |

The Django app in `ultrasat-labs/python/webapps/snr` is a reference only (templates, CSS,
option lists, tests are reused). It is marked obsolete after cutover.

## 2. Findings from the review

Checked by reading the code. Items marked *(run)* were also confirmed in MATLAB R2025b.

| # | Finding | Effect | Action |
|---|---|---|---|
| F1 | UniGUI sends `R = ItemIndex + 2`: the forms pass `ItemIndex + 1` and `PrepareSnrJsonText` adds 1 again | Every result uses the next radial bin; the last option (10.13 deg) gives `R = 26`, which fails *(run)*. `R` valid range is 1..25 | Send `ItemIndex + 1` (question Q2) |
| F2 | `processSnrJson` sets `result = 0` even when the calculation failed | Errors look like success | `status: ok / error` |
| F3 | `processRequest.m` is a byte-identical copy of `processSnrJson.m`; the service calls the latter | Confusing, wrong function name in file | One `processRequest.m` |
| F4 | `processItem` calls `strcpy`, which is not MATLAB | Unknown `op` raises an unrelated error | Removed with the rewrite |
| F5 | Response `json_text` is escaped by hand (`"` to `\"`) | Double escaping, clients must undo it | Flat JSON |
| F6 | The calculator object (15 MB `.mat`) is loaded on every request | Slower requests | Load once, keep in the worker |
| F7 | Legacy FastAPI is `async def` with a blocking `time.sleep` wait | One calculation blocks all other requests, including health checks | Non-blocking wait |
| F8 | Request file names are millisecond timestamps | Two simultaneous users can collide | UUID in the file name |
| F9 | `JsonFileIpc` writes with `fprintf(fid, OutputText)` | `%` or `\` in a message corrupts the response (shared by all services) | `fprintf(fid, '%s', OutputText)` (question Q8) |
| F10 | `JsonFileIpc.AlreadyProcessedFiles` starts as `[]` and a char path is assigned into one element | Raises if a processed file cannot be moved; the file is then processed repeatedly | Use a string array (question Q8) |
| F11 | `P90_UP_test_60_ZP_Var_Cern_21.mat` is git-ignored | A fresh clone cannot calculate | Explicit data install step |
| F12 | On the development laptop the calculation fails: `AstFilterCat.mat` is missing from `ASTROPACK_DATA_PATH` *(run)* | No baseline until restored | List all data files needed; add a startup self-test |

Also verified *(run)*: the 35 Pickles models and 8 black-body temperatures in `snr_gui.ini`
match the 43 sources in the calculator data.

Known reference values (A 0.0 V, 300 s, 3 images, R=1, mag 22, detection SNR 5):
2023 output files show SNR 6.42-6.48 and limiting magnitude 22.35-22.36.
`UltrasatPerf2GUI/unitTest.m` only requires SNR > 6.41 and limiting magnitude > 20.73.

## 3. Target architecture

```
browser -> load balancer (HTTPS)
        -> Docker: FastAPI (UI + API)
        -> $SOC_PATH/runtime/exchange/snr_calc/input/<id>.json      (shared folder, bind mount)
        -> systemd: MATLAB worker (JsonFileIpc -> processRequest -> UltrasatPerf2GUI)
        -> <id>.out.json -> FastAPI -> browser
```

MATLAB stays outside Docker. The container and the worker share only the exchange folder,
so both must run with a compatible user/group ID.

## 4. Layout

See [../README.md](../README.md). Tests and the debug tools are inside `+snr_calc/`,
because nothing else in AstroPack may be changed without permission (the one
approved exception is `+common/JsonFileIpc.m`, see [FIXES.md](FIXES.md)).

The older files `_build.bat`, `_run.bat`, `_run.sh`, `watchdog_monitor.py`,
`readme.txt` and `backup-deployed-2023/` are obsolete and can be removed after
cutover.

## 5. Interface

Request (field names stay as the MATLAB calculator expects them):

```json
{
  "action": "snr",
  "ExpTime": 300,
  "NumImages": 3,
  "R": 1,
  "Source": "PicklesModels",
  "PicklesModels": "A 0.0 V",
  "SnrMagnitude": 22,
  "LimitingMagnitude": 5
}
```

For a black body: `"Source": "BlackBody", "BlackBodyTemperature": "2000"`.
`LimitingMagnitude` is really the detection SNR; the name is kept (question Q7).

Response:

```json
{ "status": "ok", "message": "calcSNR: OK", "result_snr": 6.42, "result_limiting_magnitude": 22.35 }
```

On failure: `"status": "error"` and a message; no result fields.

Web routes:

| Route | Purpose |
|---|---|
| `GET /` | calculator page |
| `POST /calculate` | form submit, returns the results fragment |
| `GET /help` | user guide |
| `POST /api/snr` | flat JSON API |
| `GET /health` | liveness for the load balancer; does not touch MATLAB |
| `GET /health/matlab` | worker status from the watchdog file age |

Framing by the Weizmann page must stay allowed (the app is shown in an iframe).

## 6. Config and logs

TOML lookup order: `SNR_CALC_CONFIG_DIR`, then `$SOC_PATH/config/`, then the defaults in `webapp/config/`.

- `snr_calc_web.toml`: port, request timeout, queue limit, log level, retention
- `snr_gui.toml`: field ranges, defaults, hints, option lists (converted from `snr_gui.ini`)

| Component | Log |
|---|---|
| FastAPI | rotating file under `$SOC_PATH/log/` (mounted) and `docker logs` |
| MATLAB worker | `ultrasat.services.common.setLogFile` file and `journald` |
| Watchdog | `journald` (systemd timer, replaces the Python watchdog) |

## 7. Decisions (29/11/2026)

| # | Decision |
|---|---|
| D1 | EC2: compiled worker with MATLAB Runtime R2025b, compiled on the EC2 with licensed MATLAB. Windows laptop: run from source |
| D2 | Fix the radial distance bug (F1) |
| D3 | Drop the calibration filter fields and the add/subtract test page |
| D4 | No other client of `POST /snr1`; the endpoint is `POST /snr_calc` |
| D5 | Web app in this public repository, no secrets; work on `main`; commit and push only on request; no changes outside `+snr_calc/` without permission |
| D6 | `AstFilterCat.mat` from the Windows server backup of 13/03/2025 |
| D7 | Keep the MATLAB field names |
| D8 | Fix F9 and F10 in `JsonFileIpc.m`, with tests |

## 8. Phases

| Phase | Work | State |
|---|---|---|
| 1 | Data files; 176 reference results from the calculator | done |
| 2 | MATLAB worker, tests | done, 8 tests pass |
| 3 | FastAPI app: UI, API, TOML config, logs | done, 52 tests pass |
| 4 | Local end to end with real MATLAB; browser check in an 800x600 frame and a narrow one | done |
| 5 | Docker image build and run | **not run** (no Docker on the laptop) |
| 6 | Linux compile, Runtime, systemd, watchdog | scripts written, **not run** (no MATLAB Compiler on the laptop) |
| 7 | Deploy under a temporary hostname, compare | open |
| 8 | Switch the public hostname; mark old code obsolete | open |
