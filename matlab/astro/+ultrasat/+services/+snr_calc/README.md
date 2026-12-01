# ULTRASAT SNR Calculator

Web calculator of the signal-to-noise ratio and limiting magnitude of a point
source observed by ULTRASAT, using `UltrasatPerf2GUI`.

```
browser -> FastAPI web app (Docker on Linux)
        -> $SOC_PATH/runtime/exchange/snr_calc/input/<id>.json
        -> MATLAB worker (systemd on Linux): JsonFileIpc -> processRequest
        -> <id>.out.json -> web app -> browser
```

## Folders

| Path | Content |
|---|---|
| `snr_calc_service.m` | worker entry point |
| `processRequest.m` | actions `health`, `snr` |
| `webapp/` | FastAPI application, TOML config, Dockerfile, tests |
| `scripts/` | all Windows and Linux scripts: run, compile, data setup, verification |
| `tests/` | MATLAB tests and reference results (`golden_values.json`) |
| `examples/` | sample requests and a sample reply |
| `docs/` | [PLAN.md](docs/PLAN.md), [FIXES.md](docs/FIXES.md) |

systemd units and watchdog: [../+common/deploy/README.md](../+common/deploy/README.md)
(use `RUN_MODE=compiled` where MATLAB licensing is interactive only). Host
specific installation (Ubuntu EC2): repository `astro-infra`,
`servers/aws-linux-01/snr_calc/README.md`.

## Environment

| Variable | Used by | Purpose |
|---|---|---|
| `SOC_PATH` | both | exchange folder, logs, host configuration |
| `ASTROPACK_DATA_PATH` | worker (source and compile) | data root: `+cats/+spec/+filter/AstFilterCat.{m,mat}`, `spec/SpecGalQSO/` |
| `ASTROPACK_CONFIG_PATH` | worker | AstroPack configuration (set by the run script when compiled) |
| `SNR_CALC_CONFIG_DIR` | web | optional TOML folder |

Data also needed: `matlab/astro/@UltrasatPerf2GUI/P90_UP_test_60_ZP_Var_Cern_21.mat`
(not in git).

`AstFilterCat.m` contains the folder of its `.mat` file. The galaxy spectra are
read from the AstroPack `Installer` location (`config/Installer.yml`, by default
`C:/AstroPack/matlab/data` on Windows); the Linux compile script sets it.

## Scripts

| Task | Windows | Linux |
|---|---|---|
| worker from source (licensed MATLAB) | `run_service_windows.bat` | `run_service_linux.sh` |
| web application without Docker | `run_web_windows.bat` | `run_web_linux.sh` |
| prepare the data | - | `setup_data_linux.sh` |
| compile the worker | - | `compile_linux.sh` |
| run the compiled worker | - | `run_app_linux.sh` |

## Run from source

Use the same `SOC_PATH` in both windows. A local folder such as `c:\soc` keeps
tests away from shared drives.

```bat
rem window 1 - worker (needs ASTROPACK_DATA_PATH)
set SOC_PATH=c:\soc
scripts\run_service_windows.bat

rem window 2 - web, then open http://localhost:8077
python -m pip install -r webapp\requirements-dev.txt
set SOC_PATH=c:\soc
scripts\run_web_windows.bat
```

```bash
# terminal 1 - worker
export SOC_PATH=~/soc ASTROPACK_DATA_PATH=~/matlab/data
bash scripts/run_service_linux.sh

# terminal 2 - web
export SOC_PATH=~/soc
bash scripts/run_web_linux.sh
```

The worker log must show `self test passed`. `self test FAILED` usually means a
missing data file; the line before it names the file.

## Tests

```bash
# web application, no MATLAB needed
cd webapp && python -m pytest tests

# MATLAB (AstroPack on the path)
matlab -batch "cd('<this folder>/tests'); run_tests"

# a running system, 176 reference requests
python scripts/verify_worker.py                              # exchange folder
python scripts/verify_worker.py --url http://127.0.0.1:8077  # web API
```

Run `tests/make_golden_values.m` only after an intended change of the calculator
or its data.

## API

`POST /snr_calc`

```json
{
  "ExpTime": 300, "NumImages": 3, "R": 1,
  "Source": "PicklesModels", "PicklesModels": "A 0.0 V",
  "SnrMagnitude": 22, "LimitingMagnitude": 5
}
```

| Field | Meaning |
|---|---|
| `ExpTime` | exposure time of one image [s] |
| `NumImages` | number of images |
| `R` | 1-based position in the radial distance list (1 = 0.00 deg, 25 = 10.13 deg) |
| `Source` | `PicklesModels` or `BlackBody` |
| `PicklesModels` / `BlackBodyTemperature` | the spectrum, according to `Source` |
| `SnrMagnitude` | AB magnitude of the source, for the SNR |
| `LimitingMagnitude` | detection SNR, for the limiting magnitude |

Limits and lists: `webapp/config/snr_gui.toml`.

```json
{ "status": "ok", "message": "calcSNR: OK", "result_snr": 6.42, "result_limiting_magnitude": 22.35 }
```

| HTTP | `status` | Meaning |
|---|---|---|
| 200 | `ok` | results (a value that is not finite is `null`) |
| 200 | `error` | the worker could not calculate |
| 422 | `error` | invalid input, not sent to the worker |
| 502 | `error` | exchange folder or reply unusable |
| 503 | `error` | too many requests waiting |
| 504 | `error` | no reply in time |

Other routes: `/` calculator, `/help`, `/health` (web server only, for the load
balancer), `/health/matlab` (503 when the worker's watchdog file is stale).

The file exchange uses the same JSON with `"action": "snr"`, or
`{"action": "health"}` which runs a reference calculation.

## Logs

| Component | Log |
|---|---|
| Web | `$SOC_PATH/log/snr_calc_web/snr_calc_web.log`, console / `docker logs` |
| Worker | `$SOC_PATH/log/matlab_services/snr_calc/`, console / `journalctl` |

## Obsolete files

`readme.txt` and `backup-deployed-2023/` belong to the old
Windows deployment. They are kept until
the new system is in production. The shared documents `+services/README.md` and
`+common/README.md` still describe the old SNR layout.

---

_Last updated: 2026-12_
