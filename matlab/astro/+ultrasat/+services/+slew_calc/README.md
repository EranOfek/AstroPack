# ULTRASAT SOC - Slew Calculator

MATLAB file-IPC worker that calculates the slew time between targets and the
power limits.

| Item | Value |
|---|---|
| Entry | `ultrasat.services.slew_calc.slew_calc_service()` |
| Actions (`processRequest.m`) | `health`, `slew`, `slew_batch`, `power_limits` |
| Exchange folder | `$SOC_PATH/runtime/exchange/slew_calc/` (`input/`, `processed/`, `slew_calc.watchdog`) |
| Replies | `<name>.out.json` in `input/` |
| Examples | `examples/` |

Python side (SOC repository): the `slew_calc_bridge` FastAPI service and the
`slew_calc_client.py` client.

### Bridge JSON and `Attitude.roll`

File-exchange requests match the Pydantic models in the SOC repo (`soc/common/models/matlab_bridges/api/slew_calc.py`). **`roll` is kept in the schema and in JSON** (per `Attitude`), but **the MATLAB slew time is RA/Dec-only** (`ultrasat.tools.calcSlew`). A non-zero delta in `from.roll` vs `to.roll` does not change `slew`; it is logged at **Debug** in `processRequest.m`.

## Run

From a Windows command window (licensed MATLAB):

```bat
set SOC_PATH=c:\soc
scripts\run_service_windows.bat
```

On Linux:

```bash
export SOC_PATH=~/soc
bash scripts/run_service_linux.sh
```

The scripts set the MATLAB path themselves and restart MATLAB if it exits.
Production (systemd and watchdog): [../+common/deploy/README.md](../+common/deploy/README.md).

From a MATLAB session:

```matlab
ultrasat.services.slew_calc.slew_calc_service()
```

---

_Last updated: 2026-12_
